regression_feature_labels <- c(
  population_density = "人口密度",
  commercial_poi = "商业 POI",
  residential_poi = "住宅 POI",
  school_poi = "学校数量",
  metro_count = "地铁站数量",
  bus_count = "公交站数量",
  road_density = "道路密度",
  fence_count = "电子围栏数量"
)

regression_model_choices <- c(
  linear = "多元线性回归",
  poisson = "泊松回归"
)

validate_regression_inputs <- function(prepared, config) {
  if (!is.list(prepared) || !is.data.frame(prepared$data) ||
      !is.data.frame(prepared$split) || !is.character(prepared$features)) {
    stop("prepared 须为预处理函数返回的列表结构。")
  }
  if (!is.list(config)) stop("config 须为命名列表。")
  if (length(config) &&
      (is.null(names(config)) || anyNA(names(config)) || any(!nzchar(names(config))))) {
    stop("config 须为命名列表。")
  }
  unknown_config <- setdiff(names(config), c("model_type", "features", "evaluate_test"))
  if (length(unknown_config)) {
    stop(sprintf("不支持的回归配置项：%s。", paste(unknown_config, collapse = "、")))
  }

  data <- prepared$data
  split_table <- prepared$split
  if (!all(c("region_id", "ride_count") %in% names(data)) ||
      !all(c("region_id", "split") %in% names(split_table))) {
    stop("prepared 须包含 region_id、ride_count 及对齐的划分表。")
  }
  if (nrow(data) != nrow(split_table) ||
      !identical(as.character(data$region_id), as.character(split_table$region_id))) {
    stop("prepared$data 与 prepared$split 必须按区域编号逐行对齐。")
  }
  region_id <- data$region_id
  if (!is.character(region_id) || !length(region_id) || anyNA(region_id) ||
      any(!nzchar(trimws(region_id))) || anyDuplicated(region_id)) {
    stop("region_id 须为非空且唯一的字符向量。")
  }
  ride_count <- data$ride_count
  if (!is.numeric(ride_count) || any(!is.finite(ride_count)) ||
      any(ride_count < 0) || any(ride_count != floor(ride_count))) {
    stop("ride_count 须为有限的非负整数。")
  }

  split_values <- split_table$split
  subsets <- c("train", "validation", "test")
  if (!is.character(split_values) || anyNA(split_values) ||
      !all(split_values %in% subsets) || !all(subsets %in% split_values)) {
    stop("划分表须使用 train、validation、test，且三个集合均须有区域。")
  }

  model_type <- if (is.null(config$model_type)) "linear" else config$model_type
  if (!is.character(model_type) || length(model_type) != 1L || is.na(model_type) ||
      !model_type %in% names(regression_model_choices)) {
    stop("model_type 须为 linear 或 poisson。")
  }

  features <- if (is.null(config$features)) prepared$features else config$features
  if (!is.character(features) || !length(features) || anyNA(features) ||
      any(!nzchar(features)) || anyDuplicated(features)) {
    stop("features 须为非空且不重复的字符向量。")
  }
  if (!all(features %in% prepared$features) || any(!features %in% names(data))) {
    stop("所选特征须来自 prepared$features，不能使用区域编号、目标或衍生字段。")
  }
  for (field in features) {
    values <- data[[field]]
    if (!is.numeric(values) ||
        any(is.nan(values) | (!is.na(values) & !is.finite(values)))) {
      stop(sprintf("特征 %s 须为有限的数值列或 NA。", field))
    }
  }

  evaluate_test <- if (is.null(config$evaluate_test)) FALSE else config$evaluate_test
  if (!is.logical(evaluate_test) || length(evaluate_test) != 1L || is.na(evaluate_test)) {
    stop("evaluate_test 须为 TRUE 或 FALSE。")
  }

  train_rows <- sum(split_values == "train")
  if (train_rows <= length(features) + 1L) {
    stop("训练集样本数须大于特征数加一，以保留残差自由度。")
  }

  list(
    data = data,
    split = split_values,
    model_type = model_type,
    features = features,
    evaluate_test = evaluate_test
  )
}

impute_training_features <- function(data, features, split) {
  train_mask <- split == "train"
  validation_mask <- split == "validation"
  test_mask <- split == "test"
  imputed <- data
  rows <- vector("list", length(features))

  for (i in seq_along(features)) {
    field <- features[i]
    values <- data[[field]]
    observed_train <- values[train_mask & !is.na(values)]
    if (!length(observed_train)) {
      stop(sprintf("训练集中特征 %s 全部缺失，无法估计填补值。", field))
    }
    train_median <- stats::median(observed_train)
    missing_mask <- is.na(values)
    imputed[[field]][missing_mask] <- train_median
    rows[[i]] <- data.frame(
      feature = field,
      train_median = train_median,
      imputed_train = sum(missing_mask & train_mask),
      imputed_validation = sum(missing_mask & validation_mask),
      imputed_test = sum(missing_mask & test_mask),
      stringsAsFactors = FALSE
    )
  }

  list(
    data = imputed,
    table = do.call(rbind, rows)
  )
}

compute_regression_metrics <- function(observed, predicted, split) {
  rows <- lapply(c("train", "validation", "test"), function(subset) {
    mask <- split == subset
    if (!any(mask)) return(NULL)
    error <- observed[mask] - predicted[mask]
    data.frame(
      split = subset,
      metric = c("MAE", "RMSE"),
      value = c(mean(abs(error)), sqrt(mean(error^2))),
      stringsAsFactors = FALSE
    )
  })
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}

compute_poisson_dispersion <- function(fit) {
  df_residual <- stats::df.residual(fit)
  pearson <- stats::residuals(fit, type = "pearson")
  pearson_chisq <- sum(pearson^2)
  p_value <- stats::pchisq(pearson_chisq, df = df_residual, lower.tail = FALSE)
  dispersion <- pearson_chisq / df_residual
  data.frame(
    applicable = TRUE,
    pearson_chisq = pearson_chisq,
    df_residual = df_residual,
    dispersion = dispersion,
    deviance_dispersion = fit$deviance / df_residual,
    p_value = p_value,
    overdispersed = dispersion > 1 && p_value < 0.05,
    stringsAsFactors = FALSE
  )
}

format_poisson_effect <- function(estimate) {
  multiplier <- exp(estimate)
  percent <- (multiplier - 1) * 100
  sprintf(
    "其他变量保持不变时，该特征每增加 1 个单位，预测出发量的期望约为原来的 %.6f 倍（变化 %+.4g%%）。",
    multiplier, percent
  )
}

interpret_regression_coefficients <- function(fit, model_type, features) {
  coefficient_table <- summary(fit)$coefficients
  estimates <- coefficient_table[, 1L]
  std_errors <- coefficient_table[, 2L]
  statistics <- coefficient_table[, 3L]
  p_values <- coefficient_table[, 4L]
  terms <- rownames(coefficient_table)
  critical <- if (model_type == "linear") {
    stats::qt(0.975, df = stats::df.residual(fit))
  } else {
    stats::qnorm(0.975)
  }

  labels <- unname(regression_feature_labels[terms])
  labels[is.na(labels)] <- terms[is.na(labels)]
  interpretation <- vapply(seq_along(terms), function(i) {
    term <- terms[i]
    if (term == "(Intercept)") {
      if (model_type == "linear") {
        return("所有解释变量为 0 时，基准预测骑行出发量。")
      }
      return(sprintf(
        "所有解释变量为 0 时，基线对数预测值为 %.4g（对应期望出发量 %.4g 次）。",
        estimates[i], exp(estimates[i])
      ))
    }
    if (model_type == "linear") {
      return(sprintf(
        "其他变量保持不变时，%s（%s）每增加 1 个单位，预测骑行出发量平均变化 %.4g 次。",
        labels[i], term, estimates[i]
      ))
    }
    sprintf("%s（%s）%s", labels[i], term, format_poisson_effect(estimates[i]))
  }, character(1))

  data.frame(
    term = terms,
    term_label = labels,
    estimate = unname(estimates),
    std_error = unname(std_errors),
    statistic = unname(statistics),
    p_value = unname(p_values),
    conf_low = unname(estimates - critical * std_errors),
    conf_high = unname(estimates + critical * std_errors),
    interpretation = interpretation,
    stringsAsFactors = FALSE
  )
}

train_regression <- function(prepared, config = list()) {
  checked <- validate_regression_inputs(prepared, config)
  data <- checked$data
  split <- checked$split
  model_type <- checked$model_type
  features <- checked$features
  evaluate_test <- checked$evaluate_test

  imputation <- impute_training_features(data, features, split)
  model_data <- imputation$data[, c("region_id", "ride_count", features), drop = FALSE]
  train_mask <- split == "train"
  train_data <- model_data[train_mask, , drop = FALSE]
  formula <- stats::reformulate(features, response = "ride_count")

  fit <- tryCatch({
    if (model_type == "linear") {
      stats::lm(formula, data = train_data)
    } else {
      stats::glm(formula, data = train_data, family = stats::poisson(link = "log"))
    }
  }, error = function(error) {
    stop(sprintf("回归模型拟合失败：%s", conditionMessage(error)), call. = FALSE)
  })

  coefficients <- stats::coef(fit)
  if (anyNA(coefficients) || any(!is.finite(coefficients))) {
    stop("模型存在完全共线性、秩不足或不可估计系数，请减少或调整特征。")
  }
  if (model_type == "poisson" && !isTRUE(fit$converged)) {
    stop("泊松回归未收敛，请调整特征或数据。")
  }

  prediction_mask <- split %in% c("train", "validation") |
    (evaluate_test & split == "test")
  prediction_index <- which(prediction_mask)
  prediction_data <- model_data[prediction_index, , drop = FALSE]
  raw_prediction <- as.numeric(stats::predict(fit, newdata = prediction_data, type = "response"))
  if (any(!is.finite(raw_prediction))) {
    stop("模型产生了非有限预测值，请检查特征取值和模型稳定性。")
  }

  predicted_ride_count <- if (model_type == "linear") {
    pmax(raw_prediction, 0)
  } else {
    raw_prediction
  }
  prediction_split <- split[prediction_index]
  observed_ride_count <- data$ride_count[prediction_index]
  predictions <- data.frame(
    region_id = data$region_id[prediction_index],
    predicted_ride_count = unname(predicted_ride_count),
    split = prediction_split,
    stringsAsFactors = FALSE
  )
  rownames(predictions) <- NULL

  available_metrics_mask <- prediction_mask
  all_predictions <- rep(NA_real_, nrow(data))
  all_predictions[prediction_index] <- predicted_ride_count
  metrics <- compute_regression_metrics(
    data$ride_count[available_metrics_mask],
    all_predictions[available_metrics_mask],
    split[available_metrics_mask]
  )

  interpretation <- interpret_regression_coefficients(fit, model_type, features)

  residuals <- data.frame(
    region_id = predictions$region_id,
    split = predictions$split,
    observed_ride_count = observed_ride_count,
    predicted_ride_count = predictions$predicted_ride_count,
    residual = observed_ride_count - predictions$predicted_ride_count,
    raw_predicted_ride_count = unname(raw_prediction),
    clipped_to_zero = model_type == "linear" & raw_prediction < 0,
    stringsAsFactors = FALSE
  )
  residual_summary <- do.call(rbind, lapply(c("train", "validation", "test"), function(subset) {
    rows <- residuals[residuals$split == subset, , drop = FALSE]
    if (!nrow(rows)) return(NULL)
    data.frame(
      split = subset,
      n = nrow(rows),
      mean_residual = mean(rows$residual),
      sd_residual = stats::sd(rows$residual),
      mae = mean(abs(rows$residual)),
      rmse = sqrt(mean(rows$residual^2)),
      max_abs_residual = max(abs(rows$residual)),
      stringsAsFactors = FALSE
    )
  }))
  rownames(residual_summary) <- NULL

  negative_predictions <- do.call(rbind, lapply(c("train", "validation", "test"), function(subset) {
    rows <- residuals[residuals$split == subset, , drop = FALSE]
    if (!nrow(rows)) return(NULL)
    data.frame(
      split = subset,
      rows = nrow(rows),
      negative_count = sum(rows$raw_predicted_ride_count < 0),
      min_raw_prediction = min(rows$raw_predicted_ride_count),
      max_clipped_amount = if (any(rows$raw_predicted_ride_count < 0)) {
        max(-rows$raw_predicted_ride_count[rows$raw_predicted_ride_count < 0])
      } else {
        0
      },
      stringsAsFactors = FALSE
    )
  }))
  rownames(negative_predictions) <- NULL

  dispersion <- if (model_type == "poisson") {
    compute_poisson_dispersion(fit)
  } else {
    data.frame(
      applicable = FALSE,
      pearson_chisq = NA_real_,
      df_residual = stats::df.residual(fit),
      dispersion = NA_real_,
      deviance_dispersion = NA_real_,
      p_value = NA_real_,
      overdispersed = NA,
      stringsAsFactors = FALSE
    )
  }

  notes <- "模型系数反映控制其他变量后的统计关联，不应直接解释为因果关系。"
  if (identical(model_type, "poisson") && isTRUE(dispersion$overdispersed[1])) {
    notes <- c(
      notes,
      "泊松模型存在过度离散，常规标准误偏小，应谨慎解释显著性并考虑 quasi-Poisson 或负二项模型。"
    )
  }
  if (model_type == "linear" && sum(negative_predictions$negative_count) > 0) {
    notes <- c(
      notes,
      "线性模型原始预测出现负值；预测输出与 MAE/RMSE 均按截断至 0 后的口径计算。"
    )
  }
  if (!evaluate_test) {
    notes <- c(notes, "测试集未参与本次预测与评价；方案锁定后显式设置 evaluate_test = TRUE。")
  }

  list(
    model = fit,
    predictions = predictions,
    metrics = metrics,
    interpretation = interpretation,
    diagnostics = list(
      residuals = residuals,
      residual_summary = residual_summary,
      dispersion = dispersion,
      imputation = imputation$table,
      negative_predictions = negative_predictions,
      model_info = list(
        model_type = model_type,
        model_label = unname(regression_model_choices[model_type]),
        features = features,
        formula = paste(deparse(formula), collapse = " "),
        n_train = sum(split == "train"),
        n_validation = sum(split == "validation"),
        n_test = sum(split == "test"),
        test_evaluated = evaluate_test,
        prediction_rule = if (model_type == "linear") "truncate_negative_to_zero" else "none"
      ),
      notes = notes
    )
  )
}

predict_regression <- function(result, newdata) {
  if (!is.list(result) || is.null(result$model) ||
      !is.list(result$diagnostics) ||
      !is.list(result$diagnostics$model_info) ||
      !is.data.frame(result$diagnostics$imputation)) {
    stop("result 须为 train_regression() 的返回值。")
  }
  if (!is.data.frame(newdata)) stop("newdata 须为数据框。")
  info <- result$diagnostics$model_info
  features <- info$features
  if (!is.character(features) || !length(features) ||
      !all(features %in% names(newdata))) {
    stop("newdata 缺少模型所需的解释变量。")
  }
  if ("region_id" %in% names(newdata)) {
    ids <- newdata$region_id
    if (!is.character(ids) || anyNA(ids) || any(!nzchar(trimws(ids)))) {
      stop("newdata 的 region_id 须为非空字符。")
    }
  } else {
    ids <- as.character(seq_len(nrow(newdata)))
  }

  prediction_data <- newdata
  imputation <- result$diagnostics$imputation
  for (field in features) {
    values <- prediction_data[[field]]
    if (!is.numeric(values) ||
        any(is.nan(values) | (!is.na(values) & !is.finite(values)))) {
      stop(sprintf("newdata 的特征 %s 须为有限的数值列或 NA。", field))
    }
    median_row <- imputation[imputation$feature == field, , drop = FALSE]
    if (nrow(median_row) != 1L || !is.finite(median_row$train_median)) {
      stop(sprintf("result 缺少特征 %s 的训练集中位数。", field))
    }
    missing_mask <- is.na(values)
    prediction_data[[field]][missing_mask] <- median_row$train_median
  }

  raw_prediction <- as.numeric(stats::predict(
    result$model,
    newdata = prediction_data,
    type = "response"
  ))
  if (any(!is.finite(raw_prediction))) {
    stop("模型产生了非有限预测值，请检查 newdata。")
  }
  predicted <- if (identical(info$model_type, "linear")) {
    pmax(raw_prediction, 0)
  } else {
    raw_prediction
  }
  data.frame(
    region_id = ids,
    predicted_ride_count = unname(predicted),
    stringsAsFactors = FALSE
  )
}
