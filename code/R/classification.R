# 从 prepare_data() 的结果构造真实标签，保留原表的区域顺序和特征列。
build_demand_labels <- function(prepared) {
  if (!is.list(prepared) || !all(c("data", "split") %in% names(prepared))) {
    stop("prepared 必须包含 data 和 split 两张表。")
  }
  data <- prepared$data
  assignments <- prepared$split
  if (!is.data.frame(data) || !all(c("region_id", "ride_count") %in% names(data)) ||
      !is.data.frame(assignments) || !all(c("region_id", "split") %in% names(assignments))) {
    stop("data 需要 region_id 和 ride_count，划分表需要 region_id 和 split。")
  }

  ids <- data$region_id
  if (!is.character(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) ||
      anyDuplicated(ids) || !identical(ids, assignments$region_id)) {
    stop("两张表的 region_id 必须非空、唯一且逐行一致。")
  }
  subsets <- c("train", "validation", "test")
  if (!setequal(assignments$split, subsets)) {
    stop("split 只能包含 train、validation 和 test，且每个集合都须有样本。")
  }
  counts <- data$ride_count
  if (!is.numeric(counts) || any(!is.finite(counts) | counts < 0 | counts != floor(counts))) {
    stop("ride_count 必须是无缺失的非负整数。")
  }

  # 只用训练集确定界值，再将同一个界值应用到全部区域。
  train <- assignments$split == "train"
  demand_cutoff <- stats::quantile(counts[train], probs = 0.75, type = 7, names = FALSE)
  data$high_demand <- as.integer(counts >= demand_cutoff)

  # 即使某一类没有样本，也保留对应的零计数，方便核查划分。
  class_counts <- table(
    split = factor(assignments$split, levels = subsets),
    high_demand = factor(data$high_demand, levels = 0:1)
  )
  list(data = data, demand_cutoff = demand_cutoff, class_counts = class_counts)
}

# 每列用训练集的中位数填补，验证集和测试集沿用同一个值。
impute_classification_features <- function(data, train) {
  medians <- stats::setNames(numeric(ncol(data)), names(data))
  for (field in names(data)) {
    values <- data[[field]]
    if (!is.numeric(values) || any(is.infinite(values)) || any(is.nan(values))) {
      stop(sprintf("%s 必须是有限数值或 NA。", field))
    }
    medians[field] <- stats::median(values[train], na.rm = TRUE)
    if (is.na(medians[field])) stop(sprintf("训练集的 %s 全部缺失，无法填补。", field))
    values[is.na(values)] <- medians[field]
    data[[field]] <- values
  }
  list(data = data, medians = medians)
}

check_classification_inputs <- function(actual, probability) {
  if (!length(actual) || length(probability) != length(actual)) {
    stop("真实标签和预测概率必须非空且长度一致。")
  }
  if (!is.numeric(actual) || !all(actual %in% 0:1)) {
    stop("真实标签只能是 0 或 1。")
  }
  if (!is.numeric(probability) || any(!is.finite(probability) | probability < 0 | probability > 1)) {
    stop("高需求概率必须是 0 到 1 之间的有限数值。")
  }
}

# 单次评价和整组候选阈值使用同一套公式。分母为 0 时保留 NA。
classification_rates <- function(tp, fp, fn, tn) {
  ratio <- function(numerator, denominator) {
    denominator[denominator == 0] <- NA_real_
    numerator / denominator
  }
  list(
    accuracy = (tp + tn) / (tp + fp + fn + tn),
    precision = ratio(tp, tp + fp),
    recall = ratio(tp, tp + fn),
    f1 = ratio(2 * tp, 2 * tp + fp + fn)
  )
}

# 只传入验证集。固定阈值用于复现实验或应用已经选定的规则。
select_probability_cutoff <- function(actual, probability, fixed = NULL) {
  check_classification_inputs(actual, probability)
  if (!is.null(fixed)) {
    if (!is.numeric(fixed) || length(fixed) != 1L || !is.finite(fixed) || fixed < 0 || fixed > 1) {
      stop("probability_cutoff 必须是 0 到 1 之间的单个有限数值。")
    }
    method <- "fixed"
    reason <- "使用指定的概率阈值。"
    cutoffs <- as.numeric(fixed)
  } else if (length(unique(actual)) < 2L) {
    method <- "fallback"
    reason <- "验证集只有一类，保留 0.5，请核查数据划分。"
    cutoffs <- 0.5
  } else {
    method <- "validation_f1"
    reason <- "验证集 F1 最高，并列时优先保留 0.5，否则取较高阈值。"
    cutoffs <- sort(unique(c(0.5, probability)), decreasing = TRUE)
  }

  # 先按概率从小到大排序。严格低于阈值的区域预测为 0，同分的区域一起划分。
  index <- order(probability)
  below <- findInterval(cutoffs, probability[index], left.open = TRUE)
  # 前 k 个区域中实际为 1 的数量就是漏报数。补一个 0 处理 k = 0。
  positive_count <- c(0, cumsum(actual[index]))
  fn <- positive_count[below + 1L]
  tp <- sum(actual) - fn
  tn <- below - fn
  fp <- length(actual) - below - tp
  candidates <- data.frame(
    probability_cutoff = cutoffs, tp = tp, fp = fp, fn = fn, tn = tn,
    classification_rates(tp, fp, fn, tn)
  )

  chosen <- 1L
  if (method == "validation_f1") {
    # 阈值已降序排列，which.max 取第一个最大值。
    chosen <- which.max(candidates$f1)
    baseline <- match(0.5, cutoffs)
    if (candidates$f1[baseline] == candidates$f1[chosen]) chosen <- baseline
  }
  candidates$selected <- seq_along(cutoffs) == chosen
  list(probability_cutoff = cutoffs[chosen], method = method, reason = reason, candidates = candidates)
}

# 评价同一批区域。高需求为正类（1），矩阵的行是真实标签，列是预测标签。
evaluate_classification <- function(actual, probability, predicted_label) {
  check_classification_inputs(actual, probability)
  if (length(predicted_label) != length(actual) || !is.numeric(predicted_label) ||
      !all(predicted_label %in% 0:1)) {
    stop("预测标签必须与真实标签等长且只能是 0 或 1。")
  }

  confusion <- table(
    actual = factor(actual, levels = 0:1),
    predicted = factor(predicted_label, levels = 0:1)
  )
  tn <- confusion["0", "0"]  # 普通区域，判断正确
  fp <- confusion["0", "1"]  # 误报
  fn <- confusion["1", "0"]  # 漏报
  tp <- confusion["1", "1"]  # 高需求区域，判断正确

  # 正类的名次之和减去正类内部的名次之和，即排对的正负样本对数。并列计半分。
  positives <- as.numeric(tp + fn)
  negatives <- tn + fp
  auc <- NA_real_
  if (positives > 0 && negatives > 0) {
    ranks <- rank(probability, ties.method = "average")
    wins <- sum(ranks[actual == 1]) - positives * (positives + 1) / 2
    auc <- wins / (positives * negatives)
  }

  scores <- c(unlist(classification_rates(tp, fp, fn, tn)), auc = auc)
  reasons <- c(
    precision = "没有预测为高需求的区域。",
    recall = "没有实际高需求区域。",
    f1 = "实际和预测均无高需求区域。",
    auc = "实际标签只有一类，无法比较正负样本。"
  )
  missing <- names(scores)[is.na(scores)]
  list(metrics = scores, confusion_matrix = confusion, issues = reasons[missing])
}

# 只读取训练集拟合出的模型。截距是基准对数几率，不能当作特征的几率比。
explain_classification_model <- function(model) {
  changes <- c(
    population_density = "人口密度每增加 1 人/km²",
    commercial_poi = "商业 POI 每多 1 个", residential_poi = "居住类 POI 每多 1 个",
    school_poi = "学校每多 1 所", metro_count = "地铁站每多 1 个",
    bus_count = "公交站每多 1 个", road_density = "道路密度每增加 1 km/km²"
  )
  coefficients <- stats::coef(model)
  beta <- coefficients[-1L]
  terms <- names(beta)
  se <- summary(model)$coefficients[terms, "Std. Error"]
  # 先在对数几率尺度上算 Wald 区间，再把系数和区间端点转成几率比。
  margin <- stats::qnorm(0.975) * se
  coef_table <- data.frame(
    term = terms, estimate = beta, std_error = se, odds_ratio = exp(beta),
    ci_low = exp(beta - margin), ci_high = exp(beta + margin), row.names = NULL
  )

  # 即便 glm 报告收敛，两类样本也可能被完全分开或只在边界相遇。
  y <- model$y
  eta <- model$linear.predictors
  separated <- max(eta[y == 0]) <= min(eta[y == 1]) && diff(range(eta)) > 0
  issues <- character()
  invalid <- !is.finite(se) | se <= 0 | coef_table$ci_low <= 0 | !is.finite(coef_table$ci_high)
  if (separated || model$boundary) {
    issues <- "训练集可能存在分离或拟合落在边界，系数估计不稳定，请核查特征和样本。"
    invalid[] <- TRUE
  } else if (any(invalid)) {
    issues <- paste0(paste(terms[invalid], collapse = "、"), " 的标准误或置信区间超出可用数值范围。")
  }
  coef_table[invalid, c("odds_ratio", "ci_low", "ci_high")] <- NA_real_

  descriptions <- sprintf("其他特征相同时，%s，高需求几率估计为原来的 %.6g 倍。",
                          changes[terms], coef_table$odds_ratio)
  uncertain <- !invalid & coef_table$ci_low <= 1 & coef_table$ci_high >= 1
  descriptions[uncertain] <- paste0(descriptions[uncertain], "近似 95% 置信区间包含 1，关联方向尚不明确。")
  descriptions[invalid] <- "无法可靠解释几率比，请查看拟合诊断。"
  interpretation <- data.frame(
    term = names(coefficients), estimate = unname(coefficients),
    interpretation = c("截距是各特征均为 0 时的高需求对数几率，该组合可能超出样本范围。", descriptions)
  )
  fit_summary <- list(
    n_train = stats::nobs(model), n_positive = sum(y), n_parameters = model$rank,
    converged = model$converged, iterations = model$iter, residual_df = stats::df.residual(model),
    null_deviance = model$null.deviance, residual_deviance = stats::deviance(model),
    aic = stats::AIC(model), issues = issues
  )
  list(interpretation = interpretation, coefficient_stats = coef_table, fit_summary = fit_summary)
}

train_classification <- function(prepared, config = list()) {
  if (!is.list(config)) stop("config 应为列表。")
  model_type <- config[["model_type"]]
  if (!is.null(model_type) && !identical(model_type, "logistic")) {
    stop("model_type 目前只支持 logistic。")
  }
  evaluate_test <- config[["evaluate_test"]]
  if (is.null(evaluate_test)) evaluate_test <- FALSE
  if (!isTRUE(evaluate_test) && !isFALSE(evaluate_test)) stop("evaluate_test 必须是 TRUE 或 FALSE。")

  labels <- build_demand_labels(prepared)
  if (any(labels$class_counts["train", ] == 0L)) {
    stop("训练集必须同时包含普通区域和高需求区域。")
  }

  # bike_features 来自 data.R。只允许使用已映射到数据表的区域特征。
  features <- config[["features"]]
  if (is.null(features)) features <- prepared$features
  allowed <- intersect(bike_features, prepared$features)
  if (!is.character(features) || !length(features) || anyDuplicated(features) ||
      !all(features %in% allowed) || !all(features %in% names(labels$data))) {
    stop("features 必须是非空、不重复的已映射区域特征。")
  }

  # 默认只返回训练集和验证集的预测，显式开启后才加入测试集。
  include <- prepared$split$split != "test" | evaluate_test
  split <- as.character(prepared$split$split[include])
  train <- split == "train"
  data <- labels$data[include, , drop = FALSE]
  inputs <- impute_classification_features(data[features], train)

  # 训练表只含选中的特征和 0/1 答案，公式中的点号代表其余特征列。
  train_data <- inputs$data[train, , drop = FALSE]
  train_data$high_demand <- data$high_demand[train]
  # 限定公式环境，避免保存模型时连同整个 prepared（含测试集）一起保存。
  formula <- stats::as.formula("high_demand ~ .", env = baseenv())
  model <- stats::glm(formula, data = train_data,
                      family = stats::binomial(link = "logit"), na.action = stats::na.fail)
  if (!model$converged) stop("逻辑回归未收敛，请检查训练数据和特征。")
  if (anyNA(stats::coef(model))) stop("训练特征存在常数列或完全共线，请调整 features。")

  probability <- as.numeric(stats::predict(model, newdata = inputs$data, type = "response"))
  validation <- split == "validation"
  selection <- select_probability_cutoff(
    data$high_demand[validation], probability[validation], fixed = config[["probability_cutoff"]]
  )
  probability_cutoff <- selection$probability_cutoff
  predictions <- data.frame(
    region_id = data$region_id, high_demand_prob = probability,
    predicted_label = as.integer(probability >= probability_cutoff), split = split
  )

  # 保留训练偏差。用同一组行号提取答案和预测，分开评价各集合。
  metrics <- data.frame(split = "train", metric = "deviance", value = stats::deviance(model))
  confusion_matrices <- list()
  metric_issues <- data.frame(split = character(), metric = character(), reason = character())
  for (part in unique(split)) {
    rows <- split == part
    evaluation <- evaluate_classification(
      data$high_demand[rows], predictions$high_demand_prob[rows], predictions$predicted_label[rows]
    )
    scores <- evaluation$metrics
    metrics <- rbind(metrics, data.frame(split = part, metric = names(scores), value = unname(scores)))
    confusion_matrices[[part]] <- evaluation$confusion_matrix
    issues <- evaluation$issues
    if (length(issues)) {
      metric_issues <- rbind(metric_issues, data.frame(
        split = part, metric = names(issues), reason = unname(issues)
      ))
    }
  }

  explanation <- explain_classification_model(model)
  list(
    model = model, predictions = predictions, metrics = metrics, interpretation = explanation$interpretation,
    diagnostics = list(
      feature_medians = inputs$medians, class_counts = labels$class_counts[unique(split), , drop = FALSE],
      confusion_matrices = confusion_matrices, metric_issues = metric_issues,
      threshold_selection = selection, coefficient_stats = explanation$coefficient_stats,
      fit_summary = explanation$fit_summary
    ),
    demand_cutoff = labels$demand_cutoff, probability_cutoff = probability_cutoff
  )
}

# 页面只比较训练集或验证集。切换阈值时复用预测概率，无需重新拟合。
classification_view <- function(prepared, fit, split, baseline = FALSE) {
  if (length(split) != 1L || !split %in% c("train", "validation")) {
    stop("分类页面只展示训练集和验证集。")
  }
  rows <- fit$predictions[fit$predictions$split == split, , drop = FALSE]
  index <- match(rows$region_id, prepared$data$region_id)
  if (anyNA(index)) stop("分类预测与区域数据无法对齐。")
  rows$ride_count <- prepared$data$ride_count[index]
  rows$actual <- as.integer(rows$ride_count >= fit$demand_cutoff)
  cutoff <- if (baseline) 0.5 else fit$probability_cutoff
  rows$predicted_label <- as.integer(rows$high_demand_prob >= cutoff)
  evaluation <- evaluate_classification(rows$actual, rows$high_demand_prob, rows$predicted_label)
  list(
    rows = rows[order(-rows$high_demand_prob, rows$region_id), , drop = FALSE],
    probability_cutoff = cutoff, evaluation = evaluation
  )
}
