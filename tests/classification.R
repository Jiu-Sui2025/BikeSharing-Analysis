# 从仓库根目录运行 Rscript --vanilla tests/classification.R
for (path in c("code/R/data.R", "code/R/priority.R", "code/R/demo.R", "code/R/classification.R")) {
  source(path, encoding = "UTF-8")
}

local({
  # 三个集合交错排列。训练集的骑行量为 0、10、20、30、30，界值恰好为 30。
  ids <- sprintf("%03d", 1:9)
  prepared <- list(
    data = data.frame(region_id = ids, ride_count = c(0, 29, 10, 30, 20, 30, 30, 31, 30)),
    split = data.frame(region_id = ids, split = c(
      "train", "validation", "train", "test", "train", "validation", "train", "test", "train"
    ))
  )
  result <- build_demand_labels(prepared)
  stopifnot(
    identical(result$demand_cutoff, 30),
    identical(result$data$high_demand, c(0L, 0L, 0L, 1L, 0L, 1L, 1L, 1L, 1L)),
    result$class_counts["train", "1"] == 2L,
    result$class_counts["test", "0"] == 0L
  )

  # 分别改变验证集和测试集，训练集的界值和标签都应保持不变。
  train <- prepared$split$split == "train"
  for (subset_name in c("validation", "test")) {
    changed <- prepared
    changed$data$ride_count[changed$split$split == subset_name] <- 1000000
    updated <- build_demand_labels(changed)
    stopifnot(
      identical(updated$demand_cutoff, result$demand_cutoff),
      identical(updated$data$high_demand[train], result$data$high_demand[train])
    )
  }

  expect_error <- function(input, field) {
    err <- tryCatch(build_demand_labels(input), error = identity)
    stopifnot(inherits(err, "error"), grepl(field, conditionMessage(err), fixed = TRUE))
  }
  bad <- prepared
  bad$data$ride_count <- NULL
  expect_error(bad, "ride_count")
  bad <- prepared
  bad$split$region_id <- rev(ids)
  expect_error(bad, "region_id")
  bad <- prepared
  bad$data$region_id[2] <- bad$split$region_id[2] <- ids[1]
  expect_error(bad, "region_id")
  bad <- prepared
  bad$split$split[train] <- "validation"
  expect_error(bad, "train")
  bad <- prepared
  bad$split$split[1] <- "unknown"
  expect_error(bad, "split")
  bad <- prepared
  for (value in c(NA, Inf, -1, 0.5)) {
    bad$data$ride_count[1] <- value
    expect_error(bad, "ride_count")
  }
})
cat("PASS: tied cutoff, shared labels, split isolation and invalid inputs\n")

demo <- read_demo_bundle("data/demo")
prepared <- demo$prepared
result <- build_demand_labels(prepared)
stopifnot(
  identical(result$demand_cutoff, 702.75),
  identical(result$demand_cutoff, demo$demand_cutoff),
  identical(result$data[names(prepared$data)], prepared$data),
  !"high_demand" %in% names(prepared$data),
  identical(result$data$high_demand, as.integer(prepared$data$ride_count >= 703)),
  sum(result$class_counts) == 60L
)
cat("PASS: 60 demo regions, demand cutoff =", result$demand_cutoff, "\n")
print(result$class_counts)

# 固定 0.5 复现基线。训练时只看 40 个训练区域，默认不给出测试集预测。
local({
  fit <- train_classification(prepared, list(probability_cutoff = 0.5))
  pred <- fit$predictions
  included <- prepared$split$split != "test"
  stopifnot(
    inherits(fit$model, "glm"), fit$model$converged, stats::nobs(fit$model) == 40L,
    identical(attr(stats::terms(fit$model), "term.labels"), prepared$features),
    identical(environment(stats::formula(fit$model)), baseenv()),
    identical(pred$region_id, prepared$data$region_id[included]),
    identical(pred$split, prepared$split$split[included]),
    all(is.finite(pred$high_demand_prob)), all(pred$high_demand_prob >= 0 & pred$high_demand_prob <= 1),
    identical(pred$predicted_label, as.integer(pred$high_demand_prob >= 0.5)),
    identical(fit$demand_cutoff, 702.75), identical(fit$probability_cutoff, 0.5),
    identical(fit$diagnostics$threshold_selection$method, "fixed"),
    identical(names(fit$metrics), c("split", "metric", "value")),
    identical(fit$interpretation$term, names(stats::coef(fit$model))),
    !"test" %in% rownames(fit$diagnostics$class_counts)
  )

  # 0.5 阈值下，验证集的 7 个普通区域全判对，3 个高需求区域全漏报。
  validation <- subset(fit$metrics, split == "validation")
  scores <- stats::setNames(validation$value, validation$metric)
  issues <- fit$diagnostics$metric_issues
  matrices <- fit$diagnostics$confusion_matrices
  stopifnot(
    !"test" %in% fit$metrics$split, !"test" %in% names(matrices),
    sum(matrices$train) == 40L, sum(matrices$validation) == 10L,
    matrices$validation["0", "0"] == 7L, matrices$validation["1", "0"] == 3L,
    scores[["accuracy"]] == 0.7, is.na(scores[["precision"]]),
    scores[["recall"]] == 0, scores[["f1"]] == 0, scores[["auc"]] == 12/21,
    nrow(issues) == 1L, issues$split == "validation", issues$metric == "precision",
    nzchar(issues$reason)
  )

  # 默认按验证集 F1 选择阈值。SIM-049 的概率恰好等于选定值，应判为 1。
  tuned <- train_classification(prepared)
  selection <- tuned$diagnostics$threshold_selection
  best <- subset(selection$candidates, selected)
  edge <- tuned$predictions$region_id == "SIM-049"
  stopifnot(
    identical(selection$method, "validation_f1"), nrow(best) == 1L,
    best$probability_cutoff == tuned$probability_cutoff, best$f1 == 4/7,
    best$tp == 2, best$fp == 2, best$fn == 1, best$tn == 5,
    identical(tuned$probability_cutoff, pred$high_demand_prob[edge]),
    identical(tuned$predictions$predicted_label[edge], 1L),
    identical(tuned$predictions$high_demand_prob, pred$high_demand_prob),
    identical(tuned$demand_cutoff, fit$demand_cutoff),
    identical(stats::coef(tuned$model), stats::coef(fit$model)),
    identical(tuned$interpretation, fit$interpretation),
    identical(tuned$diagnostics$coefficient_stats, fit$diagnostics$coefficient_stats),
    identical(tuned$diagnostics$fit_summary, fit$diagnostics$fit_summary),
    identical(subset(tuned$metrics, metric == "auc"), subset(fit$metrics, metric == "auc")),
    !"test" %in% tuned$metrics$split
  )
})
cat("PASS: logistic model, feature selection, prediction schema and test isolation\n")

local({
  # 按指定顺序选特征，核对字段、中文单位和截距。用 R 自带函数独立核验 Wald 区间。
  features <- c("bus_count", "road_density", "population_density")
  fit <- train_classification(prepared, list(features = features))
  detail <- fit$diagnostics$coefficient_stats
  info <- fit$diagnostics$fit_summary
  reference <- exp(stats::confint.default(fit$model, parm = features))
  stopifnot(
    identical(names(fit$interpretation), c("term", "estimate", "interpretation")),
    identical(fit$interpretation$term, c("(Intercept)", features)),
    identical(fit$interpretation$estimate, unname(stats::coef(fit$model))),
    grepl("截距", fit$interpretation$interpretation[1]),
    grepl("公交站", fit$interpretation$interpretation[2]),
    grepl("1 km/km²", fit$interpretation$interpretation[3], fixed = TRUE),
    grepl("1 人/km²", fit$interpretation$interpretation[4], fixed = TRUE),
    identical(detail$term, features),
    identical(detail$estimate, fit$interpretation$estimate[-1L]),
    isTRUE(all.equal(detail$ci_low, unname(reference[, 1]))),
    isTRUE(all.equal(detail$ci_high, unname(reference[, 2]))),
    info$n_train == 40, info$n_positive == 10, info$n_parameters == 4,
    info$converged, info$iterations == fit$model$iter, info$residual_df == 36,
    info$null_deviance == fit$model$null.deviance, info$aic == stats::AIC(fit$model),
    info$residual_deviance == fit$metrics$value[fit$metrics$metric == "deviance"],
    !length(info$issues)
  )

  # 人为缩小一列触发指数溢出，其他特征仍应可解释。
  tiny <- prepared
  tiny$data$road_density <- tiny$data$road_density * 1e-5
  extreme <- train_classification(tiny, list(features = features))
  detail <- extreme$diagnostics$coefficient_stats
  stopifnot(
    identical(is.na(detail$odds_ratio), c(FALSE, TRUE, FALSE)),
    is.na(detail$ci_low[2]), is.na(detail$ci_high[2]),
    any(grepl("road_density", extreme$diagnostics$fit_summary$issues)),
    isTRUE(all.equal(extreme$predictions$high_demand_prob, fit$predictions$high_demand_prob))
  )
})
cat("PASS: coefficient order, units, Wald intervals and training fit summary\n")

local({
  # 10 个训练区域的界值为 70。填补缺失后，地铁站数为 0、1 的两组各有
  # 1/6、3/4 的区域属于高需求。仅用这个二值特征时，可以直接核对预测概率。
  ids <- sprintf("A%02d", 1:15)
  sample_data <- list(
    data = data.frame(
      region_id = ids,
      ride_count = c(10, 20, 30, 40, 50, 60, 70, 70, 70, 70, 90, 30, 10, 80, 50),
      metro_count = c(0, 0, 0, 0, NA, 1, 0, 1, 1, 1, NA, 1, 1, 1, 1),
      bus_count = 1:15
    ),
    split = data.frame(region_id = ids, split = rep(c("train", "validation", "test"), c(10, 3, 2))),
    features = c("metro_count", "bus_count")
  )
  config <- list(model_type = "logistic", features = "metro_count",
                 probability_cutoff = 0.5, evaluate_test = FALSE)
  fit <- train_classification(sample_data, config)
  validation <- subset(fit$predictions, split == "validation")
  stopifnot(
    fit$diagnostics$feature_medians[["metro_count"]] == 0,
    isTRUE(all.equal(validation$high_demand_prob, c(1/6, 3/4, 3/4), tolerance = 1e-7)),
    identical(validation$predicted_label, c(0L, 1L, 1L)),
    is.na(sample_data$data$metro_count[5])
  )

  # 两组的高需求几率为 1/5 和 3/1，几率比为 15。标准误来自四个格子的计数。
  detail <- fit$diagnostics$coefficient_stats
  stopifnot(
    identical(detail$term, "metro_count"),
    abs(detail$estimate - log(15)) < 1e-6, abs(detail$odds_ratio - 15) < 1e-6,
    abs(detail$std_error - sqrt(1/5 + 1 + 1/3 + 1)) < 1e-5,
    detail$ci_low < 1, detail$ci_high > 15,
    grepl("包含 1", fit$interpretation$interpretation[2])
  )

  # 固定阈值时，改变训练集以外的答案，模型和预测都不能改变。
  changed <- sample_data
  changed$data$ride_count[changed$split$split != "train"] <- 0
  updated <- train_classification(changed, config)
  stopifnot(identical(stats::coef(fit$model), stats::coef(updated$model)),
            identical(fit$interpretation, updated$interpretation),
            identical(fit$diagnostics$fit_summary, updated$diagnostics$fit_summary),
            identical(fit$predictions, updated$predictions))

  # 仅在这个手工样例上打开测试集，检查区域对齐及与巡查接口的兼容性。
  config$evaluate_test <- TRUE
  full <- train_classification(sample_data, config)
  test <- subset(full$predictions, split == "test")
  regression <- data.frame(region_id = c("A15", "A14"), predicted_ride_count = c(40, 80))
  joined <- generate_priority_list(regression, test, list(demand_cutoff = full$demand_cutoff))
  test_metrics <- subset(full$metrics, split == "test")
  stopifnot(identical(test$region_id, c("A14", "A15")),
            identical(stats::coef(full$model), stats::coef(fit$model)),
            sum(full$diagnostics$confusion_matrices$test) == 2L,
            identical(subset(full$metrics, split != "test"), fit$metrics),
            identical(test_metrics$value[test_metrics$metric == "auc"], 0.5),
            joined$join_report$matched_regions == 2L)

  # 允许输出测试集时，测试集的特征和答案都不参与选阈值。
  config$probability_cutoff <- NULL
  tuned <- train_classification(sample_data, config)
  changed_test <- sample_data
  changed_test$data$ride_count[14:15] <- 0
  changed_test$data$metro_count[14:15] <- 0
  other <- train_classification(changed_test, config)
  without_test <- train_classification(sample_data, list(features = "metro_count"))
  stopifnot(
    identical(tuned$diagnostics$threshold_selection, other$diagnostics$threshold_selection),
    identical(tuned$diagnostics$threshold_selection, without_test$diagnostics$threshold_selection),
    identical(other$diagnostics$coefficient_stats, without_test$diagnostics$coefficient_stats),
    identical(other$diagnostics$fit_summary, without_test$diagnostics$fit_summary),
    identical(tuned$probability_cutoff, validation$high_demand_prob[1]),
    identical(subset(tuned$predictions, split != "test"), without_test$predictions)
  )
  # 验证集全为普通区域时，即使测试集有两类也不能用它来选阈值。
  one_class <- sample_data
  one_class$data$ride_count[one_class$split$split == "validation"] <- 0
  fallback <- train_classification(one_class, config)
  stopifnot(fallback$probability_cutoff == 0.5,
            fallback$diagnostics$threshold_selection$method == "fallback",
            nzchar(fallback$diagnostics$threshold_selection$reason))

  # 两组完全分开或只在边界重合时，即便迭代收敛也不能据此报告几率比。
  for (boundary in c(6, 7)) {
    separated <- sample_data
    separated$data$metro_count[1:10] <- as.integer(seq_len(10) > boundary)
    unstable <- train_classification(separated, list(features = "metro_count"))
    detail <- unstable$diagnostics$coefficient_stats
    stopifnot(
      is.na(detail$odds_ratio), is.na(detail$ci_low), is.na(detail$ci_high),
      any(grepl("分离", unstable$diagnostics$fit_summary$issues)),
      grepl("无法可靠", unstable$interpretation$interpretation[2])
    )
  }
})
cat("PASS: known odds and probabilities, medians, separation, held-out data and priority integration\n")

local({
  expect_training_error <- function(input, config, message) {
    err <- tryCatch(train_classification(input, config), error = identity)
    stopifnot(inherits(err, "error"), grepl(message, conditionMessage(err), fixed = TRUE))
  }
  for (field in c("ride_count", "region_id", "split", "high_demand", "predicted_ride_count")) {
    expect_training_error(prepared, list(features = field), "features")
  }
  expect_training_error(prepared, list(features = c("bus_count", "bus_count")), "features")
  expect_training_error(prepared, list(model_type = "linear"), "model_type")
  expect_training_error(prepared, list(evaluate_test = 1), "evaluate_test")
  for (cutoff in list(NA_real_, Inf, -0.1, 1.1, "0.5", c(0.2, 0.5))) {
    expect_training_error(prepared, list(probability_cutoff = cutoff), "probability_cutoff")
  }

  train <- prepared$split$split == "train"
  bad <- prepared
  bad$data$ride_count[train] <- 0
  expect_training_error(bad, list(), "训练集必须同时包含")
  bad <- prepared
  bad$data$bus_count[train] <- NA_real_
  expect_training_error(bad, list(), "bus_count")
  bad$data$bus_count[train] <- 0
  expect_training_error(bad, list(), "常数列")
})
cat("PASS: rejected invalid features, config, single-class and unusable training data\n")

local({
  # 3 个真负、1 个误报、2 个漏报、2 个命中。16 对正负样本中有 12 对排对，1 对并列。
  actual <- rep(0:1, each = 4)
  prob <- c(0.05, 0.10, 0.30, 0.50, 0.20, 0.40, 0.50, 0.90)
  evaluated <- evaluate_classification(actual, prob, as.integer(prob >= 0.5))
  expected <- c(accuracy = 5/8, precision = 2/3, recall = 2/4, f1 = 4/7, auc = 12.5/16)
  stopifnot(
    all(evaluated$confusion_matrix == matrix(c(3, 1, 2, 2), nrow = 2, byrow = TRUE)),
    isTRUE(all.equal(evaluated$metrics, expected)), !length(evaluated$issues)
  )

  # 调阈值只改变预测标签，AUC 始终按原始概率计算。
  missed <- evaluate_classification(actual, prob, as.integer(prob >= 0.95))
  stopifnot(
    identical(names(missed$issues), "precision"), is.na(missed$metrics[["precision"]]),
    missed$metrics[["f1"]] == 0, missed$metrics[["auc"]] == expected[["auc"]]
  )
  ordinary <- evaluate_classification(c(0, 0), c(0.1, 0.2), c(0, 0))
  stopifnot(
    identical(dim(ordinary$confusion_matrix), c(2L, 2L)), ordinary$metrics[["accuracy"]] == 1,
    setequal(names(ordinary$issues), c("precision", "recall", "f1", "auc")),
    all(is.na(ordinary$metrics[names(ordinary$issues)])), all(nzchar(ordinary$issues))
  )
  high <- evaluate_classification(c(1, 1), c(0.1, 0.8), c(0, 1))
  stopifnot(identical(names(high$issues), "auc"), is.na(high$metrics[["auc"]]),
            high$metrics[["precision"]] == 1, high$metrics[["recall"]] == 0.5)

  invalid <- function(y, p, predicted) {
    inherits(try(evaluate_classification(y, p, predicted), silent = TRUE), "try-error")
  }
  stopifnot(
    invalid(numeric(), numeric(), numeric()), invalid(0:1, 0.2, 0:1),
    invalid(c(0, NA), c(0.2, 0.6), 0:1), invalid(0:1, c(0.2, 0.6), c(0, 2)),
    invalid(0:1, c(0.2, 1.1), 0:1), invalid(0:1, c(0.2, NA), 0:1)
  )
})
cat("PASS: classification metrics, confusion matrix, AUC ties and undefined metrics\n")

local({
  # 逐个重算每个候选值，核对并列概率以及 0、1 两个端点的归类。
  actual <- c(0, 1, 0, 1)
  prob <- c(0, 0.5, 0.5, 1)
  curve <- select_probability_cutoff(actual, prob)$candidates
  stopifnot(identical(curve$probability_cutoff, c(1, 0.5, 0)))
  for (i in seq_len(nrow(curve))) {
    label <- as.integer(prob >= curve$probability_cutoff[i])
    scores <- evaluate_classification(actual, prob, label)$metrics
    for (metric in c("accuracy", "precision", "recall", "f1")) {
      stopifnot(identical(curve[[metric]][i], scores[[metric]]))
    }
  }
  # F1 同为 2/3 时，先保留同分的 0.5，否则取较高的阈值。
  tied <- c(1, 0, 0, 1)
  stopifnot(
    select_probability_cutoff(tied, c(0.9, 0.8, 0.7, 0.6))$probability_cutoff == 0.5,
    select_probability_cutoff(tied, c(0.4, 0.3, 0.2, 0.1))$probability_cutoff == 0.4,
    select_probability_cutoff(c(1, 1), c(0.2, 0.8))$method == "fallback"
  )
})
cat("PASS: validation F1 selection, fixed threshold, ties and single-class fallback\n")
