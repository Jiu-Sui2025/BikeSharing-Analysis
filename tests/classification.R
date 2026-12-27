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

# 用模拟数据验证默认调用。训练时只看 40 个训练区域，默认不给出测试集预测。
local({
  fit <- train_classification(prepared)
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
    identical(names(fit$metrics), c("split", "metric", "value")),
    identical(fit$interpretation$term, names(stats::coef(fit$model))),
    !"test" %in% rownames(fit$diagnostics$class_counts)
  )
})
cat("PASS: logistic model, feature selection, prediction schema and test isolation\n")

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
  config <- list(model_type = "logistic", features = "metro_count", evaluate_test = FALSE)
  fit <- train_classification(sample_data, config)
  validation <- subset(fit$predictions, split == "validation")
  stopifnot(
    fit$diagnostics$feature_medians[["metro_count"]] == 0,
    isTRUE(all.equal(validation$high_demand_prob, c(1/6, 3/4, 3/4), tolerance = 1e-7)),
    identical(validation$predicted_label, c(0L, 1L, 1L)),
    is.na(sample_data$data$metro_count[5])
  )

  # 改变训练集以外的答案，模型和预测都不能改变。
  changed <- sample_data
  changed$data$ride_count[changed$split$split != "train"] <- 0
  updated <- train_classification(changed, config)
  stopifnot(identical(stats::coef(fit$model), stats::coef(updated$model)),
            identical(fit$predictions, updated$predictions))

  # 仅在这个手工样例上打开测试集，检查区域对齐及与巡查接口的兼容性。
  config$evaluate_test <- TRUE
  full <- train_classification(sample_data, config)
  test <- subset(full$predictions, split == "test")
  regression <- data.frame(region_id = c("A15", "A14"), predicted_ride_count = c(40, 80))
  joined <- generate_priority_list(regression, test, list(demand_cutoff = full$demand_cutoff))
  stopifnot(identical(test$region_id, c("A14", "A15")),
            identical(stats::coef(full$model), stats::coef(fit$model)),
            joined$join_report$matched_regions == 2L)
})
cat("PASS: known probabilities, training medians, held-out labels and priority integration\n")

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
