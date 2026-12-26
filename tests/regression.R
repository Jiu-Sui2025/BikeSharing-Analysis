# 从仓库根目录运行：
# LC_ALL=en_US.UTF-8 Rscript --vanilla tests/regression.R
for (path in c("code/R/data.R", "code/R/demo.R", "code/R/regression.R",
               "code/R/priority.R", "code/preprocessing/read_xiamen.R")) {
  source(path, encoding = "UTF-8")
}

metric_value <- function(result, split, metric) {
  row <- result$metrics[
    result$metrics$split == split & result$metrics$metric == metric, ,
    drop = FALSE
  ]
  stopifnot(nrow(row) == 1L)
  row$value[[1L]]
}

check_prediction_contract <- function(result, prepared, expected_splits) {
  stopifnot(
    identical(
      names(result),
      c("model", "predictions", "metrics", "interpretation", "diagnostics")
    ),
    is.data.frame(result$predictions),
    all(c("region_id", "predicted_ride_count", "split") %in%
          names(result$predictions)),
    is.character(result$predictions$region_id),
    !anyNA(result$predictions$region_id),
    !anyDuplicated(result$predictions$region_id),
    is.numeric(result$predictions$predicted_ride_count),
    all(is.finite(result$predictions$predicted_ride_count)),
    all(result$predictions$predicted_ride_count >= 0),
    setequal(unique(result$predictions$split), expected_splits),
    all(result$predictions$region_id %in% prepared$data$region_id),
    all(c("split", "metric", "value") %in% names(result$metrics)),
    all(result$metrics$split %in% expected_splits),
    all(result$metrics$metric %in% c("MAE", "RMSE")),
    all(is.finite(result$metrics$value)),
    all(c("term", "estimate", "interpretation") %in% names(result$interpretation)),
    is.character(result$interpretation$interpretation),
    all(nzchar(result$interpretation$interpretation)),
    is.list(result$diagnostics),
    all(c("residuals", "residual_summary", "dispersion", "imputation",
          "negative_predictions", "model_info", "notes") %in%
          names(result$diagnostics))
  )
}

check_metric_recalculation <- function(result, prepared, split_name) {
  ids <- prepared$split$region_id[prepared$split$split == split_name]
  pred_rows <- result$predictions[result$predictions$split == split_name, , drop = FALSE]
  stopifnot(setequal(ids, pred_rows$region_id))
  predicted <- pred_rows$predicted_ride_count[
    match(ids, pred_rows$region_id)
  ]
  observed <- prepared$data$ride_count[
    match(ids, prepared$data$region_id)
  ]
  stopifnot(
    abs(metric_value(result, split_name, "MAE") - mean(abs(observed - predicted))) < 1e-10,
    abs(metric_value(result, split_name, "RMSE") - sqrt(mean((observed - predicted)^2))) < 1e-10
  )
}

xiamen <- read_xiamen()
observed <- read_xiamen(observed = TRUE)
demo <- read_demo_bundle("data/demo")

linear_default <- train_regression(xiamen, list(model_type = "linear"))
check_prediction_contract(linear_default, xiamen, c("train", "validation"))
stopifnot(
  inherits(linear_default$model, "lm"),
  nrow(linear_default$predictions) == 346L + 75L,
  nrow(linear_default$interpretation) == length(xiamen$features) + 1L,
  !any(linear_default$metrics$split == "test"),
  identical(linear_default$diagnostics$model_info$test_evaluated, FALSE),
  any(linear_default$diagnostics$negative_predictions$negative_count > 0),
  sum(linear_default$diagnostics$residuals$clipped_to_zero) ==
    sum(linear_default$diagnostics$negative_predictions$negative_count)
)
check_metric_recalculation(linear_default, xiamen, "train")
check_metric_recalculation(linear_default, xiamen, "validation")

demo_linear_default <- train_regression(demo$prepared, list(model_type = "linear"))
demo_linear_test <- train_regression(demo$prepared, list(
  model_type = "linear",
  features = demo$prepared$features,
  evaluate_test = TRUE
))
check_prediction_contract(demo_linear_test, demo$prepared,
                          c("train", "validation", "test"))
check_metric_recalculation(demo_linear_test, demo$prepared, "test")
stopifnot(
  nrow(demo_linear_test$predictions) == nrow(demo$prepared$data),
  identical(demo_linear_test$diagnostics$model_info$test_evaluated, TRUE),
  isTRUE(all.equal(stats::coef(demo_linear_default$model),
                   stats::coef(demo_linear_test$model)))
)

final_features <- c("population_density", "bus_count", "road_density")
final_train <- train_regression(xiamen, list(
  model_type = "linear",
  features = final_features,
  evaluate_test = FALSE
))
new_regions <- xiamen$data[
  xiamen$split$split == "test",
  c("region_id", final_features),
  drop = FALSE
]
new_predictions <- predict_regression(final_train, new_regions)
final_with_test <- train_regression(xiamen, list(
  model_type = "linear",
  features = final_features,
  evaluate_test = TRUE
))
expected_test <- final_with_test$predictions[
  final_with_test$predictions$split == "test", , drop = FALSE
]
stopifnot(
  identical(names(new_predictions), c("region_id", "predicted_ride_count")),
  identical(new_predictions$region_id, new_regions$region_id),
  all(is.finite(new_predictions$predicted_ride_count)),
  all(new_predictions$predicted_ride_count >= 0),
  isTRUE(all.equal(
    new_predictions$predicted_ride_count,
    expected_test$predicted_ride_count[match(new_predictions$region_id,
                                             expected_test$region_id)]
  ))
)
new_regions_missing <- new_regions
new_regions_missing$population_density[[1L]] <- NA_real_
new_regions_missing$bus_count[[2L]] <- NA_real_
missing_prediction <- predict_regression(final_train, new_regions_missing)
stopifnot(
  nrow(missing_prediction) == nrow(new_regions_missing),
  all(is.finite(missing_prediction$predicted_ride_count))
)

poisson <- train_regression(xiamen, list(model_type = "poisson"))
check_prediction_contract(poisson, xiamen, c("train", "validation"))
check_metric_recalculation(poisson, xiamen, "validation")
stopifnot(
  inherits(poisson$model, "glm"),
  identical(poisson$model$family$family, "poisson"),
  identical(poisson$diagnostics$dispersion$applicable, TRUE),
  poisson$diagnostics$dispersion$dispersion > 1,
  identical(poisson$diagnostics$dispersion$overdispersed, TRUE),
  !any(poisson$metrics$split == "test")
)

subset_result <- train_regression(xiamen, list(
  model_type = "linear",
  features = c("population_density", "commercial_poi")
))
stopifnot(
  nrow(subset_result$interpretation) == 3L,
  all(c("(Intercept)", "population_density", "commercial_poi") %in%
        subset_result$interpretation$term),
  !any(c("residential_poi", "school_poi") %in%
         subset_result$interpretation$term)
)

observed_result <- train_regression(observed, list(
  model_type = "linear",
  evaluate_test = FALSE
))
observed_density <- observed$data$population_density
expected_median <- stats::median(
  observed_density[observed$split$split == "train"],
  na.rm = TRUE
)
imputation_row <- observed_result$diagnostics$imputation[
  observed_result$diagnostics$imputation$feature == "population_density", ,
  drop = FALSE
]
stopifnot(
  sum(observed_result$diagnostics$imputation[
    , c("imputed_train", "imputed_validation", "imputed_test")
  ]) > 0,
  nrow(imputation_row) == 1L,
  abs(imputation_row$train_median - expected_median) < 1e-9,
  all(is.finite(observed_result$predictions$predicted_ride_count))
)

with_missing <- xiamen
validation_ids <- which(with_missing$split$split == "validation")
test_ids <- which(with_missing$split$split == "test")
with_missing$data$population_density[validation_ids[[1L]]] <- NA_real_
with_missing$data$population_density[test_ids[[1L]]] <- NA_real_
missing_result <- train_regression(with_missing, list(
  model_type = "poisson",
  evaluate_test = FALSE
))
missing_imputation <- missing_result$diagnostics$imputation[
  missing_result$diagnostics$imputation$feature == "population_density", ,
  drop = FALSE
]
stopifnot(
  missing_imputation$imputed_train == 0L,
  missing_imputation$imputed_validation == 1L,
  missing_imputation$imputed_test == 1L,
  all(is.finite(missing_result$predictions$predicted_ride_count)),
  all(missing_result$predictions$predicted_ride_count >= 0)
)

expect_error <- function(expr, pattern = NULL) {
  error <- tryCatch({
    force(expr)
    NULL
  }, error = function(condition) condition)
  stopifnot(!is.null(error))
  if (!is.null(pattern)) {
    stopifnot(grepl(pattern, conditionMessage(error), fixed = TRUE))
  }
  invisible(error)
}

expect_error(train_regression(xiamen, list(model_type = "negbin")), "model_type")
expect_error(train_regression(xiamen, list(features = character(0))), "features")
expect_error(train_regression(xiamen, list(features = "ride_count")), "prepared$features")
expect_error(train_regression(xiamen, list(features = c("population_density",
                                                        "population_density"))),
             "features")
expect_error(train_regression(xiamen, list(evaluate_test = NA)), "evaluate_test")
expect_error(train_regression(xiamen, list(extra = TRUE)), "不支持的回归配置项")
expect_error(train_regression(xiamen, list("linear")), "命名列表")
expect_error(predict_regression(
  final_train,
  new_regions[, c("region_id", "population_density"), drop = FALSE]
), "缺少模型所需的解释变量")
expect_error(predict_regression(list(model = final_train$model), new_regions),
             "train_regression()")

misaligned <- xiamen
misaligned$split <- misaligned$split[c(2L, 1L, seq_len(nrow(misaligned$split))[-c(1L, 2L)]), ]
expect_error(train_regression(misaligned), "逐行对齐")

all_missing_train <- xiamen
all_missing_train$data$population_density[
  all_missing_train$split$split == "train"
] <- NA_real_
expect_error(train_regression(all_missing_train), "全部缺失")

collinear <- xiamen
collinear$data$population_density <- collinear$data$commercial_poi
expect_error(train_regression(collinear, list(
  features = c("population_density", "commercial_poi")
)), "共线性")

tiny <- list(
  data = data.frame(region_id = paste0("R", 1:4), x = 1:4, ride_count = 1:4),
  split = data.frame(region_id = paste0("R", 1:4),
                     split = c("train", "train", "validation", "test")),
  features = "x"
)
expect_error(train_regression(tiny), "残差自由度")

test_predictions <- final_with_test$predictions[
  final_with_test$predictions$split == "test", , drop = FALSE
]
mock_classification <- data.frame(
  region_id = rev(test_predictions$region_id),
  high_demand_prob = seq(0.1, 0.9, length.out = nrow(test_predictions)),
  predicted_label = as.integer(
    seq(0.1, 0.9, length.out = nrow(test_predictions)) >= 0.5
  ),
  stringsAsFactors = FALSE
)
demand_cutoff <- stats::quantile(
  xiamen$data$ride_count[xiamen$split$split == "train"],
  probs = 0.75, type = 7, names = FALSE
)
priority <- generate_priority_list(
  test_predictions, mock_classification, list(demand_cutoff = demand_cutoff)
)
stopifnot(
  priority$join_report$matched_regions == nrow(test_predictions),
  nrow(priority$priority) == nrow(test_predictions),
  setequal(priority$priority$region_id, test_predictions$region_id)
)

cat("PASS: regression model, metrics, diagnostics, imputation and validation\n")

if (requireNamespace("shiny", quietly = TRUE) &&
    requireNamespace("bslib", quietly = TRUE)) {
  library(shiny)
  library(bslib)
  source("code/modules/regression.R", encoding = "UTF-8")

  legacy <- data.frame(
    region_id = c("LEGACY-01", "LEGACY-02"),
    predicted_ride_count = c(12, 34)
  )
  shiny::testServer(regression_server, args = list(predictions = legacy), {
    stopifnot(grepl("LEGACY-01", output$predictions, fixed = TRUE))
  })

  shiny::testServer(regression_server, args = list(prepared = xiamen), {
    session$setInputs(
      model_type = "linear",
      features = xiamen$features,
      evaluate_test = FALSE,
      display_split = "validation"
    )
    validation_id <- xiamen$split$region_id[xiamen$split$split == "validation"][[1L]]
    stopifnot(
      grepl("验证集", output$model_summary, fixed = TRUE),
      grepl("未评价", output$model_summary, fixed = TRUE),
      grepl(validation_id, output$predictions, fixed = TRUE),
      grepl("平均绝对误差", output$metrics, fixed = TRUE),
      grepl("population_density", output$interpretation, fixed = TRUE),
      grepl("残差", output$diagnostics_text, fixed = TRUE),
      !is.null(output$diagnostics_plot$src)
    )
    session$setInputs(model_type = "poisson")
    stopifnot(grepl("过度离散", output$diagnostics_text, fixed = TRUE))
    session$setInputs(evaluate_test = TRUE, display_split = "test")
    test_id <- xiamen$split$region_id[xiamen$split$split == "test"][[1L]]
    stopifnot(grepl(test_id, output$predictions, fixed = TRUE))
  })
  cat("PASS: regression Shiny module legacy and prepared modes\n")
} else {
  cat("SKIP: regression Shiny module tests (shiny/bslib unavailable)\n")
}
