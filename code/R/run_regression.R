# 从仓库根目录运行：
# R_LIBS_USER="$PWD/.R-library" LC_ALL=en_US.UTF-8 Rscript --vanilla code/R/run_regression.R
local({
  for (path in c("code/R/data.R", "code/R/regression.R",
                 "code/preprocessing/read_xiamen.R")) {
    source(path, encoding = "UTF-8")
  }

  xiamen <- read_xiamen()
  base_features <- c("population_density", "road_density")
  selected_features <- c("population_density", "bus_count", "road_density")

  candidates <- list(
    linear_basic = list(
      label = "多元线性：基础特征", model_type = "linear",
      features = base_features, note = "起点方案：人口密度 + 道路密度"
    ),
    linear_bus = list(
      label = "多元线性：基础 + 公交站", model_type = "linear",
      features = selected_features, note = "验证集 MAE/RMSE 与调整 R² 均改善，选为最终线性方案"
    ),
    linear_bus_commercial = list(
      label = "多元线性：基础 + 公交站 + 商业 POI", model_type = "linear",
      features = c(selected_features, "commercial_poi"),
      note = "验证集改善不足 1%，商业 POI 系数不显著且调整 R² 下降，按简约原则不纳入"
    ),
    linear_full = list(
      label = "多元线性：全部候选特征", model_type = "linear",
      features = xiamen$features, note = "全特征基线"
    ),
    poisson_basic = list(
      label = "泊松：基础特征", model_type = "poisson",
      features = base_features, note = "泊松起点方案"
    ),
    poisson_bus = list(
      label = "泊松：基础 + 公交站", model_type = "poisson",
      features = selected_features, note = "与最终线性方案使用同一组特征，便于公平比较"
    ),
    poisson_full = list(
      label = "泊松：全部候选特征", model_type = "poisson",
      features = xiamen$features, note = "全特征基线"
    )
  )

  metric_value <- function(result, split, metric) {
    value <- result$metrics$value[
      result$metrics$split == split & result$metrics$metric == metric
    ]
    stopifnot(length(value) == 1L)
    value
  }

  validation_comparison <- do.call(rbind, lapply(candidates, function(spec) {
    result <- train_regression(xiamen, list(
      model_type = spec$model_type,
      features = spec$features,
      evaluate_test = FALSE
    ))
    adjusted_r2 <- if (spec$model_type == "linear") {
      summary(result$model)$adj.r.squared
    } else {
      NA_real_
    }
    dispersion <- if (spec$model_type == "poisson") {
      result$diagnostics$dispersion$dispersion
    } else {
      NA_real_
    }
    overdispersed <- if (spec$model_type == "poisson") {
      result$diagnostics$dispersion$overdispersed
    } else {
      NA
    }
    data.frame(
      candidate = spec$label,
      model_type = spec$model_type,
      features = paste(spec$features, collapse = ";"),
      train_MAE = metric_value(result, "train", "MAE"),
      train_RMSE = metric_value(result, "train", "RMSE"),
      validation_MAE = metric_value(result, "validation", "MAE"),
      validation_RMSE = metric_value(result, "validation", "RMSE"),
      train_adjusted_r2 = adjusted_r2,
      poisson_pearson_dispersion = dispersion,
      poisson_overdispersed = overdispersed,
      negative_predictions = sum(result$diagnostics$negative_predictions$negative_count),
      selected = identical(spec$model_type, "linear") &&
        identical(spec$features, selected_features),
      note = spec$note,
      stringsAsFactors = FALSE
    )
  }))
  rownames(validation_comparison) <- NULL

  candidate_metrics <- function(candidate) {
    row <- validation_comparison[
      validation_comparison$candidate == candidate, , drop = FALSE
    ]
    stopifnot(nrow(row) == 1L)
    row
  }
  linear_basic <- candidate_metrics("多元线性：基础特征")
  linear_bus <- candidate_metrics("多元线性：基础 + 公交站")
  linear_bus_commercial <- candidate_metrics("多元线性：基础 + 公交站 + 商业 POI")
  poisson_bus <- candidate_metrics("泊松：基础 + 公交站")
  stopifnot(
    linear_bus$validation_MAE < linear_basic$validation_MAE,
    linear_bus$validation_RMSE < linear_basic$validation_RMSE,
    linear_bus$train_adjusted_r2 > linear_basic$train_adjusted_r2,
    linear_bus_commercial$train_adjusted_r2 < linear_bus$train_adjusted_r2,
    linear_bus$validation_MAE < poisson_bus$validation_MAE,
    linear_bus$validation_RMSE < poisson_bus$validation_RMSE,
    isTRUE(poisson_bus$poisson_overdispersed)
  )

  # 方案已在验证集锁定；以下仅对最终线性模型和同特征泊松比较模型开启测试集评价。
  final_linear <- train_regression(xiamen, list(
    model_type = "linear",
    features = selected_features,
    evaluate_test = TRUE
  ))
  final_poisson <- train_regression(xiamen, list(
    model_type = "poisson",
    features = selected_features,
    evaluate_test = TRUE
  ))

  final_comparison_rows <- lapply(
    list(linear = final_linear, poisson = final_poisson),
    function(result) {
      model_type <- result$diagnostics$model_info$model_type
      dispersion <- if (model_type == "poisson") {
        result$diagnostics$dispersion$dispersion
      } else {
        NA_real_
      }
      overdispersed <- if (model_type == "poisson") {
        result$diagnostics$dispersion$overdispersed
      } else {
        NA
      }
      do.call(rbind, lapply(c("train", "validation", "test"), function(split_name) {
        residual_row <- result$diagnostics$residual_summary[
          result$diagnostics$residual_summary$split == split_name, , drop = FALSE
        ]
        negative_row <- result$diagnostics$negative_predictions[
          result$diagnostics$negative_predictions$split == split_name, , drop = FALSE
        ]
        data.frame(
          model_type = model_type,
          features = paste(selected_features, collapse = ";"),
          split = split_name,
          n = residual_row$n,
          MAE = residual_row$mae,
          RMSE = residual_row$rmse,
          mean_residual = residual_row$mean_residual,
          max_abs_residual = residual_row$max_abs_residual,
          negative_predictions = negative_row$negative_count,
          poisson_pearson_dispersion = dispersion,
          poisson_overdispersed = overdispersed,
          stringsAsFactors = FALSE
        )
      }))
    }
  )
  final_comparison <- do.call(rbind, final_comparison_rows)
  rownames(final_comparison) <- NULL

  test_predictions <- final_linear$predictions[
    final_linear$predictions$split == "test", , drop = FALSE
  ]
  test_predictions$observed_ride_count <- xiamen$data$ride_count[
    match(test_predictions$region_id, xiamen$data$region_id)
  ]
  test_predictions$residual <- (
    test_predictions$observed_ride_count - test_predictions$predicted_ride_count
  )
  test_predictions <- test_predictions[
    order(test_predictions$region_id, method = "radix"),
    c("region_id", "split", "predicted_ride_count",
      "observed_ride_count", "residual"),
    drop = FALSE
  ]
  rownames(test_predictions) <- NULL

  dir.create("results/models", recursive = TRUE, showWarnings = FALSE)
  dir.create("results/figures", recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(
    validation_comparison,
    "results/models/regression_validation_comparison.csv",
    row.names = FALSE, na = ""
  )
  utils::write.csv(
    final_comparison,
    "results/models/regression_final_comparison.csv",
    row.names = FALSE, na = ""
  )
  utils::write.csv(
    final_linear$interpretation,
    "results/models/regression_final_coefficients.csv",
    row.names = FALSE, na = ""
  )
  utils::write.csv(
    test_predictions,
    "results/models/regression_test_predictions.csv",
    row.names = FALSE, na = ""
  )

  validation_residuals <- final_linear$diagnostics$residuals[
    final_linear$diagnostics$residuals$split == "validation", , drop = FALSE
  ]
  grDevices::png(
    "results/figures/regression_validation_diagnostics.png",
    width = 1600, height = 1200, res = 150
  )
  old_par <- graphics::par(no.readonly = TRUE)
  graphics::par(mfrow = c(2, 2), mar = c(4.2, 4.2, 2.6, 1))
  graphics::plot(
    validation_residuals$observed_ride_count,
    validation_residuals$predicted_ride_count,
    pch = 19, col = grDevices::adjustcolor("#087f75", alpha.f = 0.7),
    xlab = "Observed ride count", ylab = "Predicted ride count",
    main = "Validation: observed vs predicted"
  )
  graphics::abline(0, 1, lty = 2, col = "#b03a2e")
  graphics::plot(
    validation_residuals$predicted_ride_count,
    validation_residuals$residual,
    pch = 19, col = grDevices::adjustcolor("#087f75", alpha.f = 0.7),
    xlab = "Predicted ride count", ylab = "Residual (observed - predicted)",
    main = "Validation: residuals"
  )
  graphics::abline(h = 0, lty = 2, col = "#b03a2e")
  stats::qqnorm(
    validation_residuals$residual,
    pch = 19, col = grDevices::adjustcolor("#087f75", alpha.f = 0.7),
    main = "Validation: residual Q-Q plot",
    xlab = "Theoretical quantiles", ylab = "Sample quantiles"
  )
  stats::qqline(validation_residuals$residual, col = "#b03a2e", lwd = 1.5)
  graphics::hist(
    validation_residuals$residual,
    breaks = 15, col = "#bfe3df", border = "white",
    xlab = "Residual", main = "Validation: residual distribution"
  )
  graphics::par(old_par)
  grDevices::dev.off()

  cat(sprintf(
    "Selected model: linear (%s)\n",
    paste(selected_features, collapse = ", ")
  ))
  test_linear <- final_comparison[
    final_comparison$model_type == "linear" &
      final_comparison$split == "test", , drop = FALSE
  ]
  test_poisson <- final_comparison[
    final_comparison$model_type == "poisson" &
      final_comparison$split == "test", , drop = FALSE
  ]
  cat(sprintf(
    "Locked test metrics: linear MAE %.3f, RMSE %.3f; poisson MAE %.3f, RMSE %.3f\n",
    test_linear$MAE, test_linear$RMSE, test_poisson$MAE, test_poisson$RMSE
  ))
})
