# 从仓库根目录运行 Rscript --vanilla tests/classification_xiamen.R
source("code/R/run_classification.R", encoding = "UTF-8")

local({
  prepared <- read_xiamen()
  destination <- tempfile("classification-")
  result <- run_classification_baseline(destination)
  fit <- result$fit
  rows <- result$comparison
  pred <- fit$predictions
  split <- prepared$split$split
  train <- split == "train"
  test <- split == "test"
  cutoff <- unname(quantile(prepared$data$ride_count[train], 0.75, type = 7))
  stopifnot(
    nobs(fit$model) == 346L, fit$model$converged,
    identical(attr(terms(fit$model), "term.labels"), bike_features),
    identical(cutoff, 474.5), identical(fit$demand_cutoff, cutoff), all(rows$demand_cutoff == cutoff),
    identical(rows$split, c("train", "train", "validation", "validation")),
    identical(rows$probability_cutoff, rep(c(0.5, fit$probability_cutoff), 2)),
    identical(pred$region_id, prepared$data$region_id[!test]),
    identical(pred$split, split[!test]), !"test" %in% fit$metrics$split,
    !length(fit$diagnostics$fit_summary$issues)
  )

  # 只用验证集的概率和实际骑行量，逐一计算每个候选阈值的 F1。
  val <- subset(pred, split == "validation")
  y <- prepared$data$ride_count[match(val$region_id, prepared$data$region_id)] >= cutoff
  p <- val$high_demand_prob
  thresholds <- sort(unique(c(0.5, p)), decreasing = TRUE)
  scores <- vapply(thresholds, function(threshold) {
    high <- p >= threshold
    2 * sum(y & high) / (sum(y) + sum(high))
  }, numeric(1))
  selection <- fit$diagnostics$threshold_selection
  stopifnot(
    length(p) == 75L, sum(y) == 35L, selection$method == "validation_f1",
    identical(thresholds, selection$candidates$probability_cutoff),
    identical(scores, selection$candidates$f1),
    sum(scores == max(scores)) == 1L, thresholds[which.max(scores)] == fit$probability_cutoff,
    all(val$predicted_label == (p >= fit$probability_cutoff))
  )

  # AUC 用全部正负样本对独立核验。阈值改变时排序不变。
  pairs <- outer(p[y], p[!y], "-")
  auc <- mean(pairs > 0) + 0.5 * mean(pairs == 0)
  comparison <- subset(rows, split == "validation")
  stopifnot(
    identical(comparison$rule, c("fixed", "validation_f1")),
    all(comparison$tp == c(17, 27)), all(comparison$fp == c(3, 4)),
    all(comparison$fn == c(18, 8)), all(comparison$tn == c(37, 36)),
    all(comparison$accuracy == c(54/75, 63/75)),
    all(comparison$precision == c(17/20, 27/31)), all(comparison$recall == c(17/35, 27/35)),
    all(comparison$auc == auc), all(comparison$f1 == c(34/55, 54/66)),
    all(rows$n == rows$tp + rows$fp + rows$fn + rows$tn)
  )

  # 在副本中替换测试集的特征和答案，模型与验证集阈值应完全不变。
  changed <- prepared
  changed$data[test, c("ride_count", bike_features)] <- 0
  other <- train_classification(changed)
  stopifnot(
    identical(coef(fit$model), coef(other$model)), identical(fit$predictions, other$predictions),
    identical(fit$metrics, other$metrics), identical(fit$diagnostics, other$diagnostics)
  )

  # 导出再读回时保留阈值的完整精度，保证恰好处在边界的网格仍判为高需求。
  filename <- "classification_baseline.csv"
  exported <- read.csv(file.path(destination, filename))
  reference <- read.csv(file.path("results/models", filename))
  stopifnot(
    identical(list.files(destination), filename), nrow(exported) == 4L,
    setequal(exported$split, c("train", "validation")), !"region_id" %in% names(exported),
    identical(exported$probability_cutoff, rows$probability_cutoff),
    isTRUE(all.equal(exported, rows, tolerance = 1e-12)),
    isTRUE(all.equal(reference, rows, tolerance = 1e-8))
  )
})
cat("PASS: Xiamen v1 baseline, validation F1 and AUC, test isolation and CSV precision\n")
