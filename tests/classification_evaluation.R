# 常规自测只检查开关和已保存的汇总表，不重新评价厦门测试集。
source("code/R/evaluate_classification.R", encoding = "UTF-8")

local({
  destination <- tempfile("classification-test-")
  guard <- function(...) {
    error <- tryCatch(run_classification_test(..., output_dir = destination), error = identity)
    inherits(error, "error") && grepl("评价默认关闭", conditionMessage(error), fixed = TRUE)
  }
  stopifnot(guard(), guard(FALSE), guard(NA), guard(1), guard("TRUE"), !dir.exists(destination))

  config <- xiamen_classification_config()
  saved <- read.csv("results/models/classification_test.csv")
  fields <- c("split", "rule", "n", "demand_cutoff", "probability_cutoff", "tp", "fp", "fn", "tn",
              "accuracy", "precision", "recall", "f1", "auc")
  stopifnot(
    identical(config$evaluate_test, FALSE), identical(names(saved), fields), nrow(saved) == 1L,
    saved$split == "test", saved$rule == "fixed", saved$n == 78L, saved$demand_cutoff == 474.5,
    identical(saved$probability_cutoff, config$probability_cutoff),
    saved$tp == 22L, saved$fp == 8L, saved$fn == 6L, saved$tn == 42L,
    saved$n == saved$tp + saved$fp + saved$fn + saved$tn
  )
  # 首次评价时，28 × 50 个高需求和普通网格配对中有 1300 对排对，无并列。
  expected <- with(saved, c(
    accuracy = (tp + tn) / n, precision = tp / (tp + fp), recall = tp / (tp + fn),
    f1 = 2 * tp / (2 * tp + fp + fn), auc = 1300 / ((tp + fn) * (fp + tn))
  ))
  stopifnot(isTRUE(all.equal(unlist(saved[names(expected)]), expected, tolerance = 1e-12)))
})
cat("PASS: explicit test opt-in and saved Xiamen classification summary (no new test predictions)\n")
