# 从仓库根目录运行 Rscript --vanilla code/R/evaluate_classification.R --evaluate-test
source("code/R/classification_plan.R", local = TRUE, encoding = "UTF-8")

run_classification_test <- function(evaluate_test = FALSE, output_dir = NULL) {
  if (!isTRUE(evaluate_test)) {
    stop("测试集评价默认关闭。复现正式结果时请明确指定 evaluate_test = TRUE。")
  }

  # 先核对固定方案和共享划分。两次拟合均只使用相同的 346 个训练网格。
  prepared <- read_xiamen()
  locked <- run_locked_classification(prepared)
  canonical <- order(prepared$data$region_id, method = "radix")
  prepared$data <- prepared$data[canonical, , drop = FALSE]
  prepared$split <- prepared$split[canonical, , drop = FALSE]
  test_ids <- prepared$split$region_id[prepared$split$split == "test"]
  if (length(test_ids) != 78L) stop("厦门 v1 测试网格数与固定划分不一致。")

  # 只开启测试集评价，不改变特征和阈值。检查已有网格的预测与模型参数。
  config <- xiamen_classification_config()
  config$evaluate_test <- TRUE
  fit <- train_classification(prepared, config)
  prior <- subset(fit$predictions, split != "test")
  rownames(prior) <- NULL
  test <- subset(fit$predictions, split == "test")
  if (!identical(stats::coef(fit$model), stats::coef(locked$model)) ||
      !identical(fit$demand_cutoff, locked$demand_cutoff) ||
      !identical(fit$probability_cutoff, locked$probability_cutoff) ||
      !identical(prior, locked$predictions) || !identical(test$region_id, test_ids)) {
    stop("模型或预测与固定方案、共享划分不一致，未导出结果。")
  }

  # 只写出测试集汇总。网格级预测保留在内存中供综合巡查按 region_id 联接。
  counts <- fit$diagnostics$confusion_matrices$test
  metrics <- subset(fit$metrics, split == "test")
  scores <- setNames(metrics$value, metrics$metric)
  summary <- data.frame(
    split = "test", rule = "fixed", n = nrow(test), demand_cutoff = fit$demand_cutoff,
    probability_cutoff = fit$probability_cutoff,
    tp = counts["1", "1"], fp = counts["0", "1"],
    fn = counts["1", "0"], tn = counts["0", "0"],
    t(scores), row.names = NULL
  )
  if (!is.null(output_dir)) {
    write_classification_summary(summary, output_dir, "classification_test.csv")
  }
  list(summary = summary, confusion_matrix = counts, predictions = test)
}

if (sys.nframe() == 0L) {
  if (!identical(commandArgs(trailingOnly = TRUE), "--evaluate-test")) {
    stop("测试集评价默认关闭。复现正式结果时请在命令末尾加 --evaluate-test。")
  }
  result <- run_classification_test(evaluate_test = TRUE, output_dir = "results/models")
  print(result$confusion_matrix)
  print(result$summary, row.names = FALSE)
}
