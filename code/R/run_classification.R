# 从仓库根目录运行 Rscript --vanilla code/R/run_classification.R。
# 在 RStudio 中用 source() 加载后，调用 run_classification_baseline() 即可查看结果。
source("code/R/data.R", local = TRUE, encoding = "UTF-8")
source("code/preprocessing/read_xiamen.R", local = TRUE, encoding = "UTF-8")
source("code/R/classification.R", local = TRUE, encoding = "UTF-8")

run_classification_baseline <- function(output_dir = NULL) {
  # 沿用 B 的空间划分和训练集填补结果。默认使用七个基础特征，不加入围栏数。
  prepared <- read_xiamen()
  fit <- train_classification(prepared, list(
    model_type = "logistic", features = prepared$features, evaluate_test = FALSE
  ))

  # 同一批概率分别按 0.5 和验证集选出的阈值判定。训练集不再单独选阈值。
  score_row <- function(split, fixed) {
    view <- classification_view(prepared, fit, split, baseline = fixed)
    counts <- view$evaluation$confusion_matrix
    data.frame(
      split = split, rule = if (fixed) "fixed" else fit$diagnostics$threshold_selection$method,
      n = nrow(view$rows), demand_cutoff = fit$demand_cutoff,
      probability_cutoff = view$probability_cutoff,
      tp = counts["1", "1"], fp = counts["0", "1"],
      fn = counts["1", "0"], tn = counts["0", "0"],
      t(view$evaluation$metrics), row.names = NULL
    )
  }
  comparison <- rbind(
    score_row("train", TRUE), score_row("train", FALSE),
    score_row("validation", TRUE), score_row("validation", FALSE)
  )
  if (!is.null(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    # 只导出汇总指标。用 17 位有效数字保存阈值，避免读回时改变边界样本的归类。
    export <- comparison
    export$probability_cutoff <- sprintf("%.17g", comparison$probability_cutoff)
    utils::write.csv(export, file.path(output_dir, "classification_baseline.csv"),
                     row.names = FALSE, fileEncoding = "UTF-8")
  }
  list(fit = fit, comparison = comparison)
}

# 直接执行脚本才写入交付目录，source() 加载脚本不会覆盖已有结果。
if (sys.nframe() == 0L) {
  baseline <- run_classification_baseline("results/models")
  print(baseline$comparison, digits = 6, row.names = FALSE)
}
