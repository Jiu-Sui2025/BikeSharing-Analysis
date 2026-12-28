# 从仓库根目录运行 Rscript --vanilla code/R/run_classification.R。
# 在 RStudio 中用 source() 加载后，调用 run_classification_baseline() 即可查看结果。
source("code/R/data.R", local = TRUE, encoding = "UTF-8")
source("code/preprocessing/read_xiamen.R", local = TRUE, encoding = "UTF-8")
source("code/R/classification.R", local = TRUE, encoding = "UTF-8")

# 先在整个集合上应用同一个阈值。可选的分组只用于汇总，不能用来重新选阈值。
classification_scores <- function(prepared, fit, split, fixed, groups = NULL) {
  view <- classification_view(prepared, fit, split, baseline = fixed)
  score_row <- function(evaluation) {
    counts <- evaluation$confusion_matrix
    data.frame(
      split = split, rule = if (fixed) "fixed" else fit$diagnostics$threshold_selection$method,
      n = sum(counts), demand_cutoff = fit$demand_cutoff,
      probability_cutoff = view$probability_cutoff,
      tp = counts["1", "1"], fp = counts["0", "1"],
      fn = counts["1", "0"], tn = counts["0", "0"],
      t(evaluation$metrics), row.names = NULL
    )
  }
  overall <- score_row(view$evaluation)
  if (is.null(groups)) return(overall)

  # 页面按预测概率排序。按区域编号找回每行所属的组，不能依赖原表行号。
  if (anyNA(groups) || anyDuplicated(names(groups)) || !setequal(names(groups), view$rows$region_id)) {
    stop("分组与预测区域无法一一对齐。")
  }
  group <- groups[view$rows$region_id]
  result <- data.frame(group = "all", overall)
  for (name in sort(unique(group))) {
    rows <- view$rows[group == name, , drop = FALSE]
    evaluation <- evaluate_classification(rows$actual, rows$high_demand_prob, rows$predicted_label)
    result <- rbind(result, data.frame(group = name, score_row(evaluation)))
  }
  result
}

write_classification_summary <- function(comparison, output_dir, filename) {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  # 用 17 位有效数字保存阈值，避免读回时改变边界样本的归类。
  comparison$probability_cutoff <- sprintf("%.17g", comparison$probability_cutoff)
  utils::write.csv(comparison, file.path(output_dir, filename),
                   row.names = FALSE, fileEncoding = "UTF-8")
}

run_classification_baseline <- function(output_dir = NULL) {
  # 沿用 B 的空间划分和训练集填补结果。默认使用七个基础特征，不加入围栏数。
  prepared <- read_xiamen()
  fit <- train_classification(prepared, list(
    model_type = "logistic", features = prepared$features, evaluate_test = FALSE
  ))

  # 同一批概率分别按 0.5 和验证集选出的阈值判定。训练集不再单独选阈值。
  comparison <- rbind(
    classification_scores(prepared, fit, "train", TRUE),
    classification_scores(prepared, fit, "train", FALSE),
    classification_scores(prepared, fit, "validation", TRUE),
    classification_scores(prepared, fit, "validation", FALSE)
  )
  if (!is.null(output_dir)) {
    write_classification_summary(comparison, output_dir, "classification_baseline.csv")
  }
  list(fit = fit, comparison = comparison)
}

# 直接执行脚本才写入交付目录，source() 加载脚本不会覆盖已有结果。
if (sys.nframe() == 0L) {
  baseline <- run_classification_baseline("results/models")
  print(baseline$comparison, digits = 6, row.names = FALSE)
}
