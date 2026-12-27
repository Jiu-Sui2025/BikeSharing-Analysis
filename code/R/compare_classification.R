# 从仓库根目录运行 Rscript --vanilla code/R/compare_classification.R。
source("code/R/run_classification.R", local = TRUE, encoding = "UTF-8")

compare_classification_features <- function(output_dir = NULL) {
  prepared <- read_xiamen()
  # 原始版只用于标记验证网格是否经过填补，两组模型都用同一份基线数据。
  observed <- read_xiamen(observed = TRUE)
  validation <- observed$split$split == "validation"
  groups <- setNames(
    ifelse(is.na(observed$data$population_density[validation]), "imputed", "observed"),
    observed$data$region_id[validation]
  )

  # setdiff 只去掉人口密度，保留其余特征和全部训练网格。
  feature_sets <- list(
    with_population = prepared$features,
    without_population = setdiff(prepared$features, "population_density")
  )
  fits <- lapply(feature_sets, function(features) {
    train_classification(prepared, list(
      model_type = "logistic", features = features, evaluate_test = FALSE
    ))
  })

  # 每个模型只拟合一次，分别查看固定阈值和验证集 F1 最高的阈值。
  scores <- function(fit) {
    rbind(
      classification_scores(prepared, fit, "validation", TRUE, groups),
      classification_scores(prepared, fit, "validation", FALSE, groups)
    )
  }
  comparison <- rbind(
    data.frame(feature_set = "with_population", scores(fits$with_population)),
    data.frame(feature_set = "without_population", scores(fits$without_population))
  )
  if (!is.null(output_dir)) {
    write_classification_summary(comparison, output_dir, "classification_features.csv")
  }
  list(fits = fits, comparison = comparison)
}

if (sys.nframe() == 0L) {
  result <- compare_classification_features("results/models")
  print(subset(result$comparison, group == "all"), digits = 6, row.names = FALSE)
}
