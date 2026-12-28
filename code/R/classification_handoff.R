# 从仓库根目录加载。联调只读取传入的预测，加载脚本不会运行模型。
source("code/R/evaluate_classification.R", local = TRUE, encoding = "UTF-8")
source("code/R/priority.R", local = TRUE, encoding = "UTF-8")

check_classification_handoff <- function(regression_predictions, classification_result) {
  # 两张表即使互相匹配，也可能同时取错了集合。先和 B 的共享划分核对。
  shared <- utils::read.csv("data/processed/splits.csv", colClasses = "character", fileEncoding = "UTF-8")
  test_ids <- shared$region_id[shared$split == "test"]
  if (length(test_ids) != 78L || anyNA(test_ids) || anyDuplicated(test_ids)) {
    stop("请检查厦门 v1 的测试集划分。")
  }
  classification_predictions <- classification_result$predictions
  for (predictions in list(regression_predictions, classification_predictions)) {
    if (!is.data.frame(predictions) || !is.character(predictions[["region_id"]]) ||
        !identical(predictions[["split"]], rep("test", length(test_ids))) ||
        !setequal(predictions[["region_id"]], test_ids)) {
      stop("回归和分类预测须各包含厦门 v1 的 78 个测试网格，使用字符型 region_id 和 test 标记。")
    }
  }

  info <- classification_result$summary
  cutoff <- xiamen_classification_config()$probability_cutoff
  if (!is.data.frame(info) || !identical(info$split, "test") || !identical(info$rule, "fixed") ||
      !identical(info$n, length(test_ids)) || !identical(info$demand_cutoff, 474.5) ||
      !identical(info$probability_cutoff, cutoff)) {
    stop("请传入厦门 v1 固定方案的测试集评价结果。")
  }

  # 只传入预测字段。巡查按训练集的需求界值判断回归结果，分类另用概率阈值。
  reg_fields <- c("region_id", "split", "predicted_ride_count")
  cls_fields <- c("region_id", "split", "high_demand_prob", "predicted_label")
  if (!all(reg_fields %in% names(regression_predictions)) ||
      !all(cls_fields %in% names(classification_predictions))) {
    stop("请检查回归预测骑行量、分类概率与标签字段。")
  }
  result <- generate_priority_list(
    regression_predictions[reg_fields], classification_predictions[cls_fields],
    list(demand_cutoff = info$demand_cutoff)
  )
  rows <- result$priority
  if (any(rows$predicted_label != as.integer(rows$high_demand_prob >= cutoff))) {
    stop("分类标签与固定概率阈值不一致。")
  }
  result
}
