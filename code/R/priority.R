generate_priority_list <- function(regression_predictions, classification_predictions, config) {
  regression_fields <- c("region_id", "predicted_ride_count")
  classification_fields <- c("region_id", "high_demand_prob", "predicted_label")
  if (!is.data.frame(regression_predictions) || !is.data.frame(classification_predictions) ||
      !all(regression_fields %in% names(regression_predictions)) ||
      !all(classification_fields %in% names(classification_predictions))) {
    stop("两张预测表必须提供约定字段。")
  }

  reg_ids <- regression_predictions$region_id
  cls_ids <- classification_predictions$region_id
  for (ids in list(reg_ids, cls_ids)) {
    if (!is.character(ids) || !length(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) ||
        anyDuplicated(ids)) stop("预测结果的区域编号须为非空且唯一的字符。")
  }
  if (!setequal(reg_ids, cls_ids)) stop("两张预测表的区域编号覆盖不同。")

  index <- match(reg_ids, cls_ids)
  count <- regression_predictions$predicted_ride_count
  probability <- classification_predictions$high_demand_prob[index]
  label <- classification_predictions$predicted_label[index]
  cutoff <- config$demand_cutoff
  if (!is.numeric(cutoff) || length(cutoff) != 1L || !is.finite(cutoff) || cutoff < 0 ||
      !is.numeric(count) || any(!is.finite(count) | count < 0) ||
      !is.numeric(probability) || any(!is.finite(probability) | probability < 0 | probability > 1) ||
      !(is.integer(label) || is.double(label)) || !all(label %in% c(0, 1))) {
    stop("请检查需求界值、预测骑行量、概率和 0/1 标签。")
  }

  count_high <- count >= cutoff
  score <- (rank(count, ties.method = "average") +
              rank(probability, ties.method = "average")) / (2 * length(count))
  priority <- data.frame(
    region_id = reg_ids, predicted_ride_count = count, high_demand_prob = probability,
    regression_high = count_high, predicted_label = label, score = score,
    review_required = count_high != as.logical(label)
  )
  priority <- priority[order(-priority$score, priority$region_id, method = "radix"), , drop = FALSE]
  rownames(priority) <- NULL
  priority <- cbind(priority_rank = seq_len(nrow(priority)), priority)
  list(priority = priority, join_report = list(matched_regions = length(reg_ids)))
}
