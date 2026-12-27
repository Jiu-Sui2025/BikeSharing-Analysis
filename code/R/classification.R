# 从 prepare_data() 的结果构造真实标签，保留原表的区域顺序和特征列。
build_demand_labels <- function(prepared) {
  if (!is.list(prepared) || !all(c("data", "split") %in% names(prepared))) {
    stop("prepared 必须包含 data 和 split 两张表。")
  }
  data <- prepared$data
  assignments <- prepared$split
  if (!is.data.frame(data) || !all(c("region_id", "ride_count") %in% names(data)) ||
      !is.data.frame(assignments) || !all(c("region_id", "split") %in% names(assignments))) {
    stop("data 需要 region_id 和 ride_count，划分表需要 region_id 和 split。")
  }

  ids <- data$region_id
  if (!is.character(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) ||
      anyDuplicated(ids) || !identical(ids, assignments$region_id)) {
    stop("两张表的 region_id 必须非空、唯一且逐行一致。")
  }
  subsets <- c("train", "validation", "test")
  if (!setequal(assignments$split, subsets)) {
    stop("split 只能包含 train、validation 和 test，且每个集合都须有样本。")
  }
  counts <- data$ride_count
  if (!is.numeric(counts) || any(!is.finite(counts) | counts < 0 | counts != floor(counts))) {
    stop("ride_count 必须是无缺失的非负整数。")
  }

  # 只用训练集确定界值，再将同一个界值应用到全部区域。
  train <- assignments$split == "train"
  demand_cutoff <- stats::quantile(counts[train], probs = 0.75, type = 7, names = FALSE)
  data$high_demand <- as.integer(counts >= demand_cutoff)

  # 即使某一类没有样本，也保留对应的零计数，方便核查划分。
  class_counts <- table(
    split = factor(assignments$split, levels = subsets),
    high_demand = factor(data$high_demand, levels = 0:1)
  )
  list(data = data, demand_cutoff = demand_cutoff, class_counts = class_counts)
}
