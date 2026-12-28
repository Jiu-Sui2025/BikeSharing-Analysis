# 从仓库根目录运行。基线和特征对照脚本仍可用于复现选型过程。
source("code/R/run_classification.R", local = TRUE, encoding = "UTF-8")

# 厦门 v1 的正式配置。显式列出特征，避免新增候选列时改变模型。
xiamen_classification_config <- function() {
  list(
    model_type = "logistic",
    features = c(
      "population_density", "commercial_poi", "residential_poi", "school_poi",
      "metro_count", "bus_count", "road_density"
    ),
    # 验证集 F1 最高的候选值。一个网格的概率恰好等于它，不能手动舍入。
    probability_cutoff = 0.36693889644119948,
    evaluate_test = FALSE
  )
}

run_locked_classification <- function(prepared = read_xiamen()) {
  config <- xiamen_classification_config()
  if (!identical(prepared$metadata$source, "Xiamen v1") ||
      !identical(prepared$metadata$observation_window, "2020-12-21/25 06:00-10:00 UTC+8")) {
    stop("固定方案仅适用于厦门 v1 的五天早高峰数据。")
  }

  # 与 B 的共享划分按编号核对，允许输入表的行顺序不同。
  shared <- utils::read.csv("data/processed/splits.csv", colClasses = "character", fileEncoding = "UTF-8")
  index <- match(prepared$data$region_id, shared$region_id)
  if (length(index) != nrow(shared) || anyNA(index) || anyDuplicated(index) ||
      !identical(prepared$split$split, shared$split[index])) {
    stop("网格编号或所属集合与厦门 v1 的共享划分不一致。")
  }
  development <- prepared$split$split %in% c("train", "validation")
  if (anyNA(prepared$data$population_density[development])) {
    stop("固定方案使用 B 填补后的人口密度，请用 read_xiamen() 读取基线数据。")
  }

  # 沿用 B 建表时的编号顺序。改变求和顺序产生的舍入误差会影响边界网格。
  canonical <- order(prepared$data$region_id, method = "radix")
  prepared$data <- prepared$data[canonical, , drop = FALSE]
  prepared$split <- prepared$split[canonical, , drop = FALSE]

  # 需求界值仍由训练集骑行量计算，474.5 仅用于核对数据版本。
  fit <- train_classification(prepared, config)
  if (fit$demand_cutoff != 474.5) stop("训练集需求界值与厦门 v1 不一致，请检查数据与划分。")
  fit
}

if (sys.nframe() == 0L) {
  fit <- run_locked_classification()
  cat(sprintf("厦门 v1 逻辑回归 · 需求界值 %.1f 次 · 固定概率阈值 %.17g\n",
              fit$demand_cutoff, fit$probability_cutoff))
  print(fit$metrics, row.names = FALSE)
}
