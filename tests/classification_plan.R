# 从仓库根目录运行 Rscript --vanilla tests/classification_plan.R
source("code/R/classification_plan.R", encoding = "UTF-8")

local({
  prepared <- read_xiamen()
  config <- xiamen_classification_config()
  locked <- run_locked_classification(prepared)
  selection <- locked$diagnostics$threshold_selection
  predictions <- locked$predictions
  baseline <- read.csv("results/models/classification_baseline.csv")
  reference <- subset(baseline, split == "validation" & rule == "validation_f1")
  stopifnot(
    config$model_type == "logistic", identical(config$features, bike_features),
    identical(config$evaluate_test, FALSE), identical(locked$demand_cutoff, 474.5),
    identical(locked$probability_cutoff, reference$probability_cutoff),
    selection$method == "fixed", nrow(selection$candidates) == 1L,
    nobs(locked$model) == 346L, nrow(predictions) == 421L,
    identical(predictions$region_id, prepared$data$region_id[prepared$split$split != "test"]),
    !"test" %in% locked$metrics$split, !"test" %in% names(locked$diagnostics$confusion_matrices)
  )

  # 独立复现选型实验。正式入口无需搜索阈值，也应得到相同的概率、标签和指标。
  experiment <- train_classification(prepared)
  stopifnot(
    experiment$diagnostics$threshold_selection$method == "validation_f1",
    identical(predictions, experiment$predictions), identical(locked$metrics, experiment$metrics),
    identical(locked$diagnostics$confusion_matrices, experiment$diagnostics$confusion_matrices)
  )
  # 用当前 R 环境复算的候选概率定位边界网格，再检查固定方案的分类。
  boundary <- predictions$split == "validation" & predictions$high_demand_prob == experiment$probability_cutoff
  stopifnot(sum(boundary) == 1L, predictions$predicted_label[boundary] == 1L)

  # 输入顺序和附加候选列不能改变固定方案。倒序也要保住阈值边界处的网格。
  reordered <- read_xiamen(include_fence = TRUE)
  index <- rev(seq_len(nrow(reordered$data)))
  reordered$data <- reordered$data[index, ]
  reordered$split <- reordered$split[index, ]
  stopifnot(identical(run_locked_classification(reordered)$predictions, predictions))

  # 在副本中替换验证集答案。若重新选阈值，单一类别会触发回退到 0.5。
  changed <- prepared
  changed$data$ride_count[changed$split$split == "validation"] <- 0
  replay <- run_locked_classification(changed)
  stopifnot(identical(replay$predictions, predictions),
            identical(replay$probability_cutoff, locked$probability_cutoff),
            replay$diagnostics$threshold_selection$method == "fixed")

  # 用零替换副本中的测试集输入，固定方案返回的结果应完全不受影响。
  masked <- prepared
  masked$data[masked$split$split == "test", c(config$features, "ride_count")] <- 0
  isolated <- run_locked_classification(masked)
  stopifnot(identical(isolated$predictions, predictions), identical(isolated$metrics, locked$metrics),
            identical(isolated$diagnostics, locked$diagnostics))

  # 对调一个训练网格和一个验证网格，集合大小不变也应被发现。
  swapped <- prepared
  pair <- match(c("train", "validation"), swapped$split$split)
  swapped$split$split[pair] <- rev(swapped$split$split[pair])
  wrong_window <- prepared
  wrong_window$metadata$observation_window <- "全天"
  wrong_cutoff <- prepared
  train <- prepared$split$split == "train"
  wrong_cutoff$data$ride_count[train] <- prepared$data$ride_count[train] + 1
  rejects <- function(input, reason) {
    error <- tryCatch(run_locked_classification(input), error = identity)
    inherits(error, "error") && grepl(reason, conditionMessage(error), fixed = TRUE)
  }
  stopifnot(
    rejects(wrong_window, "厦门 v1"),
    rejects(read_xiamen(observed = TRUE), "人口密度"),
    rejects(swapped, "共享划分"), rejects(wrong_cutoff, "需求界值")
  )
})
cat("PASS: locked Xiamen v1 features and threshold, row order, split checks and isolation\n")
