# 仅读取共享网格编号。预测值全部为模拟值，不需要 C 的文件，也不重新评价测试集。
source("code/R/classification_handoff.R", encoding = "UTF-8")

local({
  shared <- read.csv("data/processed/splits.csv", colClasses = "character", fileEncoding = "UTF-8")
  ids <- sort(shared$region_id[shared$split == "test"], method = "radix")
  n <- length(ids)
  cutoff <- xiamen_classification_config()$probability_cutoff
  reg <- data.frame(
    region_id = ids, split = "test", predicted_ride_count = c(500, 474.5, 474.49, rep(0, n - 3L)),
    observed_ride_count = NA_real_, residual = NA_real_
  )
  prob <- c(0.95, cutoff - 1e-8, cutoff, rep(0.1, n - 3L))
  cls <- list(
    summary = data.frame(split = "test", rule = "fixed", n = n, demand_cutoff = 474.5,
                         probability_cutoff = cutoff),
    predictions = data.frame(region_id = ids, split = "test", high_demand_prob = prob,
                             predicted_label = as.integer(prob >= cutoff))
  )

  # 第 2、3 个网格分别恰好达到回归和分类的界值。两者综合分数相同，按编号排序。
  result <- check_classification_handoff(reg, cls)
  rows <- result$priority
  stopifnot(
    result$join_report$matched_regions == 78L, identical(rows$region_id, ids),
    identical(rows$priority_rank, seq_len(n)), identical(which(rows$review_required), 2:3),
    identical(which(rows$regression_high), 1:2), identical(which(rows$predicted_label == 1), c(1L, 3L)),
    identical(rows$score, c(1, 76.5 / n, 76.5 / n, rep(38 / n, n - 3L))),
    identical(result, check_classification_handoff(reg[n:1, ], cls))
  )
  shuffled <- cls
  shuffled$predictions <- cls$predictions[n:1, ]
  stopifnot(identical(result, check_classification_handoff(reg, shuffled)))

  rejects <- function(regression = reg, classification = cls) {
    inherits(try(check_classification_handoff(regression, classification), silent = TRUE), "try-error")
  }
  stopifnot(
    rejects(reg[-1, ]), rejects(reg[c(2L, 2:n), ]), rejects(transform(reg, split = "validation")),
    rejects(transform(reg, region_id = factor(region_id))), rejects(transform(reg, split = NULL)),
    rejects(transform(reg, predicted_ride_count = NULL)), rejects(transform(reg, predicted_ride_count = -1))
  )
  # C、D 同时混入相同的模拟编号时，仅比较两张预测表无法发现问题。
  wrong <- cls
  wrong$predictions$region_id[1] <- "SIM-001"
  stopifnot(rejects(transform(reg, region_id = wrong$predictions$region_id), wrong))
  wrong <- cls
  wrong$predictions$split[1] <- "train"
  stopifnot(rejects(classification = wrong))
  wrong <- cls
  wrong$predictions$predicted_label[3] <- 0L
  stopifnot(rejects(classification = wrong))
  wrong <- cls
  wrong$summary$probability_cutoff <- round(cutoff, 4)
  stopifnot(rejects(classification = wrong))
  wrong <- cls
  wrong$summary$demand_cutoff <- cutoff
  stopifnot(rejects(classification = wrong))
})
cat("PASS: classification handoff, shared IDs, cutoffs, ranks and review flags (synthetic predictions)\n")
