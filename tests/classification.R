# 从仓库根目录运行 Rscript --vanilla tests/classification.R
for (path in c("code/R/data.R", "code/R/priority.R", "code/R/demo.R", "code/R/classification.R")) {
  source(path, encoding = "UTF-8")
}

local({
  # 三个集合交错排列。训练集的骑行量为 0、10、20、30、30，界值恰好为 30。
  ids <- sprintf("%03d", 1:9)
  prepared <- list(
    data = data.frame(region_id = ids, ride_count = c(0, 29, 10, 30, 20, 30, 30, 31, 30)),
    split = data.frame(region_id = ids, split = c(
      "train", "validation", "train", "test", "train", "validation", "train", "test", "train"
    ))
  )
  result <- build_demand_labels(prepared)
  stopifnot(
    identical(result$demand_cutoff, 30),
    identical(result$data$high_demand, c(0L, 0L, 0L, 1L, 0L, 1L, 1L, 1L, 1L)),
    result$class_counts["train", "1"] == 2L,
    result$class_counts["test", "0"] == 0L
  )

  # 分别改变验证集和测试集，训练集的界值和标签都应保持不变。
  train <- prepared$split$split == "train"
  for (subset_name in c("validation", "test")) {
    changed <- prepared
    changed$data$ride_count[changed$split$split == subset_name] <- 1000000
    updated <- build_demand_labels(changed)
    stopifnot(
      identical(updated$demand_cutoff, result$demand_cutoff),
      identical(updated$data$high_demand[train], result$data$high_demand[train])
    )
  }

  expect_error <- function(input, field) {
    err <- tryCatch(build_demand_labels(input), error = identity)
    stopifnot(inherits(err, "error"), grepl(field, conditionMessage(err), fixed = TRUE))
  }
  bad <- prepared
  bad$data$ride_count <- NULL
  expect_error(bad, "ride_count")
  bad <- prepared
  bad$split$region_id <- rev(ids)
  expect_error(bad, "region_id")
  bad <- prepared
  bad$data$region_id[2] <- bad$split$region_id[2] <- ids[1]
  expect_error(bad, "region_id")
  bad <- prepared
  bad$split$split[train] <- "validation"
  expect_error(bad, "train")
  bad <- prepared
  bad$split$split[1] <- "unknown"
  expect_error(bad, "split")
  bad <- prepared
  for (value in c(NA, Inf, -1, 0.5)) {
    bad$data$ride_count[1] <- value
    expect_error(bad, "ride_count")
  }
})
cat("PASS: tied cutoff, shared labels, split isolation and invalid inputs\n")

demo <- read_demo_bundle("data/demo")
prepared <- demo$prepared
result <- build_demand_labels(prepared)
stopifnot(
  identical(result$demand_cutoff, 702.75),
  identical(result$demand_cutoff, demo$demand_cutoff),
  identical(result$data[names(prepared$data)], prepared$data),
  !"high_demand" %in% names(prepared$data),
  identical(result$data$high_demand, as.integer(prepared$data$ride_count >= 703)),
  sum(result$class_counts) == 60L
)
cat("PASS: 60 demo regions, demand cutoff =", result$demand_cutoff, "\n")
print(result$class_counts)
