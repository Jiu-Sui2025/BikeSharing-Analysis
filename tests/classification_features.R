# 从仓库根目录运行 Rscript --vanilla tests/classification_features.R
source("code/R/compare_classification.R", encoding = "UTF-8")

local({
  prepared <- read_xiamen()
  destination <- tempfile("features-")
  result <- compare_classification_features(destination)
  rows <- result$comparison
  full <- result$fits$with_population
  reduced <- result$fits$without_population
  stopifnot(
    identical(attr(terms(full$model), "term.labels"), bike_features),
    identical(attr(terms(reduced$model), "term.labels"), setdiff(bike_features, "population_density")),
    identical(full$predictions$region_id, reduced$predictions$region_id),
    nrow(rows) == 12L, all(rows$split == "validation"), all(rows$demand_cutoff == 474.5),
    !anyDuplicated(rows[c("feature_set", "rule", "group")])
  )

  # 直接从 B 的人口表核对填补标记，按原始网格顺序复算每组的结果。
  support <- read.csv("data/processed/population_support.csv", colClasses = c(region_id = "character"))
  ids <- prepared$data$region_id
  index <- match(ids, support$region_id)
  train <- prepared$split$split == "train"
  validation <- prepared$split$split == "validation"
  imputed <- is.na(support$observed_density[index])
  stopifnot(!anyNA(index), sum(imputed[train]) == 126L, sum(imputed[validation]) == 15L)
  actual <- prepared$data$ride_count[validation] >= 474.5
  groups <- list(all = rep(TRUE, length(actual)),
                 observed = !imputed[validation], imputed = imputed[validation])
  # 分组依据区域编号。调换顺序不影响结果，编号缺失或重复则必须报错。
  labels <- setNames(ifelse(groups$imputed, "imputed", "observed"), ids[validation])
  check_groups <- function(x) classification_scores(prepared, full, "validation", FALSE, x)
  stopifnot(
    identical(check_groups(labels), check_groups(rev(labels))),
    inherits(try(check_groups(labels[-1]), silent = TRUE), "try-error"),
    inherits(try(check_groups(c(labels, labels[1])), silent = TRUE), "try-error")
  )
  for (model in names(result$fits)) {
    fit <- result$fits[[model]]
    pred <- subset(fit$predictions, split == "validation")
    stopifnot(
      nobs(fit$model) == 346L, fit$model$converged, !length(fit$diagnostics$fit_summary$issues),
      identical(pred$region_id, ids[validation]), !"test" %in% fit$predictions$split,
      !"test" %in% fit$metrics$split, fit$diagnostics$threshold_selection$method == "validation_f1"
    )
    rules <- c(fixed = 0.5, validation_f1 = fit$probability_cutoff)
    for (method in names(rules)) {
      part <- rows[rows$feature_set == model & rows$rule == method, ]
      high <- pred$high_demand_prob >= rules[[method]]
      stopifnot(nrow(part) == 3L, all(part$probability_cutoff == rules[[method]]))
      for (name in names(groups)) {
        keep <- groups[[name]]
        row <- part[part$group == name, ]
        stopifnot(
          nrow(row) == 1L, row$n == sum(keep),
          row$tp == sum(keep & high & actual), row$fp == sum(keep & high & !actual),
          row$fn == sum(keep & !high & actual), row$tn == sum(keep & !high & !actual)
        )
      }
    }
  }

  # 对照保留人口密度的旧基线，并验证六特征方案及汇总文件。
  baseline <- subset(run_classification_baseline()$comparison, split == "validation")
  matched <- subset(rows, feature_set == "with_population" & group == "all")
  other <- subset(rows, feature_set == "without_population" & group == "all")
  filename <- "classification_features.csv"
  exported <- read.csv(file.path(destination, filename))
  reference <- read.csv(file.path("results/models", filename))
  stopifnot(
    identical(as.list(matched[names(baseline)]), as.list(baseline)),
    all(other$auc == 0.7), all(other$f1 == c(8/40, 62/87)),
    identical(list.files(destination), filename), !"region_id" %in% names(exported),
    identical(exported$probability_cutoff, rows$probability_cutoff),
    isTRUE(all.equal(exported, rows, tolerance = 1e-12)),
    isTRUE(all.equal(reference, rows, tolerance = 1e-8))
  )
})
cat("PASS: population feature comparison, shared thresholds, subgroup counts and validation export\n")
