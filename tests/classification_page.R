# 从仓库根目录运行 Rscript --vanilla tests/classification_page.R
library(shiny)
library(bslib)
for (path in c("code/R/data.R", "code/R/priority.R", "code/R/demo.R",
               "code/R/classification.R", "code/modules/classification_model.R")) {
  source(path, encoding = "UTF-8")
}
prepared <- read_demo_bundle("data/demo")$prepared
auto <- train_classification(prepared)
fixed <- train_classification(prepared, list(probability_cutoff = 0.5))

# 独立训练的结果应与在页面切换阈值得到的结果一致。按区域编号核对，不依赖行顺序。
for (part in c("train", "validation")) {
  for (baseline in c(FALSE, TRUE)) {
    expected <- if (baseline) fixed else auto
    screen <- classification_view(prepared, auto, part, baseline)
    rows <- screen$rows
    index <- match(rows$region_id, expected$predictions$region_id)
    scores <- expected$metrics[expected$metrics$split == part, ]
    stopifnot(
      all(rows$split == part), !is.unsorted(-rows$high_demand_prob),
      identical(rows$predicted_label, expected$predictions$predicted_label[index]),
      identical(rows$ride_count, prepared$data$ride_count[match(rows$region_id, prepared$data$region_id)]),
      identical(screen$probability_cutoff, expected$probability_cutoff),
      identical(screen$evaluation$confusion_matrix, expected$diagnostics$confusion_matrices[[part]]),
      identical(unname(screen$evaluation$metrics), scores$value[match(names(screen$evaluation$metrics), scores$metric)])
    )
  }
}
stopifnot(inherits(try(classification_view(prepared, auto, "test"), silent = TRUE), "try-error"))
ui_html <- as.character(classification_model_ui("check"))
stopifnot(grepl("check-split", ui_html), grepl("check-rule", ui_html),
          !grepl('value="test"', ui_html, fixed = TRUE))
cat("PASS: training and validation views agree with separate fits, no test selector\n")

testServer(classification_model_server, args = list(prepared = prepared), {
  session$setInputs(split = "validation", rule = "auto", errors_only = FALSE)
  stopifnot(
    grepl("702.75", output$context$html, fixed = TRUE),
    grepl("66.7%", output$metrics$html, fixed = TRUE),
    grepl("10 个区域", output$matrix_title),
    grepl("命中", output$matrix$html),
    grepl("0.2931883", output$comparison$html, fixed = TRUE),
    grepl("SIM-049", output$predictions$html), !grepl("SIM-051", output$predictions$html),
    grepl("公交站数量", output$coefficients$html), grepl("1.0632", output$coefficients$html, fixed = TRUE),
    grepl("截距", output$intercept), grepl("40 个区域", output$diagnostics$html)
  )
  session$setInputs(errors_only = TRUE)
  stopifnot(grepl("3 / 10", output$row_summary),
            setequal(visible_rows()$region_id, c("SIM-041", "SIM-046", "SIM-043")))
  session$setInputs(rule = "baseline")
  stopifnot(grepl("精确率", output$metrics$html),
            grepl("没有预测为高需求", output$metrics$html),
            setequal(visible_rows()$region_id, c("SIM-047", "SIM-049", "SIM-043")))
  session$setInputs(split = "train", errors_only = FALSE)
  stopifnot(grepl("40 / 40", output$row_summary), grepl("SIM-001", output$predictions$html),
            !grepl("SIM-041", output$predictions$html))
  session$setInputs(split = "test")
  stopifnot(inherits(tryCatch(view(), error = identity), "shiny.silent.error"))
})
cat("PASS: Shiny metrics, matrix, filter, threshold, coefficients and split isolation\n")

# 验证集只有普通区域，0.5 下无错判。页面要说明阈值回退及指标缺失的原因。
single <- prepared
single$data$ride_count[single$split$split == "validation"] <- 0
testServer(classification_model_server, args = list(prepared = single), {
  session$setInputs(split = "validation", rule = "auto", errors_only = TRUE)
  stopifnot(grepl("验证集只有一类", output$comparison$html),
            grepl("无法计算", output$metrics$html),
            grepl("没有误报或漏报", output$predictions$html))
})
invalid <- prepared
invalid$data$bus_count <- 0
testServer(classification_model_server, args = list(prepared = invalid), {
  stopifnot(grepl("常数列", output$context$html))
})
cat("PASS: single-class validation, no errors to review and failed fit messages\n")

# 从实际入口核对五页共用的厦门网格和两种模型的验证集。
entry <- new.env()
app <- source("code/app.R", chdir = TRUE, local = entry, encoding = "UTF-8")$value
page <- htmltools::renderTags(entry$ui)
assignments <- read.csv("data/processed/splits.csv", colClasses = c(region_id = "character"))
ids <- function(html) {
  cells <- regmatches(html, gregexpr('<td data-label="区域">[^<]+', html))[[1]]
  sub('^<td data-label="区域">', "", cells)
}
stopifnot(inherits(app, "shiny.appobj"), grepl("classification-split", page$html),
          grepl("page-layout.css", page$head, fixed = TRUE), grepl("classification.css", page$head, fixed = TRUE),
          !grepl('data-value="integration"', page$html, fixed = TRUE),
          !grepl("模拟预测", page$html, fixed = TRUE),
          all(vapply(list.files("results/figures", pattern = "^xiamen_.*[.]png$"),
                     grepl, logical(1), x = page$html, fixed = TRUE)),
          grepl("exploration.css", page$head, fixed = TRUE),
          identical(entry$xiamen$metadata$source, "Xiamen v1"),
          identical(entry$xiamen$features, bike_features))
testServer(entry$server, {
  # testServer 不会像浏览器一样自动回传动态控件的初始选项。
  controls <- output[["regression-controls"]]$html
  inputs <- regmatches(controls, gregexpr("<input[^>]+>", controls))[[1]]
  selected <- inputs[grepl('name="regression-features"', inputs) & grepl("checked", inputs)]
  features <- sub('.*value="([^"]+)".*', '\\1', selected)
  stopifnot(setequal(features, c("population_density", "bus_count", "road_density")))
  session$setInputs(page = "classification", `classification-split` = "validation",
                    `regression-features` = features, `descriptive-field` = "ride_count",
                    `classification-rule` = "auto", `classification-errors_only` = FALSE,
                    `descriptive-scale` = "log", `descriptive-association_field` = "population_density")
  context <- output[["classification-context"]]$html
  scores <- output[["classification-metrics"]]$html
  comparison <- output[["classification-comparison"]]$html
  validation <- ids(output[["classification-predictions"]]$html)
  regression <- output[["regression-predictions"]]
  cells <- trimws(strsplit(regression, "<[^>]+>")[[1]])
  regression_ids <- cells[cells %in% assignments$region_id]
  cutoff <- train_classification(entry$xiamen)$probability_cutoff
  diagnostics <- output[["classification-diagnostics"]]$html
  stopifnot(
    grepl("499 个厦门活跃区域", output[["overview-status"]]),
    grepl("346", output[["preprocessing-split"]]), grepl("499", output[["descriptive-summary"]]),
    grepl("163", output[["preprocessing-population"]]),
    grepl("6,502", output[["descriptive-ride_overview"]]$html, fixed = TRUE),
    grepl("336 个有效网格", output[["descriptive-association_summary"]], fixed = TRUE),
    grepl("0.68", output[["descriptive-association_summary"]], fixed = TRUE),
    !is.null(output[["descriptive-distribution"]]$src),
    !is.null(output[["descriptive-association_plot"]]$src),
    grepl("尚未评价", output[["regression-model_summary"]]),
    grepl("254.442", output[["regression-metrics"]], fixed = TRUE),
    length(regression_ids) == 75L, setequal(regression_ids, validation), !grepl("SIM-", regression),
    grepl("厦门 v1", context), grepl("346 个训练网格", context), grepl("至少 475 次", context),
    length(validation) == 75L, setequal(validation, assignments$region_id[assignments$split == "validation"]),
    grepl("0.818", scores, fixed = TRUE), grepl("84.0%", scores, fixed = TRUE),
    grepl("命中 27　误报 4　漏报 8", comparison), grepl("住宅建筑", output[["classification-coefficients"]]$html),
    grepl("474.5", diagnostics, fixed = TRUE),
    grepl(sprintf("<code>%.17g</code>", cutoff), diagnostics, fixed = TRUE)
  )
  session$setInputs(`classification-errors_only` = TRUE)
  stopifnot(length(ids(output[["classification-predictions"]]$html)) == 12L,
            identical(scores, output[["classification-metrics"]]$html))
  session$setInputs(`classification-rule` = "baseline")
  stopifnot(grepl("21 / 75", output[["classification-row_summary"]]),
            grepl("<code>0.5</code>", output[["classification-diagnostics"]]$html, fixed = TRUE),
            grepl("72.0%", output[["classification-metrics"]]$html, fixed = TRUE))
  session$setInputs(`classification-split` = "train", `classification-rule` = "auto",
                    `classification-errors_only` = FALSE)
  training <- ids(output[["classification-predictions"]]$html)
  stopifnot(length(training) == 346L, setequal(training, assignments$region_id[assignments$split == "train"]),
            identical(comparison, output[["classification-comparison"]]$html),
            identical(regression, output[["regression-predictions"]]))
})
cat("PASS: five Xiamen pages, shared validation IDs and thresholds\n")

# 缺少数据文件时，验证应用仍能为五个页面显示明确的错误提示。
local({
  root <- tempfile("app-without-xiamen-")
  dir.create(root)
  stopifnot(file.copy("code", root, recursive = TRUE))
  missing <- new.env()
  log_lines <- capture.output(
    suppressWarnings(source(file.path(root, "code", "app.R"), chdir = TRUE, local = missing, encoding = "UTF-8")),
    type = "message"
  )
  html <- as.character(missing$ui)
  titles <- c("项目概览", "数据预处理", "描述性统计与可视化", "回归建模与预测", "高需求区域识别")
  stopifnot(is.null(missing$xiamen), any(grepl("厦门 v1 数据读取失败", log_lines)),
            all(vapply(paste0(titles, "暂时不可用"), grepl, logical(1), x = html, fixed = TRUE)),
            grepl("rides.csv", html, fixed = TRUE), !grepl("classification-split", html),
            !grepl("regression-controls", html),
            !grepl('data-value="integration"', html, fixed = TRUE))
})
cat("PASS: missing data files show an error on each Xiamen page\n")
