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

# 从实际入口检查模块连线。模型页只展示验证集，巡查页仍使用原有的预制结果。
entry <- new.env()
app <- source("code/app.R", chdir = TRUE, local = entry, encoding = "UTF-8")$value
stopifnot(inherits(app, "shiny.appobj"), grepl("classification-split", as.character(entry$ui)))
testServer(entry$server, {
  session$setInputs(page = "classification", `classification-split` = "validation",
                    `classification-rule` = "auto", `classification-errors_only` = TRUE)
  rows <- output[["classification-predictions"]]$html
  stopifnot(grepl("SIM-041", rows), !grepl("SIM-051", rows),
            grepl("SIM-051", output[["integration-priority"]]))
})
cat("PASS: app connects the live classification page and keeps demo priority predictions separate\n")
