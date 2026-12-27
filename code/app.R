library(shiny)
library(bslib)

for (path in c("R/data.R", "R/priority.R", "R/demo.R", "R/classification.R",
               "preprocessing/read_xiamen.R",
               "modules/overview.R", "modules/preprocessing.R", "modules/descriptive.R",
               "modules/regression.R", "modules/classification_model.R", "modules/integration.R")) {
  source(path, local = TRUE, encoding = "UTF-8")
}
demo <- read_demo_bundle(file.path("..", "data", "demo"))

# Shiny 以 code 为工作目录。单独读取分类数据，巡查名单继续使用成对的模拟预测。
classification_data <- tryCatch(
  read_xiamen(path = file.path("..", "data", "processed")),
  error = function(e) {
    message("厦门 v1 数据读取失败。", conditionMessage(e))
    NULL
  }
)
classification_page <- if (is.null(classification_data)) {
  div(class = "alert alert-danger", role = "alert",
      strong("高需求区域识别暂时不可用。"),
      "请检查 data/processed 下的 rides.csv、population_support.csv、osm_features.csv ",
      "和 splits.csv 及其区域编号，修复后重新启动应用。")
} else {
  classification_model_ui("classification")
}

ui <- page_navbar(
  title = "共享单车需求分析",
  id = "page",
  selected = "overview",
  theme = bs_theme(version = 5, bg = "#f3f6f7", fg = "#172e38", primary = "#087f75"),
  header = conditionalPanel(
    condition = "input.page !== 'classification'",
    class = "container-fluid py-3",
    tags$div(class = "alert alert-warning mb-0", role = "note",
             tags$strong("模拟演示"),
             "　当前页使用模拟数据。厦门 v1 数据仅用于“高需求区域识别”页。")
  ),
  nav_panel("项目概览", overview_ui("overview"), value = "overview"),
  nav_panel("数据预处理", preprocessing_ui("preprocessing"), value = "preprocessing"),
  nav_panel("描述性统计与可视化", descriptive_ui("descriptive", demo$prepared$features),
            value = "descriptive"),
  nav_panel("回归建模与预测", regression_ui("regression"), value = "regression"),
  nav_panel("高需求区域识别", classification_page, value = "classification"),
  nav_panel("综合分析与实际应用", integration_ui("integration"), value = "integration")
)

server <- function(input, output, session) {
  overview_server("overview", demo$prepared)
  preprocessing_server("preprocessing", demo$prepared)
  descriptive_server("descriptive", demo$prepared)
  regression_server("regression", demo$regression)
  if (!is.null(classification_data)) {
    classification_model_server("classification", classification_data)
  }
  integration_server("integration", demo$priority)
}

shinyApp(ui, server)
