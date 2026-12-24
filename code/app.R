library(shiny)
library(bslib)

for (path in c("R/data.R", "R/priority.R", "R/demo.R",
               "modules/overview.R", "modules/preprocessing.R", "modules/descriptive.R",
               "modules/regression.R", "modules/classification.R", "modules/integration.R")) {
  source(path, local = TRUE, encoding = "UTF-8")
}
demo <- read_demo_bundle(file.path("..", "data", "demo"))

ui <- page_navbar(
  title = "共享单车需求分析",
  id = "page",
  selected = "overview",
  theme = bs_theme(version = 5, bg = "#f3f6f7", fg = "#172e38", primary = "#087f75"),
  header = tags$div(
    class = "container-fluid py-3",
    tags$div(class = "alert alert-warning mb-0", role = "note",
             tags$strong("模拟原型"),
             "　当前页面使用模拟数据和演示结果，仅供接口与流程验证。")
  ),
  nav_panel("项目概览", overview_ui("overview"), value = "overview"),
  nav_panel("数据预处理", preprocessing_ui("preprocessing"), value = "preprocessing"),
  nav_panel("描述性统计与可视化", descriptive_ui("descriptive", demo$prepared$features),
            value = "descriptive"),
  nav_panel("回归建模与预测", regression_ui("regression"), value = "regression"),
  nav_panel("高需求区域识别", classification_ui("classification"), value = "classification"),
  nav_panel("综合分析与实际应用", integration_ui("integration"), value = "integration")
)

server <- function(input, output, session) {
  overview_server("overview", demo$prepared)
  preprocessing_server("preprocessing", demo$prepared)
  descriptive_server("descriptive", demo$prepared)
  regression_server("regression", demo$regression)
  classification_server("classification", demo$classification, demo$demand_cutoff,
                        demo$probability_cutoff)
  integration_server("integration", demo$priority)
}

shinyApp(ui, server)
