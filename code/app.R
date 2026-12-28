library(shiny)
library(bslib)

for (path in c("R/data.R", "R/priority.R", "R/demo.R", "R/regression.R",
               "preprocessing/read_xiamen.R",
               "modules/overview.R", "modules/preprocessing.R", "modules/descriptive.R",
               "modules/regression.R", "modules/classification.R", "modules/integration.R")) {
  source(path, local = TRUE, encoding = "UTF-8")
}
xiamen <- read_xiamen(path = file.path("..", "data", "processed"))
demo <- read_demo_bundle(file.path("..", "data", "demo"))

ui <- page_navbar(
  title = "共享单车需求分析",
  id = "page",
  selected = "overview",
  fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#f3f6f7", fg = "#172e38", primary = "#087f75"),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "page-layout.css")),
    tags$div(
      class = "container-fluid py-3",
      tags$div(class = "alert alert-warning mb-0", role = "note",
               tags$strong("厦门数据联调"),
               "　概览、预处理、描述统计和回归使用厦门数据。分类与综合页面使用模拟结果。")
    )
  ),
  nav_panel("项目概览", overview_ui("overview"), value = "overview"),
  nav_panel("数据预处理", preprocessing_ui("preprocessing"), value = "preprocessing"),
  nav_panel("描述性统计与可视化", descriptive_ui("descriptive", xiamen$features),
            value = "descriptive"),
  nav_panel("回归建模与预测", regression_ui("regression"), value = "regression"),
  nav_panel("高需求区域识别",
            tags$p(class = "alert alert-warning", "当前分类结果为模拟演示。"),
            classification_ui("classification"), value = "classification"),
  nav_panel("综合分析与实际应用",
            tags$p(class = "alert alert-warning", "当前巡查名单使用两套模拟预测结果。"),
            integration_ui("integration"), value = "integration")
)

server <- function(input, output, session) {
  overview_server("overview", xiamen)
  preprocessing_server("preprocessing", xiamen)
  descriptive_server("descriptive", xiamen)
  regression_server("regression", prepared = xiamen, config = list(
    model_type = "linear",
    features = c("population_density", "bus_count", "road_density"),
    evaluate_test = FALSE
  ))
  classification_server("classification", demo$classification, demo$demand_cutoff,
                        demo$probability_cutoff)
  integration_server("integration", demo$priority)
}

shinyApp(ui, server)
