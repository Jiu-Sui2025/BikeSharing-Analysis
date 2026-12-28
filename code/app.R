library(shiny)
library(bslib)

for (path in c("R/data.R", "R/priority.R", "R/demo.R", "R/regression.R",
               "R/classification.R", "preprocessing/read_xiamen.R",
               "modules/overview.R", "modules/preprocessing.R", "modules/descriptive.R",
               "modules/regression.R", "modules/classification_model.R", "modules/integration.R")) {
  source(path, local = TRUE, encoding = "UTF-8")
}

# 前五页共用同一份厦门数据和空间划分。综合巡查仍使用成对的模拟预测。
xiamen <- tryCatch(
  read_xiamen(path = file.path("..", "data", "processed")),
  error = function(e) {
    message("厦门 v1 数据读取失败。", conditionMessage(e))
    NULL
  }
)
demo <- read_demo_bundle(file.path("..", "data", "demo"))

xiamen_panel <- function(title, content, value) {
  if (is.null(xiamen)) {
    content <- div(class = "alert alert-danger", role = "alert",
                   strong(paste0(title, "暂时不可用。")),
                   "请检查 data/processed 下的 rides.csv、population_support.csv、osm_features.csv ",
                   "和 splits.csv 及其区域编号，修复后重新启动应用。")
  }
  nav_panel(title, content, value = value)
}

ui <- page_navbar(
  title = "共享单车需求分析",
  id = "page",
  selected = "overview",
  fillable = FALSE,
  theme = bs_theme(version = 5, bg = "#f3f6f7", fg = "#172e38", primary = "#087f75"),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "page-layout.css")),
    if (!is.null(xiamen)) tags$div(
      class = "container-fluid py-3",
      tags$div(class = "alert alert-info mb-0", role = "note",
               tags$strong("厦门 v1"),
               "　概览、预处理、描述统计、回归和分类共用厦门网格数据。综合巡查使用模拟预测。")
    )
  ),
  xiamen_panel("项目概览", overview_ui("overview"), value = "overview"),
  xiamen_panel("数据预处理", preprocessing_ui("preprocessing"), value = "preprocessing"),
  xiamen_panel("描述性统计与可视化", descriptive_ui("descriptive", xiamen$features),
               value = "descriptive"),
  xiamen_panel("回归建模与预测", regression_ui("regression"), value = "regression"),
  xiamen_panel("高需求区域识别", classification_model_ui("classification"), value = "classification"),
  nav_panel("综合分析与实际应用",
            tags$p(class = "alert alert-warning", "当前巡查名单使用两套模拟预测结果。"),
            integration_ui("integration"), value = "integration")
)

server <- function(input, output, session) {
  if (!is.null(xiamen)) {
    overview_server("overview", xiamen)
    preprocessing_server("preprocessing", xiamen)
    descriptive_server("descriptive", xiamen)
    regression_server("regression", prepared = xiamen, config = list(
      model_type = "linear",
      features = c("population_density", "bus_count", "road_density"),
      evaluate_test = FALSE
    ))
    classification_model_server("classification", xiamen)
  }
  integration_server("integration", demo$priority)
}

shinyApp(ui, server)
