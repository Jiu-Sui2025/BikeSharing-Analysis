regression_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("回归建模与预测", class = "h3 mb-3"),
    card(
      card_header("模拟骑行量预测"),
      p("下表为预制预测值，用于检查结果表和综合页面的接口。"),
      tableOutput(ns("predictions"))
    ),
    card(card_header("模型评价与参数解释"),
         p(class = "mb-0", "待接入正式模型的 MAE、RMSE、系数解释与诊断结果。"))
  )
}

regression_server <- function(id, predictions) {
  moduleServer(id, function(input, output, session) {
    output$predictions <- renderTable({
      data.frame(区域 = predictions$region_id, 预测出发量 = predictions$predicted_ride_count)
    }, digits = 0)
  })
}
