classification_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("高需求区域识别", class = "h3 mb-3"),
    card(
      card_header("模拟分类结果"),
      textOutput(ns("cutoffs")),
      tableOutput(ns("predictions"))
    ),
    card(card_header("模型评价与参数解释"),
         p(class = "mb-0", "待接入正式模型的混淆矩阵、分类指标、阈值选择与参数解释。"))
  )
}

classification_server <- function(id, predictions, demand_cutoff, probability_cutoff) {
  moduleServer(id, function(input, output, session) {
    output$cutoffs <- renderText(
      sprintf("训练集模拟需求界值 %s 次。演示概率阈值 %.2f。下表使用预制概率。",
              format(demand_cutoff), probability_cutoff)
    )
    output$predictions <- renderTable({
      data.frame(区域 = predictions$region_id, 高需求概率 = predictions$high_demand_prob,
                 预测标签 = ifelse(predictions$predicted_label == 1, "高需求", "普通"))
    }, digits = 2)
  })
}
