overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("城市共享单车需求预测与高需求区域识别", class = "h3 mb-3"),
    card(
      card_header("研究目标"),
      p("研究人口、商业与居住设施、公共交通和道路等区域特征与骑行出发量的统计关系。"),
      p("回归预测区域骑行量，分类识别高需求区域。综合页面展示如何用两类结果安排巡查和复核。"),
      p(class = "mb-0", "骑行出发量记录已发生的骑行活动，无法直接估计缺车数量或未满足需求。")
    ),
    card(card_header("当前数据"), textOutput(ns("status")))
  )
}

overview_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    output$status <- renderText(sprintf("%d 个%s区域 · %s",
                                        nrow(prepared$data),
                                        if (identical(prepared$metadata$source, "demo")) "模拟" else "厦门活跃",
                                        prepared$metadata$observation_window))
  })
}
