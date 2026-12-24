integration_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("综合分析与实际应用", class = "h3 mb-3"),
    card(
      card_header("模拟优先巡查名单"),
      p("按预测骑行量与高需求概率的百分位名次等权排序。两类判断有分歧的区域标记为待复核。"),
      textOutput(ns("status")),
      tags$div(class = "table-responsive", tableOutput(ns("priority")))
    )
  )
}

integration_server <- function(id, result) {
  moduleServer(id, function(input, output, session) {
    output$status <- renderText(sprintf("已联接 %d 个区域，其中 %d 个待复核。",
                                        result$join_report$matched_regions,
                                        sum(result$priority$review_required)))
    output$priority <- renderTable({
      rows <- result$priority
      data.frame(
        巡查顺序 = as.character(rows$priority_rank), 区域 = rows$region_id,
        预测出发量 = rows$predicted_ride_count, 高需求概率 = rows$high_demand_prob,
        回归判断 = ifelse(rows$regression_high, "高需求", "普通"),
        分类标签 = ifelse(rows$predicted_label == 1, "高需求", "普通"),
        综合分数 = rows$score,
        复核 = ifelse(rows$review_required, "待复核", "—")
      )
    }, digits = 2)
  })
}
