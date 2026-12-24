descriptive_ui <- function(id, features) {
  ns <- NS(id)
  labels <- c(ride_count = "骑行出发量", population_density = "人口密度",
              commercial_poi = "商业 POI", residential_poi = "居住类 POI",
              school_poi = "学校数量", metro_count = "地铁站数量",
              bus_count = "公交站数量", road_density = "道路密度")
  fields <- c("ride_count", features)
  tagList(
    h1("描述性统计与可视化", class = "h3 mb-3"),
    card(
      card_header("模拟字段分布"),
      selectInput(ns("field"), "选择字段", choices = stats::setNames(fields, labels[fields])),
      plotOutput(ns("distribution"), height = "320px", fill = FALSE)
    ),
    card(card_header("所选字段汇总"), tableOutput(ns("summary")))
  )
}

descriptive_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    output$distribution <- renderPlot({
      field <- req(input$field)
      plot_distribution(prepared$data, field) +
        ggplot2::theme(text = ggplot2::element_text(family = if (.Platform$OS.type == "windows")
          "Microsoft YaHei" else "sans"))
    }, height = 320, execOnResize = TRUE)
    output$summary <- renderTable({
      row <- summarize_data(prepared$data, req(input$field))
      names(row) <- c("字段", "区域数", "缺失数", "均值", "中位数", "最小值", "最大值")
      row
    })
  })
}
