preprocessing_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("数据预处理", class = "h3 mb-3"),
    card(card_header("字段校验与缺失概况"), tableOutput(ns("quality"))),
    card(card_header("共享数据划分"), tableOutput(ns("split"))),
    card(card_header("标准数据预览"), tags$div(class = "table-responsive", tableOutput(ns("data"))))
  )
}

preprocessing_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    output$quality <- renderTable({
      data.frame(字段 = names(prepared$report$missing),
                 缺失数 = unname(prepared$report$missing))
    }, digits = 0)
    output$split <- renderTable({
      subsets <- c("train", "validation", "test")
      data.frame(集合 = c("训练集", "验证集", "测试集"),
                 区域数 = vapply(subsets, function(x) sum(prepared$split$split == x), integer(1)))
    }, digits = 0)
    output$data <- renderTable(head(prepared$data, 8))
  })
}
