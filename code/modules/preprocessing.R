preprocessing_ui <- function(id, figures = NULL) {
  ns <- NS(id)
  stage <- function(number, title, detail) {
    div(strong(sprintf("%s  %s", number, title)), p(detail, class = "mb-0"))
  }
  figure <- function(key, title, description) xiamen_figure(figures, key, title, description)
  tagList(
    h1("数据预处理", class = "h3 mb-3"),
    if (!is.null(figures)) tagList(
      p(class = "analysis-intro",
        "将厦门逐笔骑行记录与同期地理资料对齐，整理成每个活跃网格一行的建模数据。"),
      uiOutput(ns("pipeline_overview")),
      card(
        card_header("从原始订单到建模表"),
        div(class = "analysis-stages",
            stage("1", "建立空间网格", "比较约 250、500 与 1,000 米尺度，最终采用约 500 米并分配唯一编号。"),
            stage("2", "汇总出发量", "配对相邻开关锁记录，筛选有效起点和早高峰时段，按起点落格累计出发。"),
            stage("3", "匹配环境特征", "对齐 WorldPop 人口栅格和 OpenStreetMap 历史设施、道路。"),
            stage("4", "联接建模表", "按 region_id 联接骑行量、人口、地图和划分表，交付给两类模型。"))
      ),
      card(
        card_header("人口栅格覆盖与填补"),
        p(class = "analysis-intro",
          "保留已覆盖部分的估计人口。未覆盖面积使用训练集中完整网格的人口密度中位数估计。"),
        tableOutput(ns("population")),
        p(class = "analysis-muted mb-0",
          "原始覆盖不完整与建模表缺失是不同口径；沿海网格还需核对水域与栅格覆盖。")
      )
    ),
    card(card_header("共享空间划分"), tableOutput(ns("split")),
         if (!is.null(figures)) p(class = "analysis-muted mb-0",
           "同一空间块内的网格进入同一集合。训练用于拟合，验证用于选方案，测试用于最终评价。")),
    if (!is.null(figures)) tags$details(
      class = "analysis-more",
      tags$summary("展开网格尺度与人口覆盖图"),
      div(class = "analysis-grid",
          figure("scales", "三种网格尺度对比", "同一笔订单在不同网格尺度下呈现不同程度的聚集和平滑。"),
          figure("coverage", "人口栅格覆盖与水域边界", "覆盖完整的区域与覆盖不足的区域使用不同颜色。"),
          figure("coverage_rides", "按人口覆盖率分组的骑行量", "对比完整覆盖组与不同覆盖程度的网格。"),
          figure("population", "完整覆盖网格的人口与骑行量", "观察人口密度与出发量的关联。"))
    ),
    card(card_header("建模表字段校验与缺失概况"), tableOutput(ns("quality"))),
    card(card_header("标准数据预览（前 8 个网格）"), tableOutput(ns("data")))
  )
}

preprocessing_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    output$pipeline_overview <- renderUI({
      coverage <- req(prepared$report$population_coverage)
      values <- format(c(sum(prepared$data$ride_count), nrow(prepared$data), sum(coverage$incomplete)),
                       big.mark = ",", trim = TRUE)
      labels <- c("有效出发次数", "活跃网格", "人口覆盖不完整的网格")
      div(class = "analysis-metrics", lapply(seq_along(values), function(i) {
        div(strong(values[i]), span(labels[i]))
      }))
    })
    output$population <- renderTable({
      coverage <- req(prepared$report$population_coverage)
      data.frame(
        指标 = c("原人口栅格覆盖完整", "原人口栅格覆盖不完整", "建模表人口密度仍缺失"),
        区域数 = c(sum(!coverage$incomplete), sum(coverage$incomplete),
                 sum(is.na(prepared$data$population_density)))
      )
    }, digits = 0)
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
