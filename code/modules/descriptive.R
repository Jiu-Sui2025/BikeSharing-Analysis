descriptive_ui <- function(id, features, figures = NULL) {
  ns <- NS(id)
  labels <- c(ride_count = "骑行出发量", population_density = "人口密度",
              commercial_poi = "商业 POI", residential_poi = "住宅建筑数量",
              school_poi = "学校数量", metro_count = "地铁站数量",
              bus_count = "公交站数量", road_density = "道路密度")
  fields <- c("ride_count", features)
  figure <- function(key, title, description) xiamen_figure(figures, key, title, description)
  tagList(
    h1("描述性统计与可视化", class = "h3 mb-3"),
    if (!is.null(figures)) tagList(
      p(class = "analysis-intro", "厦门 2020 年 12 月 21–25 日，每天 06:00–10:00（北京时间），约 500 米活跃网格。"),
      uiOutput(ns("ride_overview")),
      card(
        card_header("早高峰时段与空间热点"),
        div(class = "analysis-grid analysis-grid-time",
            figure("peak", "五个工作日的半小时出发量",
                   "五日平均曲线在 08:00 开始的半小时达到高点。12 月 23 日整体出发量低于其余观察日。"),
            figure("heat", "约 500 米网格的出发密度",
                   "高值网格呈局部集聚。空白表示图中未记录出发或在研究范围外。"))
      )
    ),
    card(
      card_header("网格分布与字段探索"),
      div(class = "analysis-controls",
          selectInput(ns("field"), "选择字段", choices = stats::setNames(fields, labels[fields])),
          if (!is.null(figures)) {
            radioButtons(ns("scale"), "横轴刻度", c("原始数值" = "raw", "log(1 + 数值)" = "log"),
                         selected = "raw", inline = TRUE)
          }),
      plotOutput(ns("distribution"), height = "320px", fill = FALSE),
      if (!is.null(figures)) {
        p(class = "analysis-muted", "对数坐标压缩右尾，便于观察低值区域。下方统计量保持原单位。")
      },
      h2("所选字段汇总", class = "h6 mb-2"),
      tableOutput(ns("summary"))
    ),
    if (!is.null(figures)) tagList(
      card(
        card_header("环境特征与骑行量"),
        p(class = "analysis-intro",
          "相关分析使用人口覆盖完整的网格。Spearman 秩相关衡量两个变量的排序关系，不能据此判断因果。"),
        div(class = "analysis-grid analysis-grid-association",
            figure("correlations", "环境特征 Spearman 相关矩阵",
                   "完整覆盖样本中，人口密度与出发量的秩相关约为 0.68。围栏数量参与探索，默认不纳入预测模型。"),
            div(class = "analysis-scatter",
                selectInput(ns("association_field"), "与骑行出发量比较的特征",
                            choices = stats::setNames(features, labels[features])),
                textOutput(ns("association_summary")),
                plotOutput(ns("association_plot"), height = "350px", fill = FALSE)))
      ),
      tags$details(
        class = "analysis-more",
        tags$summary("展开更多探索图表"),
        div(class = "analysis-grid",
            figure("starts", "骑行起点分布", "从原始起点观察记录覆盖位置。"),
            figure("distribution", "出发量直方图与长尾", "高值拉高了均值。69 个活跃网格的五日累计出发量超过 1,000 次。"),
            figure("transform", "原尺度与对数尺度对比", "对数变换用于压缩探索图中的长尾，正式回归目标仍以出发次数计。"),
            figure("boxplots", "字段箱线图与高值复核", "标出箱线图规则识别的异常值，用于复查和理解数据分布。"),
            figure("environment", "人口与设施的空间分布", "用同一网格比较各种环境特征的覆盖和分布。"),
            figure("pairs", "代表性特征散点矩阵", "用散点形态和秩相关一起检查关联。"),
            figure("sparse", "设施记录的稀疏程度", "零值表示地图中没有匹配记录，可能受地图漏标影响。"),
            figure("weather", "五日出发量与天气条件", "仅为五个观察日的对照，无法分离天气和其他同时变化因素的影响。"))
      ),
      p(class = "analysis-muted mt-3",
        "图表由本组基于厦门共享单车订单、WorldPop 和 OpenStreetMap 历史地图绘制。点击图表可查看原图。")
    )
  )
}

descriptive_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    labels <- c(ride_count = "骑行出发量（次）", population_density = "人口密度（人/km²）",
                commercial_poi = "商业 POI 数量", residential_poi = "住宅建筑数量",
                school_poi = "学校数量", metro_count = "地铁站数量",
                bus_count = "公交站数量", road_density = "道路密度（km/km²）")
    plot_theme <- ggplot2::theme(
      text = ggplot2::element_text(family = if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans")
    )
    region_rides <- summarize_data(prepared$data, "ride_count")
    output$ride_overview <- renderUI({
      values <- c(format(region_rides$median, big.mark = ",", trim = TRUE),
                  format(round(region_rides$mean, 1), big.mark = ",", trim = TRUE),
                  format(region_rides$max, big.mark = ",", trim = TRUE))
      headings <- c("中位数", "平均值", "最高值")
      div(class = "analysis-metrics", lapply(seq_along(values), function(i) {
        div(strong(paste(values[i], "次")), span(headings[i]))
      }))
    })

    selection <- reactive(summarize_data(prepared$data, req(input$field)))
    output$distribution <- renderPlot({
      field <- req(input$field)
      validate(need(any(is.finite(prepared$data[[field]])), "该字段没有可绘制的数值。"))
      label <- labels[[field]]
      plot <- plot_distribution(prepared$data, field) + ggplot2::labs(x = label) + plot_theme
      if (identical(input$scale, "log")) {
        plot <- plot + ggplot2::scale_x_continuous(transform = "log1p")
      }
      plot + ggplot2::geom_vline(xintercept = selection()$median, color = "#945120",
                                linetype = "dashed", linewidth = 0.7, na.rm = TRUE) +
        ggplot2::labs(caption = "虚线为中位数")
    }, height = 320, execOnResize = TRUE)
    output$summary <- renderTable({
      row <- selection()
      names(row) <- c("字段", "区域数", "缺失数", "均值", "中位数", "最小值", "最大值")
      row
    })

    paired <- reactive({
      field <- req(input$association_field)
      coverage <- req(prepared$report$population_coverage)
      keep <- prepared$data$region_id %in% coverage$region_id[!coverage$incomplete]
      rows <- prepared$data[keep, c(field, "ride_count"), drop = FALSE]
      names(rows) <- c("feature", "ride_count")
      rows[stats::complete.cases(rows), , drop = FALSE]
    })
    output$association_summary <- renderText({
      rows <- paired()
      if (nrow(rows) < 2L || length(unique(rows$feature)) < 2L ||
          length(unique(rows$ride_count)) < 2L) {
        return(sprintf("%d 个有效网格。样本过少或字段无变化，无法计算秩相关。", nrow(rows)))
      }
      sprintf("%d 个有效网格，Spearman ρ = %.2f。",
              nrow(rows), stats::cor(rows$feature, rows$ride_count, method = "spearman"))
    })
    output$association_plot <- renderPlot({
      rows <- paired()
      validate(need(nrow(rows) > 0L, "当前特征没有可绘制的网格。"))
      ggplot2::ggplot(rows, ggplot2::aes(x = feature, y = ride_count)) +
        ggplot2::geom_point(color = "#087f75", alpha = 0.5, size = 1.7) +
        ggplot2::labs(x = labels[[input$association_field]], y = "五日早高峰出发量（次）") +
        ggplot2::theme_minimal(base_size = 13) + plot_theme
    }, height = 350, execOnResize = TRUE)
  })
}
