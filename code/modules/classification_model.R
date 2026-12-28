# 模型页使用统一的 prepared。预制预测的旧入口仍在 modules/classification.R。
classification_model_ui <- function(id) {
  ns <- NS(id)
  div(
    class = "classification-model",
    tags$head(tags$link(rel = "stylesheet", href = "classification.css")),
    div(class = "row align-items-end g-3 mb-3",
        div(class = "col-lg-7",
            h1("高需求区域识别", class = "h3 mb-2"),
            uiOutput(ns("context"))),
        div(class = "col-5 col-lg-2",
            selectInput(ns("split"), "查看数据", c("验证集" = "validation", "训练集" = "train"),
                        selectize = FALSE, width = "100%")),
        div(class = "col-7 col-lg-3",
            selectInput(ns("rule"), "概率阈值", c("验证集自动选择" = "auto", "固定 0.5" = "baseline"),
                        selectize = FALSE, width = "100%"))),
    card(class = "mb-3", uiOutput(ns("metrics"), `aria-live` = "polite")),
    div(class = "row g-3 mb-3",
        div(class = "col-lg-6",
            card(class = "h-100 mb-0", card_header(textOutput(ns("matrix_title"))),
                 card_body(gap = "0", uiOutput(ns("matrix"))))),
        div(class = "col-lg-6",
            card(class = "h-100 mb-0", card_header("验证集阈值对比"),
                 card_body(gap = "0", uiOutput(ns("comparison")))))),
    navset_card_underline(
      id = ns("details"),
      nav_panel("区域明细", value = "regions",
                div(class = "d-flex flex-wrap align-items-center justify-content-between",
                    textOutput(ns("row_summary")),
                    checkboxInput(ns("errors_only"), "只看误报和漏报", FALSE, width = "auto")),
                div(class = "table-responsive prediction-list", role = "region", `aria-label` = "区域明细",
                    tabindex = "0",
                    uiOutput(ns("predictions")))),
      nav_panel("参数解释", value = "effects",
                p("其他特征相同时，几率比描述该特征增加一个单位时高需求几率的相对变化。",
                  "几率等于高需求概率除以普通区域概率。区间包含 1 时，关联方向尚不明确。"),
                div(class = "table-responsive coefficient-list", uiOutput(ns("coefficients"))),
                textOutput(ns("intercept"))),
      nav_panel("拟合诊断", value = "diagnostics", uiOutput(ns("diagnostics")))
    )
  )
}

classification_model_server <- function(id, prepared) {
  moduleServer(id, function(input, output, session) {
    xiamen <- identical(prepared$metadata$source, "Xiamen v1")
    # 没有输入控件依赖，拟合结果在当前会话内复用。
    result <- reactive(tryCatch(
      train_classification(prepared, list(evaluate_test = FALSE)), error = identity
    ))
    fit <- reactive({
      req(!inherits(result(), "error"))
      result()
    })
    view <- reactive({
      req(input$split %in% c("train", "validation"), input$rule %in% c("auto", "baseline"))
      classification_view(prepared, fit(), input$split, baseline = input$rule == "baseline")
    })
    split_label <- reactive(if (identical(input$split, "train")) "训练集" else "验证集")

    output$context <- renderUI({
      if (inherits(result(), "error")) {
        return(div(class = "alert alert-danger", role = "alert", conditionMessage(result())))
      }
      info <- fit()$diagnostics$fit_summary
      if (xiamen) {
        return(tagList(
          div(strong("厦门 v1"), " · 2020 年 12 月 21 日至 25 日，每天 06:00–10:00 · 约 500 米网格"),
          div(class = "text-body-secondary",
              sprintf("逻辑回归使用 %d 个训练网格、%d 个特征。五天累计出发至少 %d 次为高需求。",
                      info$n_train, nrow(fit()$diagnostics$coefficient_stats), ceiling(fit()$demand_cutoff)))
        ))
      }
      tagList(
        div(sprintf("逻辑回归 · %d 个训练区域，骑行量达到 %s 次即为高需求。",
                    info$n_train, format(fit()$demand_cutoff, trim = TRUE))),
        if (identical(prepared$metadata$source, "demo"))
          div(class = "small text-body-secondary", "本页用模拟数据拟合。综合巡查页另用预制预测。")
      )
    })

    output$metrics <- renderUI({
      evaluation <- view()$evaluation
      labels <- c(f1 = "F1", recall = "召回率", precision = "精确率", accuracy = "准确率", auc = "AUC")
      items <- lapply(names(labels), function(key) {
        value <- evaluation$metrics[[key]]
        percent <- key %in% c("recall", "precision", "accuracy")
        number <- if (percent) sprintf("%.1f%%", value * 100) else sprintf("%.3f", value)
        div(class = "col",
            tags$dt(class = "fw-normal text-body-secondary", labels[[key]]),
            tags$dd(class = if (key == "f1") "h3 text-primary mb-0" else "h3 mb-0",
                    if (is.na(value)) "—" else number))
      })
      tagList(
        tags$dl(class = "row row-cols-3 row-cols-md-5 justify-content-center g-3 text-center mb-0", items),
        if (length(evaluation$issues))
          div(class = "small mt-2", paste(labels[names(evaluation$issues)], "无法计算。",
                                         evaluation$issues, collapse = " "))
      )
    })

    output$matrix_title <- renderText(sprintf("%s混淆矩阵 · %d 个区域", split_label(), nrow(view()$rows)))
    output$matrix <- renderUI({
      counts <- view()$evaluation$confusion_matrix
      cell <- function(actual, predicted, label) {
        shade <- if (actual == predicted) "bg-success-subtle" else "bg-warning-subtle"
        tags$td(div(class = paste("rounded py-2", shade),
                    div(class = "h4 mb-0", counts[actual, predicted]), tags$small(label)))
      }
      tags$table(
        class = "table table-borderless text-center align-middle mb-0", style = "table-layout: fixed;",
        tags$thead(tags$tr(tags$th(class = "text-nowrap px-0 small", "实际 / 预测"), tags$th(scope = "col", "普通"),
                           tags$th(scope = "col", "高需求"))),
        tags$tbody(
          tags$tr(tags$th(scope = "row", "普通"), cell("0", "0", "正确排除"), cell("0", "1", "误报")),
          tags$tr(tags$th(scope = "row", "高需求"), cell("1", "0", "漏报"), cell("1", "1", "命中"))
        )
      )
    })

    output$comparison <- renderUI({
      selection <- fit()$diagnostics$threshold_selection
      candidates <- selection$candidates
      bar <- function(row, rule, label) {
        current <- identical(input$rule, rule)
        score <- if (is.na(row$f1)) "—" else sprintf("%.3f", row$f1)
        div(class = "mb-3",
            div(class = "d-flex flex-wrap gap-1 align-items-center mb-1",
                strong(label), if (current) span(class = "badge text-bg-primary", "当前"),
                span(class = "ms-auto", paste("F1", score))),
            div(class = "progress", style = "height: .55rem;", `aria-hidden` = "true",
                div(class = if (current) "progress-bar" else "progress-bar bg-secondary",
                    style = sprintf("width: %.3f%%", if (is.na(row$f1)) 0 else row$f1 * 100))),
            div(class = "small mt-1", sprintf("命中 %d　误报 %d　漏报 %d", row$tp, row$fp, row$fn)))
      }
      best <- candidates[candidates$selected, ]
      if (selection$probability_cutoff == 0.5) {
        return(tagList(bar(best, input$rule, "自动与固定阈值相同 · 0.5"), p(selection$reason)))
      }
      div(
        bar(best, "auto", sprintf("自动 ≈ %.7g", selection$probability_cutoff)),
        bar(candidates[candidates$probability_cutoff == 0.5, ], "baseline", "固定 · 0.5"),
        div(class = "small text-body-secondary", sprintf("共比较 %d 个阈值。%s", nrow(candidates), selection$reason))
      )
    })

    # 保留列名，窄屏时可在每个值旁显示对应标签。
    report_table <- function(rows) {
      header <- lapply(names(rows), function(key) tags$th(scope = "col", key))
      body <- lapply(seq_len(nrow(rows)), function(i) {
        tags$tr(lapply(names(rows), function(key) {
          value <- rows[[key]][i]
          if (key == "判断" && value != "正确") {
            value <- span(class = "badge text-bg-warning", value)
          }
          tags$td(`data-label` = key, value)
        }))
      })
      tags$table(class = "table table-hover align-middle mb-0", tags$thead(tags$tr(header)), tags$tbody(body))
    }

    visible_rows <- reactive({
      rows <- view()$rows
      if (isTRUE(input$errors_only)) rows <- rows[rows$actual != rows$predicted_label, , drop = FALSE]
      rows
    })
    output$row_summary <- renderText({
      cutoff <- view()$probability_cutoff
      threshold <- if (cutoff == 0.5) "阈值 0.5" else sprintf("阈值 ≈ %.7g", cutoff)
      sprintf("%s · 显示 %d / %d 个区域 · %s", split_label(), nrow(visible_rows()),
              nrow(view()$rows), threshold)
    })
    output$predictions <- renderUI({
      rows <- visible_rows()
      if (!nrow(rows)) return(p("当前集合没有误报或漏报。"))
      label <- function(x) ifelse(x == 1, "高需求", "普通")
      report_table(data.frame(
        区域 = rows$region_id, 骑行量 = as.character(rows$ride_count),
        高需求概率 = sprintf("%.7g", rows$high_demand_prob),
        实际 = label(rows$actual), 预测 = label(rows$predicted_label),
        判断 = ifelse(rows$actual == rows$predicted_label, "正确",
                      ifelse(rows$actual == 1, "漏报", "误报"))
      ))
    })

    output$coefficients <- renderUI({
      detail <- fit()$diagnostics$coefficient_stats
      explanation <- fit()$interpretation
      labels <- c(population_density = "人口密度", commercial_poi = "商业 POI",
                  residential_poi = "居住类 POI", school_poi = "学校数量",
                  metro_count = "地铁站数量", bus_count = "公交站数量", road_density = "道路密度")
      if (xiamen) labels["residential_poi"] <- "居住类 POI（住宅建筑）"
      report_table(data.frame(
        特征 = labels[detail$term], 系数 = sprintf("%.5g", detail$estimate),
        几率比 = ifelse(is.na(detail$odds_ratio), "—", sprintf("%.6g", detail$odds_ratio)),
        `近似 95% 区间` = ifelse(is.na(detail$ci_low), "—",
                              sprintf("%.6g ～ %.6g", detail$ci_low, detail$ci_high)),
        解释 = explanation$interpretation[match(detail$term, explanation$term)], check.names = FALSE
      ))
    })
    output$intercept <- renderText({
      values <- fit()$interpretation
      sprintf("截距估计值为 %.5g。%s", values$estimate[1], values$interpretation[1])
    })
    output$diagnostics <- renderUI({
      info <- fit()$diagnostics$fit_summary
      tagList(
        if (xiamen)
          p(sprintf("训练集出发量的第 75 百分位为 %s 次，按整数计数，至少 %d 次记为高需求。",
                    format(fit()$demand_cutoff, trim = TRUE), ceiling(fit()$demand_cutoff))),
        p("当前判断使用的完整概率阈值为 ", tags$code(sprintf("%.17g", view()$probability_cutoff)),
          "。预测概率达到该值时，判为高需求。"),
        p(sprintf("训练集共 %d 个区域，其中 %d 个为高需求。模型包含 %d 个参数（含截距），残差自由度为 %d。",
                  info$n_train, info$n_positive, info$n_parameters, info$residual_df)),
        p(sprintf("迭代 %d 次后收敛。仅含截距时的偏差为 %.3f，加入特征后为 %.3f，AIC 为 %.3f。",
                  info$iterations, info$null_deviance, info$residual_deviance, info$aic)),
        if (length(info$issues)) div(class = "alert alert-warning", role = "alert", info$issues),
        p(class = "text-body-secondary mb-0", "验证集已用于选择阈值，最终评价需在方案锁定后使用独立测试集。")
      )
    })
  })
}
