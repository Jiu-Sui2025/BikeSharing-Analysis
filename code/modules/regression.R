regression_ui <- function(id) {
  ns <- NS(id)
  tagList(
    h1("回归建模与预测", class = "h3 mb-3"),
    uiOutput(ns("controls")),
    card(
      card_header("区域骑行量预测"),
      textOutput(ns("model_summary")),
      div(class = "prediction-list regression-prediction-list", role = "region",
          `aria-label` = "区域骑行量预测", tabindex = "0",
          tableOutput(ns("predictions")))
    ),
    card(
      card_header("模型评价"),
      tableOutput(ns("metrics"))
    ),
    card(
      card_header("参数解释"),
      tableOutput(ns("interpretation"))
    ),
    card(
      card_header("残差与过度离散诊断"),
      verbatimTextOutput(ns("diagnostics_text")),
      plotOutput(ns("diagnostics_plot"), height = "360px", fill = FALSE)
    )
  )
}

regression_server <- function(id, predictions = NULL, prepared = NULL, config = list()) {
  if (!is.null(predictions) && !is.null(prepared)) {
    stop("predictions 与 prepared 不能同时传入。")
  }
  if (!is.null(prepared) && !exists("train_regression", mode = "function")) {
    stop("请先加载 code/R/regression.R。")
  }
  if (!is.list(config)) stop("config 须为命名列表。")
  if (length(config) &&
      (is.null(names(config)) || anyNA(names(config)) || any(!nzchar(names(config))))) {
    stop("config 须为命名列表。")
  }

  split_labels <- c(train = "训练集", validation = "验证集", test = "测试集")
  metric_labels <- c(MAE = "平均绝对误差", RMSE = "均方根误差")
  model_labels <- c(linear = "多元线性回归 (OLS)", poisson = "泊松回归")
  feature_labels <- c(
    population_density = "人口密度", commercial_poi = "商业 POI",
    residential_poi = "住宅建筑数量", school_poi = "学校数量",
    metro_count = "地铁站数量", bus_count = "公交站数量",
    road_density = "道路密度", fence_count = "电子围栏数量"
  )

  initial_model <- if (is.character(config$model_type) && length(config$model_type) == 1L &&
    config$model_type %in% names(model_labels)) config$model_type else "linear"
  initial_features <- if (is.character(config$features)) {
    intersect(config$features, prepared$features)
  } else if (!is.null(prepared)) {
    prepared$features
  } else {
    character(0)
  }
  initial_evaluate_test <- isTRUE(config$evaluate_test)

  label_features <- function(features) {
    labels <- unname(feature_labels[features])
    labels[is.na(labels)] <- features[is.na(labels)]
    labels
  }

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$controls <- renderUI({
      if (is.null(prepared)) return(NULL)
      choices <- stats::setNames(prepared$features, label_features(prepared$features))
      tagList(
        card(
          card_header("模型设置"),
          p(class = "text-muted",
            "训练集用于拟合，验证集用于比较模型；测试集仅在锁定方案后显式开启评价。"),
          selectInput(
            ns("model_type"), "回归模型",
            choices = stats::setNames(names(model_labels), unname(model_labels)),
            selected = initial_model
          ),
          checkboxGroupInput(
            ns("features"), "解释变量",
            choices = choices, selected = initial_features
          ),
          checkboxInput(
            ns("evaluate_test"),
            "方案锁定后评价测试集（开启后才会生成测试集预测与指标）",
            value = initial_evaluate_test
          ),
          radioButtons(
            ns("display_split"), "预测结果展示集合",
            choices = c("验证集" = "validation", "测试集" = "test"),
            selected = "validation", inline = TRUE
          )
        )
      )
    })

    model_result <- reactive({
      if (is.null(prepared)) return(NULL)
      features <- input$features
      if (is.null(features) || !length(features)) {
        return(list(error = "请至少选择一个解释变量。"))
      }
      model_type <- if (is.null(input$model_type)) initial_model else input$model_type
      evaluate_test <- if (is.null(input$evaluate_test)) {
        initial_evaluate_test
      } else {
        isTRUE(input$evaluate_test)
      }
      tryCatch(
        train_regression(
          prepared,
          list(
            model_type = model_type,
            features = features,
            evaluate_test = evaluate_test
          )
        ),
        error = function(error) list(error = conditionMessage(error))
      )
    })

    current_result <- reactive({
      result <- model_result()
      req(result)
      validate(need(is.null(result$error), result$error))
      result
    })

    output$model_summary <- renderText({
      if (is.null(prepared)) {
        return("当前为预制预测演示；接入 prepared 后可按模型类型和解释变量重新训练。")
      }
      result <- model_result()
      req(result)
      if (!is.null(result$error)) return(result$error)
      info <- result$diagnostics$model_info
      sprintf(
        "%s：训练集 %d 个区域，验证集 %d 个区域；%s。解释变量：%s。",
        info$model_label,
        info$n_train,
        info$n_validation,
        if (isTRUE(info$test_evaluated)) {
          sprintf("已按锁定方案评价测试集 %d 个区域", info$n_test)
        } else {
          sprintf("测试集 %d 个区域尚未评价", info$n_test)
        },
        paste(label_features(info$features), collapse = "、")
      )
    })

    output$predictions <- renderTable({
      if (!is.null(predictions)) {
        return(data.frame(
          区域 = predictions$region_id,
          预测出发量 = predictions$predicted_ride_count
        ))
      }
      result <- current_result()
      display_split <- if (is.null(input$display_split)) "validation" else input$display_split
      rows <- result$predictions[result$predictions$split == display_split, , drop = FALSE]
      validate(need(
        nrow(rows) > 0,
        "当前未评价该集合；如需查看测试集，请先勾选“方案锁定后评价测试集”。"
      ))
      actual <- prepared$data$ride_count[match(rows$region_id, prepared$data$region_id)]
      data.frame(
        区域 = rows$region_id,
        集合 = unname(split_labels[rows$split]),
        实际出发量 = actual,
        预测出发量 = rows$predicted_ride_count,
        残差 = actual - rows$predicted_ride_count
      )
    }, digits = 2)

    output$metrics <- renderTable({
      if (is.null(prepared)) {
        return(data.frame(说明 = "接入正式模型后展示 MAE 与 RMSE。"))
      }
      result <- current_result()
      rows <- result$metrics
      data.frame(
        集合 = unname(split_labels[rows$split]),
        指标 = unname(metric_labels[rows$metric]),
        数值 = rows$value
      )
    }, digits = 3)

    output$interpretation <- renderTable({
      if (is.null(prepared)) {
        return(data.frame(说明 = "接入正式模型后展示系数、显著性与文字解释。"))
      }
      rows <- current_result()$interpretation
      data.frame(
        变量 = rows$term_label,
        项 = rows$term,
        系数 = rows$estimate,
        标准误 = rows$std_error,
        p值 = format.pval(rows$p_value, digits = 3, eps = 0.001),
        解释 = rows$interpretation,
        check.names = FALSE
      )
    }, digits = 4)

    output$diagnostics_text <- renderText({
      if (is.null(prepared)) {
        return("接入正式模型后展示残差、负预测值处理和泊松过度离散诊断。")
      }
      result <- current_result()
      diagnostics <- result$diagnostics
      lines <- c(
        sprintf("模型公式：%s", diagnostics$model_info$formula),
        sprintf(
          "训练集中位数填补单元格：训练集 %d、验证集 %d、测试集 %d。",
          sum(diagnostics$imputation$imputed_train),
          sum(diagnostics$imputation$imputed_validation),
          sum(diagnostics$imputation$imputed_test)
        )
      )
      residual_summary <- diagnostics$residual_summary
      lines <- c(lines, vapply(seq_len(nrow(residual_summary)), function(i) {
        row <- residual_summary[i, , drop = FALSE]
        sprintf(
          "%s残差：均值 %.2f，标准差 %.2f，最大绝对残差 %.2f。",
          unname(split_labels[row$split]),
          row$mean_residual,
          if (is.na(row$sd_residual)) 0 else row$sd_residual,
          row$max_abs_residual
        )
      }, character(1)))
      negative_count <- sum(diagnostics$negative_predictions$negative_count)
      if (diagnostics$model_info$model_type == "linear") {
        lines <- c(lines, sprintf(
          "负预测值处理：按 0 截断 %d 个区域；预测表与 MAE/RMSE 均使用截断后的值。",
          negative_count
        ))
      } else {
        dispersion <- diagnostics$dispersion
        lines <- c(lines, sprintf(
          "泊松过度离散诊断：Pearson χ² = %.2f，df = %d，离散度 = %.3f，p %s；%s。",
          dispersion$pearson_chisq,
          dispersion$df_residual,
          dispersion$dispersion,
          if (dispersion$p_value < 0.001) "< 0.001" else sprintf("= %.3f", dispersion$p_value),
          if (isTRUE(dispersion$overdispersed)) {
            "存在过度离散，常规标准误偏小"
          } else {
            "未发现显著过度离散"
          }
        ))
      }
      paste(c(lines, diagnostics$notes), collapse = "\n")
    })

    output$diagnostics_plot <- renderPlot({
      if (is.null(prepared)) {
        plot.new()
        text(0.5, 0.5, "接入正式模型后显示残差与 Q-Q 图", cex = 1.1)
        return(invisible(NULL))
      }
      result <- current_result()
      display_split <- if (is.null(input$display_split)) "validation" else input$display_split
      rows <- result$diagnostics$residuals[
        result$diagnostics$residuals$split == display_split, , drop = FALSE
      ]
      old_par <- graphics::par(no.readonly = TRUE)
      on.exit(graphics::par(old_par), add = TRUE)
      if (!nrow(rows)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, "该集合尚未评价，暂无残差图", cex = 1.1)
        return(invisible(NULL))
      }
      family <- if (.Platform$OS.type == "windows") "Microsoft YaHei" else "sans"
      graphics::par(mfrow = c(1, 2), mar = c(4.2, 4.2, 2.4, 1), family = family)
      graphics::plot(
        rows$predicted_ride_count, rows$residual,
        pch = 19, col = grDevices::adjustcolor("#087f75", alpha.f = 0.7),
        xlab = "预测出发量", ylab = "残差（实际 - 预测）",
        main = sprintf("%s残差图", unname(split_labels[display_split]))
      )
      graphics::abline(h = 0, lty = 2, col = "#b03a2e")
      stats::qqnorm(
        rows$residual, pch = 19,
        col = grDevices::adjustcolor("#087f75", alpha.f = 0.7),
        main = "残差 Q-Q 图", xlab = "理论分位数", ylab = "样本分位数"
      )
      stats::qqline(rows$residual, col = "#b03a2e", lwd = 1.5)
    }, height = 360, execOnResize = TRUE)
  })
}
