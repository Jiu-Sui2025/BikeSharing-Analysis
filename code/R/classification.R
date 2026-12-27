# 从 prepare_data() 的结果构造真实标签，保留原表的区域顺序和特征列。
build_demand_labels <- function(prepared) {
  if (!is.list(prepared) || !all(c("data", "split") %in% names(prepared))) {
    stop("prepared 必须包含 data 和 split 两张表。")
  }
  data <- prepared$data
  assignments <- prepared$split
  if (!is.data.frame(data) || !all(c("region_id", "ride_count") %in% names(data)) ||
      !is.data.frame(assignments) || !all(c("region_id", "split") %in% names(assignments))) {
    stop("data 需要 region_id 和 ride_count，划分表需要 region_id 和 split。")
  }

  ids <- data$region_id
  if (!is.character(ids) || anyNA(ids) || any(!nzchar(trimws(ids))) ||
      anyDuplicated(ids) || !identical(ids, assignments$region_id)) {
    stop("两张表的 region_id 必须非空、唯一且逐行一致。")
  }
  subsets <- c("train", "validation", "test")
  if (!setequal(assignments$split, subsets)) {
    stop("split 只能包含 train、validation 和 test，且每个集合都须有样本。")
  }
  counts <- data$ride_count
  if (!is.numeric(counts) || any(!is.finite(counts) | counts < 0 | counts != floor(counts))) {
    stop("ride_count 必须是无缺失的非负整数。")
  }

  # 只用训练集确定界值，再将同一个界值应用到全部区域。
  train <- assignments$split == "train"
  demand_cutoff <- stats::quantile(counts[train], probs = 0.75, type = 7, names = FALSE)
  data$high_demand <- as.integer(counts >= demand_cutoff)

  # 即使某一类没有样本，也保留对应的零计数，方便核查划分。
  class_counts <- table(
    split = factor(assignments$split, levels = subsets),
    high_demand = factor(data$high_demand, levels = 0:1)
  )
  list(data = data, demand_cutoff = demand_cutoff, class_counts = class_counts)
}

# 每列用训练集的中位数填补，验证集和测试集沿用同一个值。
impute_classification_features <- function(data, train) {
  medians <- stats::setNames(numeric(ncol(data)), names(data))
  for (field in names(data)) {
    values <- data[[field]]
    if (!is.numeric(values) || any(is.infinite(values)) || any(is.nan(values))) {
      stop(sprintf("%s 必须是有限数值或 NA。", field))
    }
    medians[field] <- stats::median(values[train], na.rm = TRUE)
    if (is.na(medians[field])) stop(sprintf("训练集的 %s 全部缺失，无法填补。", field))
    values[is.na(values)] <- medians[field]
    data[[field]] <- values
  }
  list(data = data, medians = medians)
}

# 评价同一批区域。高需求为正类（1），矩阵的行是真实标签，列是预测标签。
evaluate_classification <- function(actual, probability, predicted_label) {
  n <- length(actual)
  if (n == 0L || length(probability) != n || length(predicted_label) != n) {
    stop("真实标签、预测概率和预测标签必须非空且长度一致。")
  }
  if (!is.numeric(probability) || any(!is.finite(probability) | probability < 0 | probability > 1)) {
    stop("高需求概率必须是 0 到 1 之间的有限数值。")
  }
  if (!is.numeric(actual) || !is.numeric(predicted_label) ||
      !all(actual %in% 0:1) || !all(predicted_label %in% 0:1)) {
    stop("真实标签和预测标签只能是 0 或 1。")
  }

  confusion <- table(
    actual = factor(actual, levels = 0:1),
    predicted = factor(predicted_label, levels = 0:1)
  )
  tn <- confusion["0", "0"]  # 普通区域，判断正确
  fp <- confusion["0", "1"]  # 误报
  fn <- confusion["1", "0"]  # 漏报
  tp <- confusion["1", "1"]  # 高需求区域，判断正确

  # 正类的名次之和减去正类内部的名次之和，即排对的正负样本对数。并列计半分。
  positives <- as.numeric(tp + fn)
  negatives <- tn + fp
  auc <- NA_real_
  if (positives > 0 && negatives > 0) {
    ranks <- rank(probability, ties.method = "average")
    wins <- sum(ranks[actual == 1]) - positives * (positives + 1) / 2
    auc <- wins / (positives * negatives)
  }

  # 直接用计数计算 F1，能区分“全部漏报”和“实际与预测均无正类”。
  ratio <- function(numerator, denominator) {
    if (denominator == 0) NA_real_ else numerator / denominator
  }
  scores <- c(
    accuracy = (tp + tn) / n,
    precision = ratio(tp, tp + fp),
    recall = ratio(tp, tp + fn),
    f1 = ratio(2 * tp, 2 * tp + fp + fn),
    auc = auc
  )
  reasons <- c(
    precision = "没有预测为高需求的区域。",
    recall = "没有实际高需求区域。",
    f1 = "实际和预测均无高需求区域。",
    auc = "实际标签只有一类，无法比较正负样本。"
  )
  missing <- names(scores)[is.na(scores)]
  list(metrics = scores, confusion_matrix = confusion, issues = reasons[missing])
}

train_classification <- function(prepared, config = list()) {
  if (!is.list(config)) stop("config 应为列表。")
  model_type <- config[["model_type"]]
  if (!is.null(model_type) && !identical(model_type, "logistic")) {
    stop("model_type 目前只支持 logistic。")
  }
  evaluate_test <- config[["evaluate_test"]]
  if (is.null(evaluate_test)) evaluate_test <- FALSE
  if (!isTRUE(evaluate_test) && !isFALSE(evaluate_test)) stop("evaluate_test 必须是 TRUE 或 FALSE。")

  labels <- build_demand_labels(prepared)
  if (any(labels$class_counts["train", ] == 0L)) {
    stop("训练集必须同时包含普通区域和高需求区域。")
  }

  # bike_features 来自 data.R。只允许使用已映射到数据表的区域特征。
  features <- config[["features"]]
  if (is.null(features)) features <- prepared$features
  allowed <- intersect(bike_features, prepared$features)
  if (!is.character(features) || !length(features) || anyDuplicated(features) ||
      !all(features %in% allowed) || !all(features %in% names(labels$data))) {
    stop("features 必须是非空、不重复的已映射区域特征。")
  }

  # 默认只返回训练集和验证集的预测，显式开启后才加入测试集。
  include <- prepared$split$split != "test" | evaluate_test
  split <- as.character(prepared$split$split[include])
  train <- split == "train"
  data <- labels$data[include, , drop = FALSE]
  inputs <- impute_classification_features(data[features], train)

  # 训练表只含选中的特征和 0/1 答案，公式中的点号代表其余特征列。
  train_data <- inputs$data[train, , drop = FALSE]
  train_data$high_demand <- data$high_demand[train]
  # 限定公式环境，避免保存模型时连同整个 prepared（含测试集）一起保存。
  formula <- stats::as.formula("high_demand ~ .", env = baseenv())
  model <- stats::glm(formula, data = train_data,
                      family = stats::binomial(link = "logit"), na.action = stats::na.fail)
  if (!model$converged) stop("逻辑回归未收敛，请检查训练数据和特征。")
  coefficients <- stats::coef(model)
  if (anyNA(coefficients)) stop("训练特征存在常数列或完全共线，请调整 features。")

  probability <- as.numeric(stats::predict(model, newdata = inputs$data, type = "response"))
  probability_cutoff <- 0.5
  predictions <- data.frame(
    region_id = data$region_id, high_demand_prob = probability,
    predicted_label = as.integer(probability >= probability_cutoff), split = split
  )

  # 保留训练偏差。用同一组行号提取答案和预测，分开评价各集合。
  metrics <- data.frame(split = "train", metric = "deviance", value = stats::deviance(model))
  confusion_matrices <- list()
  metric_issues <- data.frame(split = character(), metric = character(), reason = character())
  for (part in unique(split)) {
    rows <- split == part
    evaluation <- evaluate_classification(
      data$high_demand[rows], predictions$high_demand_prob[rows], predictions$predicted_label[rows]
    )
    scores <- evaluation$metrics
    metrics <- rbind(metrics, data.frame(split = part, metric = names(scores), value = unname(scores)))
    confusion_matrices[[part]] <- evaluation$confusion_matrix
    issues <- evaluation$issues
    if (length(issues)) {
      metric_issues <- rbind(metric_issues, data.frame(
        split = part, metric = names(issues), reason = unname(issues)
      ))
    }
  }

  interpretation <- data.frame(
    term = names(coefficients), estimate = unname(coefficients),
    interpretation = c(
      "各特征均为 0 时的高需求对数几率。",
      rep("其他特征不变时，该特征每增加一个单位，高需求对数几率的估计变化量。", length(features))
    )
  )
  list(
    model = model, predictions = predictions, metrics = metrics, interpretation = interpretation,
    diagnostics = list(
      feature_medians = inputs$medians, class_counts = labels$class_counts[unique(split), , drop = FALSE],
      confusion_matrices = confusion_matrices, metric_issues = metric_issues
    ),
    demand_cutoff = labels$demand_cutoff, probability_cutoff = probability_cutoff
  )
}
