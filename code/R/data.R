bike_features <- c(
  "population_density", "commercial_poi", "residential_poi", "school_poi",
  "metro_count", "bus_count", "road_density"
)

prepare_data <- function(raw_data, field_map, split_spec) {
  required <- c("region_id", "ride_count")
  if (!is.data.frame(raw_data) || !is.character(field_map$columns) ||
      is.null(names(field_map$columns)) || anyDuplicated(names(field_map$columns))) {
    stop("请提供原始数据表和命名的字段映射。")
  }
  columns <- field_map$columns
  if (!all(required %in% names(columns)) || !all(columns %in% names(raw_data)) ||
      !all(names(columns) %in% c(required, bike_features)) || anyDuplicated(columns)) {
    stop("字段映射必须包含区域编号和骑行量，且每个源列只能映射一次。")
  }

  data <- raw_data[, unname(columns), drop = FALSE]
  names(data) <- names(columns)
  data$region_id <- trimws(as.character(data$region_id))
  if (anyNA(data$region_id) || any(!nzchar(data$region_id)) || anyDuplicated(data$region_id)) {
    stop("区域编号不能为空或重复。")
  }

  features <- intersect(bike_features, names(data))
  numeric_fields <- c(features, "ride_count")
  factors <- field_map$unit_factors
  if (!is.null(factors) && (!is.numeric(factors) || is.null(names(factors)) ||
      anyDuplicated(names(factors)) || !all(names(factors) %in% numeric_fields) ||
      any(!is.finite(factors) | factors <= 0))) {
    stop("单位转换系数须为有限的正数，并以已映射的数值字段命名。")
  }
  count_fields <- setdiff(numeric_fields, c("population_density", "road_density"))
  for (field in numeric_fields) {
    values <- data[[field]]
    if (!is.numeric(values)) stop(sprintf("%s 必须为数值列。", field))
    if (field %in% names(factors)) values <- values * factors[[field]]
    if (any(is.nan(values) | (!is.na(values) & (!is.finite(values) | values < 0)))) {
      stop(sprintf("%s 必须为有限的非负数或 NA。", field))
    }
    if (field %in% count_fields && any(values != floor(values), na.rm = TRUE)) {
      stop(sprintf("%s 必须为整数计数。", field))
    }
    data[[field]] <- values
  }

  missing_counts <- vapply(data, function(values) sum(is.na(values)), integer(1))
  missing_target <- is.na(data$ride_count)
  excluded_regions <- data$region_id[missing_target]
  data <- data[!missing_target, , drop = FALSE]

  assignments <- split_spec$assignments
  subsets <- c("train", "validation", "test")
  if (!is.data.frame(assignments) || !all(c("region_id", "split") %in% names(assignments)) ||
      !is.character(assignments$region_id) || anyNA(assignments$region_id) ||
      any(!nzchar(trimws(assignments$region_id))) || anyDuplicated(assignments$region_id) ||
      !all(assignments$region_id %in% c(data$region_id, excluded_regions)) ||
      !all(assignments$split %in% subsets)) {
    stop("划分表须使用已知且唯一的字符型区域编号和合法的集合名称。")
  }
  split_index <- match(data$region_id, assignments$region_id)
  if (anyNA(split_index) || !all(subsets %in% assignments$split[split_index])) {
    stop("划分表须覆盖有效区域，且训练、验证、测试集均须有样本。")
  }

  list(
    data = data,
    split = assignments[split_index, c("region_id", "split"), drop = FALSE],
    features = features,
    report = list(input_rows = nrow(raw_data), missing = missing_counts,
                  excluded_regions = excluded_regions,
                  unmapped_features = setdiff(bike_features, features)),
    metadata = field_map$metadata
  )
}

summarize_data <- function(data, fields) {
  if (!is.character(fields) || !length(fields) || !all(fields %in% names(data)) ||
      !all(vapply(data[fields], is.numeric, logical(1)))) {
    stop("请选择数据表中存在的数值字段。")
  }

  rows <- lapply(fields, function(field) {
    values <- data[[field]]
    observed <- values[!is.na(values)]
    data.frame(
      field = field, n = nrow(data), missing = sum(is.na(values)),
      mean = if (length(observed)) mean(observed) else NA_real_,
      median = if (length(observed)) stats::median(observed) else NA_real_,
      min = if (length(observed)) min(observed) else NA_real_,
      max = if (length(observed)) max(observed) else NA_real_
    )
  })
  do.call(rbind, rows)
}

plot_distribution <- function(data, field, group = NULL) {
  if (!is.character(field) || length(field) != 1L || !field %in% names(data) ||
      !is.numeric(data[[field]])) stop("分布图需要一个数值字段。")
  if (!is.null(group) && (!is.character(group) || length(group) != 1L ||
      !group %in% names(data))) stop("分组列不存在。")

  plot <- ggplot2::ggplot(
    data, ggplot2::aes(x = .data[[field]])
  ) + ggplot2::geom_histogram(bins = 12, fill = "#087f75", colour = "white", na.rm = TRUE) +
    ggplot2::labs(x = field, y = "区域数") + ggplot2::theme_minimal(base_size = 14)

  if (!is.null(group)) plot <- plot + ggplot2::facet_wrap(ggplot2::vars(.data[[group]]))
  plot
}
