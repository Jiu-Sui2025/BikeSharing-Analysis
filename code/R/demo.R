read_demo_bundle <- function(demo_dir) {
  read_demo <- function(name) {
    utils::read.csv(file.path(demo_dir, name), fileEncoding = "UTF-8",
                    colClasses = c(region_id = "character"))
  }
  raw <- read_demo("simulated_regions.csv")
  assignments <- read_demo("simulated_splits.csv")
  fields <- c("region_id", bike_features, "ride_count")
  prepared <- prepare_data(
    raw,
    list(columns = stats::setNames(fields, fields),
         metadata = list(source = "demo", observation_window = "模拟的统一 30 日观察期")),
    list(assignments = assignments)
  )

  train <- prepared$split$split == "train"
  cutoff <- unname(stats::quantile(prepared$data$ride_count[train], 0.75, type = 7))
  regression <- read_demo("simulated_regression.csv")
  classification <- read_demo("simulated_classification.csv")

  list(
    prepared = prepared,
    regression = regression,
    classification = classification,
    demand_cutoff = cutoff,
    probability_cutoff = 0.5,
    priority = generate_priority_list(regression, classification, list(demand_cutoff = cutoff))
  )
}
