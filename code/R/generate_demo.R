# 从仓库根目录运行 Rscript code/R/generate_demo.R
set.seed(2026)
directory <- "data/demo"
dir.create(directory, recursive = TRUE, showWarnings = FALSE)
n <- 60L
region <- sprintf("SIM-%03d", seq_len(n))
block <- rep(seq_len(6L), each = 10L)
write_demo <- function(data, name) {
  utils::write.csv(data, file.path(directory, name), row.names = FALSE, na = "")
}
write_demo(
  data.frame(
    region_id = region, population_density = sample(2000:15000, n),
    commercial_poi = sample(5:100, n, replace = TRUE),
    residential_poi = sample(5:60, n, replace = TRUE),
    school_poi = sample(0:8, n, replace = TRUE),
    metro_count = sample(0:4, n, replace = TRUE),
    bus_count = sample(0:22, n, replace = TRUE),
    road_density = round(stats::runif(n, 1, 15), 2),
    ride_count = sample(120:960, n)
  ),
  "simulated_regions.csv"
)
split <- c(rep("train", 4L), "validation", "test")[block]
write_demo(
  data.frame(region_id = region, split = split, demo_block = sprintf("B%02d", block)),
  "simulated_splits.csv"
)
test_ids <- region[split == "test"]
write_demo(
  data.frame(region_id = test_ids,
             predicted_ride_count = c(820, 250, 770, 460, 880, 180, 640, 540, 390, 910)),
  "simulated_regression.csv"
)
probability <- c(0.19, 0.87, 0.82, 0.44, 0.92, 0.15, 0.52, 0.32, 0.26, 0.89)
write_demo(
  data.frame(region_id = test_ids, high_demand_prob = probability,
             predicted_label = as.integer(probability >= 0.5))[rev(seq_along(test_ids)), ],
  "simulated_classification.csv"
)
