# 从仓库根目录运行
for (path in c("code/R/data.R", "code/R/priority.R", "code/R/demo.R")) {
  source(path, encoding = "UTF-8")
}
local({
  input <- data.frame(
    zone = c("004", "001", "002", "003"),
    trips = c(NA_real_, 12, 8, 0),
    density = c(10, 20, NA_real_, 30)
  )
  assignments <- data.frame(
    region_id = c("002", "003", "001", "004"),
    split = c("validation", "test", "train", "train")
  )
  adapted <- prepare_data(
    input,
    list(columns = c(region_id = "zone", ride_count = "trips",
                     population_density = "density"),
         unit_factors = c(population_density = 100)),
    list(assignments = assignments)
  )
  stopifnot(
    identical(adapted$data$region_id, c("001", "002", "003")),
    identical(adapted$data$population_density, c(2000, NA_real_, 3000)),
    identical(adapted$split$split, c("train", "validation", "test")),
    identical(adapted$report$excluded_regions, "004"),
    identical(adapted$features, "population_density")
  )
})

demo <- read_demo_bundle("data/demo")
prepared <- demo$prepared
test_ids <- prepared$split$region_id[prepared$split$split == "test"]
stopifnot(
  nrow(prepared$data) == 60L,
  identical(as.integer(table(factor(prepared$split$split,
                                    levels = c("train", "validation", "test")))), c(40L, 10L, 10L)),
  identical(prepared$data$region_id, prepared$split$region_id),
  setequal(demo$regression$region_id, test_ids),
  setequal(demo$classification$region_id, test_ids),
  identical(demo$demand_cutoff, unname(quantile(prepared$data$ride_count[
    prepared$split$split == "train"], 0.75, type = 7))),
  nrow(summarize_data(prepared$data, c("ride_count", "road_density"))) == 2L,
  inherits(plot_distribution(prepared$data, "ride_count"), "ggplot")
)
rows <- demo$priority$priority
stopifnot(
  nrow(rows) == length(test_ids),
  !is.unsorted(-rows$score),
  identical(rows$high_demand_prob, demo$classification$high_demand_prob[
    match(rows$region_id, demo$classification$region_id)]),
  all(rows$review_required == (rows$regression_high != as.logical(rows$predicted_label))),
  any(rows$review_required),
  any(!rows$review_required)
)
wrong <- demo$classification[-1L, , drop = FALSE]
stopifnot(inherits(try(generate_priority_list(
  demo$regression, wrong, list(demand_cutoff = demo$demand_cutoff)
), silent = TRUE), "try-error"))
cat("PASS: demo data, shared split, summary, plot, priority join and review\n")

library(shiny)
library(bslib)
for (path in list.files("code/modules", full.names = TRUE)) {
  page <- new.env(parent = globalenv())
  sys.source(path, envir = page)
  name <- tools::file_path_sans_ext(basename(path))
  stopifnot(length(ls(page)) == 2L)
  stopifnot(is.function(get(paste0(name, "_ui"), envir = page)),
            is.function(get(paste0(name, "_server"), envir = page)))
  source(path, encoding = "UTF-8")
}
testServer(overview_server, args = list(prepared = prepared), {
  stopifnot(grepl("60 个模拟区域", output$status, fixed = TRUE))
})
testServer(preprocessing_server, args = list(prepared = prepared), {
  stopifnot(grepl("ride_count", output$quality, fixed = TRUE),
            grepl("测试集", output$split, fixed = TRUE),
            grepl("SIM-001", output$data, fixed = TRUE))
})
testServer(regression_server, args = list(predictions = demo$regression), {
  stopifnot(grepl("SIM-051", output$predictions, fixed = TRUE))
})
testServer(classification_server, args = list(predictions = demo$classification,
           demand_cutoff = demo$demand_cutoff, probability_cutoff = demo$probability_cutoff), {
  stopifnot(grepl("训练集模拟需求界值", output$cutoffs, fixed = TRUE),
            grepl("SIM-051", output$predictions, fixed = TRUE))
})
testServer(descriptive_server, args = list(prepared = prepared), {
  session$setInputs(field = "ride_count")
  stopifnot(grepl("ride_count", output$summary, fixed = TRUE))
  stopifnot(!is.null(output$distribution$src))
  session$setInputs(field = "road_density")
  stopifnot(grepl("road_density", output$summary, fixed = TRUE))
})
testServer(integration_server, args = list(result = demo$priority), {
  stopifnot(grepl("待复核", output$priority, fixed = TRUE))
})
cat("PASS: six modules load independently and their key outputs render\n")
