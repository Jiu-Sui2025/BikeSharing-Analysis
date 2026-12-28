# 从仓库根目录运行 source("code/preprocessing/run_pilot.R", encoding = "UTF-8")
local({
  if (dir.exists(".R-library")) .libPaths(c(".R-library", .libPaths()))
  source("code/preprocessing/clean_orders.R", local = TRUE, encoding = "UTF-8")
  source("code/preprocessing/pilot_grid.R", local = TRUE, encoding = "UTF-8")

  output_dir <- "data/interim/pilot"
  clean_orders("data/raw/Xiamen/Order data/order data.csv", output_dir)
  pilot_grid(output_dir)
})
