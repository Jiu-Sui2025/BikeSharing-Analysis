# 从仓库根目录调用，默认不把时间口径未确认的围栏数用作预测特征。
read_xiamen <- function(observed=FALSE, include_fence=FALSE, path="data/processed") {
  read <- function(name) read.csv(file.path(path,paste0(name,".csv")),
                                  colClasses=c(region_id="character"),fileEncoding="UTF-8")
  raw <- read("rides")
  align <- function(tab) {
    idx <- match(raw$region_id,tab$region_id)
    stopifnot(!anyDuplicated(tab$region_id),!anyNA(idx))
    tab[idx,,drop=FALSE]
  }
  pop <- align(read("population_support"))
  raw$population_density <- if (observed) pop$observed_density else pop$baseline_density
  osm <- align(read("osm_features"))
  raw <- cbind(raw,osm[setdiff(names(osm),"region_id")])
  assignments <- read("splits")
  fields <- c("region_id",bike_features,"ride_count")
  result <- prepare_data(raw,list(columns=setNames(fields,fields),
    metadata=list(source="Xiamen v1",observation_window="2020-12-21/25 06:00-10:00 UTC+8")),
    list(assignments=assignments))
  coverage <- pop[match(result$data$region_id, pop$region_id), ]
  result$report$population_coverage <- data.frame(
    region_id = coverage$region_id,
    incomplete = is.na(coverage$observed_density)
  )
  if (include_fence) {
    f <- raw$fence_count[match(result$data$region_id,raw$region_id)]
    stopifnot(is.numeric(f),all(is.finite(f)),all(f>=0 & f==floor(f)))
    result$data$fence_count <- f
    result$features <- c(result$features,"fence_count")
    result$report$missing <- c(result$report$missing,fence_count=0L)
  }
  result
}
