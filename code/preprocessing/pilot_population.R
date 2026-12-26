# 从项目根目录运行。另需 terra 包，先运行 pilot_features.R。
# Bondarenko et al. (2025), WorldPop R2025A v1, CC BY 4.0
# https://hub.worldpop.org/geodata/summary?id=72922
local({
  if (dir.exists(".R-library")) .libPaths(c(".R-library", .libPaths()))
  path <- "data/interim/pilot"
  a <- read.csv(file.path(path,"pilot_fences_500.csv"))
  src <- "data/raw/worldpop_2020.tif"
  url <- "https://data.worldpop.org/GIS/Population/Global_2015_2030/R2025A/2020/CHN/v1/100m/constrained/chn_pop_2020_CN_100m_R2025A_v1.tif"
  if (!file.exists(src)) stop("请先将全国文件下载至 ",src,"  ",url)
  stopifnot(file.size(src)==919833659, !anyDuplicated(a$region_id))
  china <- terra::rast(src)
  stopifnot(terra::is.lonlat(china),all(abs(terra::res(china)-1/1200)<1e-8))
  # 复用试验网格原点和比例尺，反推每个格子的经纬度边界。
  id <- do.call(rbind,strsplit(a$region_id,"_",fixed=TRUE))
  stopifnot(all(id[,1]=="500"))
  dy <- 500/(pi/180*6371008.8)
  dx <- dy/cos(24.5*pi/180)
  x <- 118+as.numeric(id[,2])*dx
  y <- 24.5+as.numeric(id[,3])*dy
  area <- terra::ext(min(x),max(x)+dx,min(y),max(y)+dy)
  pop <- terra::crop(china,area,snap="out")
  pixels <- terra::as.matrix(pop,wide=TRUE)
  stopifnot(all(pixels>=0,na.rm=TRUE),any(pixels>0,na.rm=TRUE))
  # 每个像元的值是估计人数。按重叠面积比例分摊，分别计算东西和南北两向权重。
  weights <- function(start,width,centres,step) {
    offset <- outer(start,centres-step/2,"-")/step
    pmax(pmin(offset+width/step,1)-pmax(offset,0),0)
  }
  wx <- weights(x,dx,terra::xFromCol(pop,1:ncol(pop)),terra::res(pop)[1])
  wy <- weights(y,dy,terra::yFromRow(pop,1:nrow(pop)),terra::res(pop)[2])
  aggregate_grid <- function(z) rowSums((wy %*% z)*wx)
  # 两格共享中间像元，人数应守恒。
  check <- weights(c(0,1.5),1.5,c(.5,1.5,2.5),1)
  stopifnot(all(drop(check %*% c(10,20,40))==c(20,50)))
  total <- rowSums(wx)*rowSums(wy)
  stopifnot(all(abs(total-dx*dy/prod(terra::res(pop)))<1e-6))
  coverage <- aggregate_grid(1*!is.na(pixels))/total
  pixels[is.na(pixels)] <- 0
  observed <- aggregate_grid(pixels)
  # 覆盖不足的网格保留已知部分人数，但不将缺失区域解释为零人口。
  a$coverage <- round(coverage,6)
  a$known_population <- round(observed,2)
  a$population_density <- ifelse(coverage>0.999999,round(observed/0.25,2),NA_real_)
  print(summary(a))
  valid <- subset(a,!is.na(population_density))
  stopifnot(nrow(valid)>2, sum(observed)<=sum(pixels)+1e-4)
  rho <- cor(valid[c("ride_count","fence_count","population_density")],method="spearman")
  print(rho)
  print(nrow(valid))
  write.csv(a,file.path(path,"pilot_population_500.csv"),row.names=FALSE,na="")
  write.csv(rho,file.path(path,"pilot_spearman.csv"))
})
