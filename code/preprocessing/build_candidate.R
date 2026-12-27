# 从仓库根目录运行，保留原始人口列和填补记录。仅本地联调。
local({
  source("code/R/data.R", local=TRUE, encoding="UTF-8")
  out <- "data/interim/model_v1"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  a <- read.csv("data/interim/pilot/pilot_environment_500.csv")
  a <- a[order(a$region_id,method="radix"),]
  stopifnot(nrow(a)==499,!anyDuplicated(a$region_id),sum(a$ride_count)==220675,
            all(a$coverage>0 & a$coverage<=1), all(a$known_population>=0))
  id <- do.call(rbind,strsplit(a$region_id,"_",fixed=TRUE))
  x <- as.integer(id[,2]); y <- as.integer(id[,3])
  stopifnot(all(id[,1]=="500"))
  # 以 4×4 个试验网格为一块，随机打乱块序。仅按样本数确定两个切分点。
  block <- paste(x%/%4,y%/%4,sep="_")
  set.seed(20261226)
  blocks <- sample(sort(unique(block),method="radix"))
  idx <- match(block,blocks)
  cum <- cumsum(tabulate(idx))/nrow(a)
  groups <- c("train","validation","test")
  part <- groups[1L+(idx>which.min(abs(cum-.70)))+(idx>which.min(abs(cum-.85)))]
  split <- data.frame(region_id=a$region_id,split=part)
  train <- part=="train"
  stopifnot(all(tapply(part,block,function(z) length(unique(z)))==1))
  adj <- as.matrix(dist(cbind(x,y)))==1
  pairs <- adj & upper.tri(adj)
  print(c(blocks=length(blocks),neighbors=sum(pairs),cross=sum(pairs & outer(part,part,"!="))))
  miss <- is.na(a$population_density)
  # 已观测区域的人口贡献固定。未覆盖部分分别试算零、训练集中位数及附近训练网格中位数。
  # 这些均为假设，不是对水域或实际人口的判定。
  donor <- which(train & !miss)
  stopifnot(length(donor)>=5)
  base <- median(a$population_density[donor])
  nearest <- function(i) {
    dist2 <- (x[donor]-x[i])^2+(y[donor]-y[i])^2
    median(a$population_density[donor[dist2<=sort(dist2)[5]]])
  }
  low <- ifelse(miss,a$known_population/0.25,a$population_density)
  fraction <- ifelse(miss,1-a$coverage,0)
  local_est <- low+fraction*vapply(seq_len(nrow(a)),nearest,numeric(1))
  reference <- low+fraction*base
  print(c(train_median=base,partial=sum(miss),partial_rides=sum(a$ride_count[miss])))
  print(sapply(list(zero=low,global=reference,local=local_est),function(z) median(z[miss])))
  audit <- data.frame(split,block,coverage=a$coverage,observed_density=a$population_density,
                      lower_bound=low,train_median_est=round(reference,2),local_est=round(local_est,2))
  # 原表保留 NA，另导出按当前共享划分生成的基线。交叉验证须在折内重算。
  a$residential_poi <- a$residential_buildings
  fields <- c("region_id","population_density","commercial_poi","residential_poi","school_poi",
              "metro_count","bus_count","road_density","ride_count")
  raw <- a[fields]
  model <- raw
  model$population_density[miss] <- round(reference[miss],2)
  for (z in list(raw,model)) {
    check <- prepare_data(z,list(columns=setNames(fields,fields)),list(assignments=split))
    stopifnot(identical(check$data$region_id,split$region_id))
  }
  stopifnot(!anyNA(model),all(model$population_density[!miss]==raw$population_density[!miss]))
  cutoff <- quantile(a$ride_count[train],.75,type=7,names=FALSE)
  report <- do.call(rbind,lapply(groups,function(s) {
    i <- part==s
    data.frame(split=s,regions=sum(i),blocks=length(unique(block[i])),partial=sum(miss[i]),
      complete=sum(!miss[i]),high=sum(a$ride_count[i]>=cutoff),review=sum(a$ride_count[i] %in% boxplot.stats(a$ride_count)$out))
  }))
  print(report); print(c(cutoff=cutoff))
  stopifnot(all(report$high>0 & report$high<report$regions))
  save <- function(z,n) write.csv(z,file.path(out,paste0(n,".csv")),row.names=FALSE,na="")

  save(audit,"population_audit");save(report,"split_report")
  # 从逐笔起点独立回算按日总量，并核查高值是否由单日主导。
  starts <- read.csv("data/interim/pilot/starts.csv")
  k <- pi/180*6371008.8/500
  rid <- paste(500,floor((starts$lon-118)*k*cos(24.5*pi/180)),floor((starts$lat-24.5)*k),sep="_")
  daily <- table(factor(rid,levels=a$region_id),substr(starts$time,1,10))
  stopifnot(!anyNA(match(rid,a$region_id)),ncol(daily)==5,all(rowSums(daily)==a$ride_count))
  flag <- a$ride_count %in% boxplot.stats(a$ride_count)$out
  review <- data.frame(a[flag,c("region_id","ride_count")],unclass(daily[flag,]),
                       peak_share=apply(daily[flag,],1,max)/a$ride_count[flag])
  print(c(flagged=nrow(review),all_days=sum(rowSums(daily[flag,]>0)==5),max_share=max(review$peak_share)))
  save(review,"review_daily")
  out <- "data/processed"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  raw$fence_count <- model$fence_count <- a$fence_count
  layer <- read.csv("data/interim/pilot/osm_layer.csv")
  layer$residential_poi <- layer$residential_buildings
  save(layer[c("region_id",setdiff(bike_features,"population_density"))],"osm_features")
  save(raw[c("region_id","ride_count","fence_count")],"rides")
  save(raw,"regions_observed")
  save(model,"regions_baseline")
  save(split,"splits")
  save(data.frame(region_id=a$region_id,coverage=a$coverage,
                  known_population=a$known_population,observed_density=raw$population_density,
                  baseline_density=model$population_density,block=block),"population_support")
})
