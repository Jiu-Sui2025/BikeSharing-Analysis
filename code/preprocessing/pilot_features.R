# 从仓库根目录运行。仅生成试验数据，不改变 Shiny 的正式接口。
local({
  if (dir.exists(".R-library")) .libPaths(c(".R-library", .libPaths()))
  root <- "data/raw/Xiamen"
  p <- "data/interim/pilot"
  read <- function(name) read.csv(file.path(p,paste0(name,".csv")))
  save <- function(x,name) write.csv(x,file.path(p,paste0(name,".csv")),row.names=FALSE,na="")
  a <- read("regions_500")
  b <- read("slots_500")
  h <- read("half_hour")
  stopifnot(!anyDuplicated(a$region_id), !anyDuplicated(h$slot),
            !anyDuplicated(b[c("region_id","slot")]), nrow(b)==nrow(a)*nrow(h),
            all(tapply(b$ride_count,b$region_id,sum)[a$region_id]==a$ride_count),
            all(tapply(b$ride_count,b$slot,sum)[h$slot]==h$Freq))

  # 电子围栏是闭合四边形，末点重复。按四角均值分配，每个几何对象只计一次。
  f <- readxl::read_xlsx(file.path(root,"Electronic fence data/STATION.csv"))
  v <- strsplit(gsub("[", "", gsub("]", "", f$FENCE_LOC, fixed=TRUE),fixed=TRUE),",",fixed=TRUE)
  stopifnot(all(lengths(v)==10))
  xy <- matrix(as.numeric(unlist(v)),ncol=10,byrow=TRUE)
  stopifnot(all(is.finite(xy)),all(xy[,1:2]==xy[,9:10]))
  key <- apply(xy,1,function(z) paste(sort(paste(z[c(1,3,5,7)],z[c(2,4,6,8)])),collapse=";"))
  lon <- rowMeans(xy[,c(1,3,5,7)])
  lat <- rowMeans(xy[,c(2,4,6,8)])
  k <- pi/180*6371008.8
  id <- paste(500,floor((lon-118)*k*cos(24.5*pi/180)/500),
              floor((lat-24.5)*k/500),sep="_")
  keep <- !duplicated(key)
  a$fence_count <- as.integer(table(factor(id[keep],levels=a$region_id)))
  stopifnot(sum(a$fence_count)==sum(keep & id %in% a$region_id))
  print(c(records=nrow(f), repeated_ids=sum(duplicated(f$FENCE_ID)),
          duplicate_shapes=sum(!keep),matched=sum(a$fence_count),
          outside=sum(keep)-sum(a$fence_count),zero=sum(a$fence_count==0),
          rho=cor(a$fence_count,a$ride_count,method="spearman")))
  save(a,"pilot_fences_500")
  save(data.frame(fence_id=f$FENCE_ID,lon,lat,region_id=id,keep,
                  active=id %in% a$region_id),"fence_audit")

  # 整点天气匹配同一小时内两个半小时段。缺失降水不补零。
  w <- read.csv(file.path(root,"Weather data/Weather data.csv"))
  hour <- paste0(substr(h$slot,1,13),":00:00")
  j <- match(hour,w$TIME)
  stopifnot(!anyNA(j),!anyDuplicated(w$TIME),length(unique(hour))==20)
  weather <- cbind(h,w[j,c("TIME","TEMP","RHUM","PRCP","COCO")])
  save(weather,"pilot_weather")
  date <- substr(b$slot,1,10)
  day <- xtabs(ride_count ~ region_id + date,b)
  target <- "2020-12-23"
  other <- rowMeans(day[,colnames(day)!=target])
  check <- data.frame(region_id=rownames(day),dec23=day[,target],other_mean=other)
  save(check,"dec23_regions")
  summary <- data.frame(date=colnames(day),departures=colSums(day),active=colSums(day>0),
                        humidity=tapply(weather$RHUM,substr(h$slot,1,10),mean))
  print(summary)
  save(summary,"pilot_days")
  z <- xtabs(Freq ~ time + date,data.frame(h,time=substr(h$slot,12,16),date=substr(h$slot,1,10)))
  baseline <- rowMeans(z[,colnames(z)!=target])
  compare <- data.frame(time=rownames(z),dec23=z[,target],other_mean=baseline,
                        drop_pct=round(100*(1-z[,target]/baseline),1))
  print(compare)
  save(compare,"dec23_slots")
  print(c(lower=sum(check$dec23<other),higher=sum(check$dec23>other),
          equal=sum(check$dec23==other),missing_precip_hours=sum(is.na(w$PRCP[unique(j)]))))
})
