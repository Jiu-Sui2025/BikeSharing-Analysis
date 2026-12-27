pilot_grid <- function(output_dir) {
  d <- read.csv(file.path(output_dir, "starts.csv"))
  stopifnot(nrow(d)>0, !anyNA(d))
  # 用局部近似距离比较尺度，仅统计观察期内有出发记录的网格。
  x <- (d$lon-118)*pi/180*6371008.8*cos(24.5*pi/180)
  y <- (d$lat-24.5)*pi/180*6371008.8
  t <- as.POSIXct(d$time, tz="Asia/Shanghai")
  slot <- format(t, "%Y-%m-%d %H:",tz="Asia/Shanghai")
  slot <- paste0(slot,ifelse(as.integer(substr(d$time,15,16))<30,"00","30"))
  save_table <- function(z,name) write.csv(z,file.path(output_dir,name),row.names=FALSE)
  save_table(as.data.frame(table(slot)), "half_hour.csv")
  stats <- lapply(c(250, 500, 1000), function(m) {
    id <- paste(m,floor(x/m),floor(y/m),sep="_")
    regions <- as.data.frame(table(region_id=id),responseName="ride_count")
    slots <- as.data.frame(table(region_id=id,slot=slot),responseName="ride_count")
    stopifnot(sum(regions$ride_count)==nrow(d),sum(slots$ride_count)==nrow(d))
    save_table(regions,paste0("regions_",m,".csv"))
    if(m==500) save_table(slots,"slots_500.csv")
    data.frame(m=m,active=nrow(regions),median=median(regions$ride_count),max=max(regions$ride_count),
               single=sum(regions$ride_count==1),empty_slot_pct=round(mean(slots$ride_count==0)*100,2))
  })
  s <- do.call(rbind,stats)
  print(s)
  save_table(s,"scales.csv")
  invisible(s)
}
