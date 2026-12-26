clean_orders <- function(src, output_dir) {
  # 下载文件虽以 .csv 结尾，内部格式是 Excel 工作簿。
  if (!file.exists(src)) stop("找不到厦门订单文件：", src)
  if (!requireNamespace("readxl", quietly = TRUE)) stop("请先安装 readxl 包")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  d <- as.data.frame(readxl::read_xlsx(src, range = readxl::cell_cols("A:G"),
    col_types = c("text","numeric","numeric","numeric","date","text","numeric")))
  names(d) <- c("bike","lat","lon","status","day","clock","seconds")
  # 车号只在每组首行填写，后续空格沿用上一个车号。
  stopifnot(!is.na(d$bike[1]), all(d$status %in% 0:1))
  d$bike <- d$bike[cummax(ifelse(is.na(d$bike), 0L, seq_len(nrow(d))))]
  d$time <- paste(as.Date(d$day),d$clock)
  d <- d[order(d$bike,d$time,method="radix"),]
  t <- as.POSIXct(d$time,format="%Y-%m-%d %H:%M:%S",tz="Asia/Shanghai")
  stopifnot(!anyNA(t))
  # 按车号和时间排序，只配对同一辆车连续出现的开锁、关锁记录。
  i <- which(d$status == 0 & seq_len(nrow(d)) < nrow(d))
  i <- i[d$status[i+1] == 1 & d$bike[i] == d$bike[i+1]]
  duration <- as.numeric(t[i+1])-as.numeric(t[i])
  # 经纬度仅做粗筛，正式划分时还需要研究区边界。
  valid <- duration > 0 & !is.na(d$lon[i]) & !is.na(d$lat[i]) &
    d$lon[i]>=117 & d$lon[i]<=119 & d$lat[i]>=24 & d$lat[i]<=25
  window <- substr(d$time[i],1,10) >= "2020-12-21" &
    substr(d$time[i],1,10) <= "2020-12-25" & d$clock[i]>="06:00:00" & d$clock[i]<"10:00:00"
  rides <- d[i[valid & window],c("time","lon","lat")]
  metrics <- c(rows=nrow(d),bikes=length(unique(d$bike)),unlocks=sum(d$status==0),
    locks=sum(d$status==1),pairs=length(i),
    duration_mismatch=sum(is.na(d$seconds[i+1]) | duration!=d$seconds[i+1]),
    duplicate_events=sum(duplicated(d[c("bike","time","status","lon","lat")])),
    invalid_pairs=sum(!valid),outside_window=sum(valid & !window),departures=nrow(rides))
  print(metrics)
  write.csv(data.frame(count=metrics),file.path(output_dir,"audit.csv"))
  write.csv(rides,file.path(output_dir,"starts.csv"),row.names=FALSE)
  invisible(metrics)
}
