# 在项目根目录执行 source("code/preprocessing/plot_pilot.R", encoding="UTF-8")
local({
  read <- function(name) read.csv(file.path("data/interim/pilot", paste0(name,".csv")))
  d <- read("starts")
  h <- read("half_hour")
  s <- read("scales")
  stopifnot(nrow(h)==40, sum(h$Freq)==nrow(d), !anyDuplicated(h$slot))
  out <- "results/figures"
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  ink <- "#17334A"
  teal <- "#007D79"
  orange <- "#C44B22"
  draw <- function(name, width, height, body) {
    png(file.path(out,paste0(name,".png")), width=width,height=height,res=135,
        type="cairo",family=if (.Platform$OS.type=="windows") "Microsoft YaHei" else "sans")
    on.exit(dev.off())
    par(mar=c(4,4,4,1.5), col=ink,col.axis=ink,col.lab=ink,col.main=ink,
        bty="n",las=1,mgp=c(2.4,.55,0),tcl=-.2)
    force(body)
  }
  # 与 pilot_grid.R 采用同一局部坐标原点，单位为千米
  k <- pi/180*6371.0088
  x <- (d$lon-118)*k*cos(24.5*pi/180)
  y <- (d$lat-24.5)*k
  frame <- function() plot(NA,xlim=c(5,21),ylim=c(-9,8),asp=1,
                             axes=FALSE,xlab="",ylab="",xaxs="i",yaxs="i")
  scale_bar <- function() {
    segments(6,-8,8,-8,lwd=3)
    text(7,-7.5,"2 km",cex=.8)
  }
  draw("xiamen_starts",1080,1100,{
    frame()
    points(x,y,pch=16,cex=.22,col="#007D7925")
    scale_bar()
    title("厦门骑行起点分布",line=2)
    mtext("2020 年 12 月 21—25 日  ·  每日 06:00–10:00",3,.4)
    mtext(sprintf("共 %s 次出发   /   上北下南，叠加点越多颜色越深",format(nrow(d),big.mark=",")),1,1)
  })
  # 面积标准化后使用相同色阶，避免大网格仅因面积更大而显得更热
  cuts <- c(0,100,500,1000,2000,5000,10000,Inf)
  pal <- c("#DFEBEF","#B6DEDB","#76C8BC","#319A96","#176876","#26415F","#CE5129")
  key <- function() legend("center",legend=c("<100","100–499","500–999","1000–1999",
      "2000–4999","5000–9999","≥10000"),fill=pal,border=NA,horiz=TRUE,bty="n",cex=.72)
  grid_map <- function(m) {
    a <- read(paste0("regions_",m))
    stopifnot(sum(a$ride_count)==nrow(d),nrow(a)==s$active[s$m==m])
    ids <- do.call(rbind,strsplit(a$region_id,"_",fixed=TRUE))
    w <- m/1000
    left <- as.numeric(ids[,2])*w
    bottom <- as.numeric(ids[,3])*w
    frame()
    rect(left,bottom,left+w,bottom+w,border=NA,col=pal[findInterval(a$ride_count/w^2,cuts)])
    scale_bar()
    title(sprintf("%d m   /   %d 个活跃网格",m,nrow(a)),cex.main=1.1)
    mtext(sprintf("每格中位数 %d 次",median(a$ride_count)),1,.3)
  }
  for (sizes in list(500,c(250,500,1000))) {
    n <- length(sizes)
    draw(if(n==1) "xiamen_heat" else "xiamen_scales",if(n==1) 1350 else 2100,
         if(n==1) 1330 else 970,{
      layout(rbind(seq_len(n),rep(n+1,n)),heights=c(8,1))
      par(oma=c(0,0,4,0),mar=c(2,1,2,1))
      for(m in sizes) grid_map(m)
      par(mar=rep(0,4))
      plot.new()
      key()
      mtext("厦门早高峰骑行出发密度",3,2,outer=TRUE,font=2,cex=1.35)
      mtext("五日累计出发次数 / 平方千米   ·   白色表示未记录出发或范围外",3,.35,outer=TRUE)
    })
  }
  times <- substr(h$slot,12,16)
  days <- substr(h$slot,6,10)
  z <- xtabs(Freq ~ times + days, h)
  stopifnot(all(dim(z)==c(8,5)),sum(z)==nrow(d))
  print(colSums(z))
  print(rowMeans(z))
  draw("xiamen_peak",1450,880,{
    par(mar=c(5,5,5,2))
    plot(1:8,rowMeans(z),type="n",ylim=c(0,15000),axes=FALSE,xlab="",ylab="")
    abline(h=seq(0,15000,3000),col="#DFE8EE")
    axis(1,1:8,rownames(z))
    axis(2,seq(0,15000,3000))
    matlines(1:8,z,col="#ABBFCB",lty=1,lwd=2)
    lines(1:8,z[,"12-23"],type="o",pch=16,col=orange,lwd=3)
    lines(1:8,rowMeans(z),type="o",pch=16,col=teal,lwd=4)
    legend("topleft",c("五日均值","12 月 23 日","其余各日"),col=c(teal,orange,"#ABBFCB"),
           lwd=3,bty="n",cex=.9)
    title("厦门早高峰各半小时出发量",line=2)
    mtext("2020 年 12 月 21—25 日  ·  单位为次",3,.4)
    mtext("半小时区间起始时间（北京时间）",1,2.4)
  })
})
