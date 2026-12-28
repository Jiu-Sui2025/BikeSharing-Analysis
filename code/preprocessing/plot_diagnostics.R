# 在项目根目录运行。依赖 pilot_osm.R 输出和 water.overpassql 的 XML 响应。
local({
  path <- "data/interim/pilot"
  a <- read.csv(file.path(path,"pilot_environment_500.csv"))
  id <- do.call(rbind,strsplit(a$region_id,"_",fixed=TRUE))
  x <- as.numeric(id[,2]); y <- as.numeric(id[,3])
  stopifnot(!anyDuplicated(a$region_id),all(id[,1]=="500"),all(a$ride_count>0))
  g <- ifelse(!is.na(a$population_density),4L,1L+(a$coverage>=.5)+(a$coverage>=.9))
  n <- tabulate(g,4)
  med <- as.numeric(tapply(a$ride_count,g,median))
  labels <- c("<50%","50–<90%","90–<100%","100%")
  pal <- c("#CA4942","#ED9442","#F2D364","#27967F")
  ink <- "#16334B"; muted <- "#486176"; sea <- "#23578B"
  xml <- readLines("data/raw/xiamen_water.osm",encoding="UTF-8")
  stopifnot(any(grepl("</osm>",xml)),!any(grepl("<remark",xml)))
  at <- function(z,key) sub(paste0('.* ',key,'="([^"]+)".*'),'\\1',z)
  nodes <- xml[grepl("<node ",xml)]
  k <- pi/180*6371008.8/500
  xx <- (as.numeric(at(nodes,"lon"))-118)*k*cos(24.5*pi/180)
  yy <- (as.numeric(at(nodes,"lat"))-24.5)*k
  ref <- grepl("<nd ",xml)
  way <- cumsum(grepl("<way ",xml))[ref]
  v <- match(at(xml[ref],"ref"),at(nodes,"id"))
  stopifnot(!anyNA(v),length(v)>0)
  j <- which(diff(way)==0)
  u <- xx[v[j]]; w <- yy[v[j]]
  du <- xx[v[j+1]]-u; dw <- yy[v[j+1]]-w
  # 线段按网格边界切开，落入格内的非零长度才计入。不是水面面积比例。
  cuts <- function(s,d) {
    if(floor(s)==floor(s+d)) return(numeric())
    b <- seq(min(floor(s),floor(s+d))+1,max(floor(s),floor(s+d)))
    (b-s)/d
  }
  hit <- unique(unlist(lapply(which(du!=0 | dw!=0),function(i){
    t <- c(cuts(u[i],du[i]),cuts(w[i],dw[i]))
    t <- sort(unique(c(0,t[t>0 & t<1],1)))
    mid <- head(t,-1)+diff(t)/2
    paste(500,floor(u[i]+du[i]*mid),floor(w[i]+dw[i]*mid),sep="_")
  })))
  water <- a$region_id %in% hit
  print(table(partial=g!=4,water))
  tab <- data.frame(group=labels,grids=n,median_rides=med,water_line=tabulate(g[water],4))
  print(tab)
  write.csv(tab,file.path(path,"coverage_groups.csv"),row.names=FALSE)
  draw <- function(name,width,height,body) {
    png(file.path("results/figures",paste0("xiamen_",name,".png")),width=width,height=height,
        res=150,type="cairo",family=if(.Platform$OS.type=="windows") "Microsoft YaHei" else "sans")
    on.exit(dev.off())
    par(mar=rep(0,4),col=ink,fg=ink,col.axis=muted,bty="n",las=1)
    force(body)
  }
  canvas <- function() plot(NA,xlim=c(0,100),ylim=c(0,100),axes=FALSE,xlab="",ylab="",xaxs="i",yaxs="i")
  txt <- function(x,y,s,size=1,color=ink,bold=1) text(x,y,s,adj=c(0,.5),cex=size,col=color,font=bold)
  sources <- "WorldPop R2025A v1   /   Johnvon · Shared bicycle data   /   © OpenStreetMap contributors · ODbL"
  draw("coverage",1650,1320,{
    canvas()
    txt(5,95,"厦门  |  人口栅格覆盖与水域边界",1.55,ink,2)
    txt(5,90,"2020 年 12 月早高峰有出发记录的 499 个网格    /    每格约 500 m × 500 m",.96,muted)
    X <- function(z) 5+(z-9)*1.89
    Y <- function(z) 8+(z+18)*1.89*1.25
    rect(X(x),Y(y),X(x+1),Y(y+1),col=pal[g],border="white",lwd=.65)
    clip(4,67,7,86)
    segments(X(u),Y(w),X(u+du),Y(w+dw),col=sea,lwd=1.45)
    clip(0,100,0,100)
    segments(X(10),Y(-17),X(14),Y(-17),lwd=4)
    text(X(12),Y(-16.3),"2 km",cex=.84)
    txt(70,82,"人口数据覆盖率",1.1,ink,2)
    for(i in 1:4){
      h <- 81-6*i
      rect(70,h-1.3,72.1,h+1.3,col=pal[i],border=NA)
      txt(74,h,labels[i]);text(95,h,paste0(n[i]," 格"),adj=1)
    }
    segments(70,50,73,50,col=sea,lwd=3)
    txt(74,50,"海岸线与水域边界",.93)
    txt(70,44,"白色区域未纳入样本",.85,muted)
    segments(70,39,95,39,col="#CDDCE4")
    txt(70,34,"边界线穿过的网格占比",1,ink,2)
    for(i in 1:2){
      z <- if(i==1) g!=4 else g==4
      txt(70,34-i*6,sprintf("%s    %d / %d   (%.1f%%)",c("部分覆盖","完整覆盖")[i],sum(water[z]),sum(z),100*mean(water[z])),.91)
    }
    txt(70,14,"相交不代表全部缺失由水域造成",.81,muted)
    txt(5,3,sources,.74,muted)
  })
  draw("coverage_rides",1660,980,{
    canvas()
    txt(5,94,"人口覆盖率不同，骑行量分布也不同",1.48,ink,2)
    txt(5,87,"按有效人口像元所占面积分组   /   2020 年 12 月 21—25 日，每日 06:00–10:00",.96,muted)
    txt(5,77,"网格数",1.08,ink,2);txt(45,77,"每格五日出发次数（对数刻度）",1.08,ink,2)
    for(t in 0:4) {
      segments(46+12*t,19,46+12*t,70,col="#E1E8ED")
      text(46+12*t,15,10^t,cex=.85,col=muted)
    }
    for(i in 1:4){
      h <- 78-i*13
      txt(5,h,labels[i],.94)
      rect(15,h-2.5,15+n[i]/18,h+2.5,col=pal[i],border=NA)
      txt(16+n[i]/18,h,n[i],1,ink,2)
      z <- a$ride_count[g==i]
      q <- 46+12*log10(quantile(z,c(.1,.25,.5,.75,.9)))
      segments(q[1],h,q[5],h,lwd=2)
      rect(q[2],h-3,q[4],h+3,col=pal[i],border=NA)
      segments(q[3],h-3,q[3],h+3,lwd=3)
      text(q[3],h+5.1,med[i],font=2,cex=.9)
    }
    txt(5,8,"色块为中间 50% 的网格，细线为第 10 至 90 百分位，标注值为中位数。",.9,muted)
    txt(5,3,sources,.72,muted)
  })
  fields <- c("ride_count","population_density","fence_count","road_density","bus_count",
              "commercial_poi","residential_buildings","metro_count","residential_areas","school_poi")
  names_cn <- c("骑行量","人口密度","围栏数","道路密度","公交站","商业设施","住宅建筑","地铁站","住宅用地","学校")
  r <- cor(a[g==4,fields],method="spearman")
  stopifnot(all(is.finite(r)))
  print(round(r[,1],3))
  write.csv(r,file.path(path,"complete_spearman.csv"))
  draw("correlations",1680,1460,{
    canvas()
    txt(5,95,"厦门  |  骑行量与环境特征的秩相关",1.48,ink,2)
    txt(5,90,sprintf("统一使用人口覆盖完整的 %d 个网格   /   Spearman 相关系数   /   地图未记录的设施按 0 计",n[4]),.91,muted)
    colors <- colorRampPalette(c("#A53C27","#FFFDF9","#006A67"))(201)
    for(i in 1:10){
      h <- 82-i*6.9
      text(16,h,names_cn[i],adj=1,cex=.94)
      text(14+7.5*i,82,names_cn[i],cex=.84)
      for(j in 1:10){
        l <- 14+7.5*j; v <- r[i,j]
        rect(l-3.75,h-3.45,l+3.75,h+3.45,col=if(i==j)"#E7EDF2" else colors[101+round(100*v)],border="white")
        text(l,h,if(i==j)"—" else sprintf("%.2f",v),col=if(i!=j && abs(v)>.58)"white" else ink,cex=.9,font=if(j==1)2 else 1)
      }
    }
    txt(5,6,"负相关",.8);rect(12+(0:200)*.11,5,12+(1:201)*.11,7,col=colors,border=NA)
    txt(35,6,"正相关",.8); txt(48,6,"对角线省略自身相关。相关性不代表因果。",.85,muted)
    txt(5,2,sources,.7,muted)
  })
})
