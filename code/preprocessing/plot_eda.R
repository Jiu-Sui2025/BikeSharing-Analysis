# 在项目根目录运行 source("code/preprocessing/plot_eda.R", encoding="UTF-8")
# 输入由 pilot_features.R 和 pilot_osm.R 生成，仅使用基础 R。
local({
  p <- "data/interim/pilot"
  read <- function(n) read.csv(file.path(p,paste0(n,".csv")))
  a <- read("pilot_environment_500")
  w <- read("pilot_weather")
  d <- read("pilot_days")
  y <- a$ride_count
  stopifnot(nrow(a)==499,!anyDuplicated(a$region_id),all(y>0),
            sum(y)==sum(d$departures),sum(y)==sum(w$Freq),nrow(w)==40)
  teal <- "#087E79"; ink <- "#173653"; grey <- "#476176"; red <- "#BF4828"
  pale <- "#DDEBEF"
  draw <- function(name,title,sub,rows,cols,h,body) {
    png(file.path("results/figures",paste0("xiamen_",name,".png")),width=1800,height=h,
        res=155,type="cairo",family=if(.Platform$OS.type=="windows") "Microsoft YaHei" else "sans")
    on.exit(dev.off())
    par(mfrow=c(rows,cols),oma=c(2.4,1,5,1),mar=c(3.5,4,2.6,1),
        las=1,bty="n",fg=ink,col=ink,col.axis=grey,col.lab=grey,col.main=ink,
        cex=1,mgp=c(2.2,.55,0),tcl=-.2)
    force(body)
    header <- function(s,line,size,color,bold=1)
      mtext(s,side=3,line=line,outer=TRUE,adj=.035,cex=size,col=color,font=bold)
    header(title,3,1.48,ink,2)
    header(sub,1,.94,grey)
    mtext("厦门    /    2020.12.21–25    06:00–10:00        Johnvon · Shared bicycle data    /    WorldPop R2025A    /    © OpenStreetMap contributors",
          1,.6,outer=TRUE,cex=.74,col=grey)
  }
  skew <- function(x) mean((x-mean(x))^3)/mean((x-mean(x))^2)^1.5
  print(c(mean=mean(y),median=median(y),skew=skew(y),log_skew=skew(log1p(y))))
  draw("distribution","骑行量集中在低值区间，右侧长尾延伸至 6,502 次",
       "499 个活跃网格    /    柱宽 100 次，曲线为零边界反射核密度，按每组网格数换算",1,1,1000,{
    par(mar=c(3.8,4.4,1,1))
    histo <- hist(y,breaks=seq(0,6600,100),plot=FALSE)
    den <- density(c(y,-y),bw=bw.nrd0(y),from=0,to=6600,n=2048)
    plot(histo,col="#A5DAD1",border="white",main="",xlab="每格五日骑行出发次数",
         ylab="",ylim=c(0,max(histo$counts)*1.12),xaxs="i",yaxs="i")
    mtext("网格数",2,2.7,las=0)
    lines(den$x,den$y*2*length(y)*100,col=teal,lwd=3)
    abline(v=median(y),col=ink,lty=2,lwd=2)
    abline(v=mean(y),col=red,lty=2,lwd=2)
    legend("topright",legend=c("核密度曲线","中位数  210 次","均值  442.2 次"),
           col=c(teal,ink,red),lty=c(1,2,2),lwd=2,bty="n")
    text(2500,max(histo$counts)*.55,sprintf("%d 个网格的出发次数超过 1,000",sum(y>1000)),font=2)
  })
  draw("transform","对数变换压缩了高需求网格之间的差距",
       "同一批 499 个活跃网格    /    两图纵轴均为网格数，横轴尺度不同，偏度按三阶标准化中心矩计算",1,2,910,{
    for(i in 1:2){
      z <- if(i==1) y else log1p(y)
      hist(z,breaks=if(i==1) seq(0,6600,200) else seq(0,9,.3),
           col=c("#4782A1",teal)[i],border="white",ylab="",xaxs="i",yaxs="i",
           main=sprintf("%s    /    偏度 %.2f",c("原始出发量","自然对数变换")[i],skew(z)),
           xlab=c("出发次数","ln(1 + 出发次数)")[i])
    }
  })
  vars <- c("ride_count","population_density","fence_count","road_density","bus_count",
            "commercial_poi","residential_buildings","residential_areas","school_poi","metro_count")
  cn <- c("骑行量","人口密度","电子围栏","道路密度","公交站","商业设施","住宅建筑","住宅用地","学校","地铁站")
  a$population_density <- a$population_density/10000
  draw("boxplots","箱线图标记待核查的极端值，保留全部原始记录",
       "各行独立刻度    /    箱须采用 1.5 倍四分位距规则，橙点为须外观测；人口密度仅用完整覆盖网格",5,1,1360,{
    par(mar=c(1.9,10,.45,9))
    for(i in 1:5){
      z <- na.omit(a[[vars[i]]])
      boxplot(z,horizontal=TRUE,yaxt="n",col="#93CFC4",border=ink,outcol=red,
              outpch=16,outcex=.7,boxwex=.48,cex.axis=.84)
      mtext(paste0(cn[i],c("（次）","（万人/km²）","（个）","（km/km²）","（个）")[i]),2,.7,cex=.88)
      mtext(sprintf("须外 %d / %d",length(boxplot.stats(z)$out),length(z)),4,.5,cex=.86,col=red)
    }
  })
  flags <- y %in% boxplot.stats(y)$out
  write.csv(a[flags,c("region_id","ride_count")],file.path(p,"ride_review.csv"),row.names=FALSE)
  draw("sparse","五类设施记录集中在少数网格",
       "499 个活跃网格    /    数字表示网格数量。地图未记录不代表现实中不存在，住宅建筑和住宅用地分别统计。",1,1,870,{
    par(mar=c(3,7,1,1))
    vals <- t(sapply(vars[6:10],function(v) table(cut(a[[v]],c(-1,0,1,4,Inf)))))
    colors <- c("#DBE7EC","#92D7CB","#328E88",ink)
    pos <- barplot(t(vals[5:1,]),horiz=TRUE,names.arg=rev(cn[6:10]),col=colors,
                   xlim=c(0,500),border="white",space=.5,axes=FALSE)
    for(i in 1:5){
      q <- vals[6-i,]
      text(cumsum(q)-q/2,pos[i],ifelse(q>=14,q,""),col=c(ink,ink,"white","white"),cex=.87)
    }
    legend("bottom",inset=c(0,-.19),legend=c("未记录","1 个","2–4 个","5 个及以上"),
           horiz=TRUE,bty="n",fill=colors,border=NA,xpd=NA)
  })
  b <- a[!is.na(a$population_density),vars[c(1,2,3,4,6)]]
  nm <- c("骑行量","人口密度","围栏","道路密度","商业设施")
  draw("pairs","骑行需求与四类环境特征的关系",
       "336 个完整覆盖网格    /    下三角为散点，上三角为 Spearman 系数。行是纵轴，列是横轴；点位按各变量范围显示。",5,5,1580,{
    par(mar=rep(.2,4))
    for(i in 1:5) for(j in 1:5){
      x <- b[[j]]; z <- b[[i]]
      plot(x,z,type="n",axes=FALSE,xlab="",ylab="")
      r <- cor(x,z,method="spearman")
      u <- par("usr")
      rect(u[1],u[3],u[2],u[4],col=if(i==j) ink else if(i<j) rgb(0,.5,.45,abs(r)*.55) else "#F1F6F8",border=NA)
      if(i>j) points(x,z,col="#126C8080",pch=16,cex=.53) else
        text(mean(u[1:2]),mean(u[3:4]),if(i==j) nm[i] else sprintf("%.2f",r),
             col=if(i==j) "white" else ink,font=2,cex=1.16)
    }
  })
  ids <- do.call(rbind,strsplit(a$region_id,"_",fixed=TRUE))
  x <- as.numeric(ids[,2]); yy <- as.numeric(ids[,3])
  draw("environment","环境特征在岛内的分布并不均匀",
       "500 米活跃网格    /    各图单独分级，深色值高。灰色为人口覆盖不完整，白色为样本外。上北下南。",2,3,1480,{
    par(mar=c(2,.15,2.1,.15))
    for(i in 1:6){
      z <- a[[vars[i]]]
      breaks <- list(c(50,200,500,1000),1:4,c(1,10,25,50),c(5,10,15,20),1:4,1:4)[[i]]
      cols <- c("#E1EDEF","#A0D6D1","#4DA6A1","#156C76","#142F50")
      plot(NA,xlim=c(10,41),ylim=c(-18,15),asp=1,axes=FALSE,xlab="",ylab="",xaxs="i",yaxs="i")
      rect(x,yy,x+1,yy+1,col=ifelse(is.na(z),"#B2B0B0",cols[1+findInterval(z,breaks)]),border=NA)
      title(paste0(cn[i],c("（次）","（万人/km²）","（个）","（km/km²）","（个）","（个）")[i]),cex.main=1)
      for(j in 1:5){
        xx <- 12+(j-1)*6.5
        rect(xx-1,-19.1,xx+1,-18.3,col=cols[j],border=NA,xpd=NA)
        text(xx,-20.1,c(paste0("<",breaks[1]),paste0("≥",breaks))[j],xpd=NA,cex=.74)
      }
    }
  })
  hourly <- w[!duplicated(w$TIME),]
  dates <- substr(hourly$TIME,1,10)
  stopifnot(nrow(hourly)==20,all(table(dates)==4),all(is.na(hourly$PRCP)))
  temp <- tapply(hourly$TEMP,dates,mean)[d$date]
  draw("weather","12 月 23 日骑行量最低，次日湿度更高但骑行量回升",
       "五日早高峰对比    /    气温与湿度取 06、07、08、09 时均值。20 条降水记录均缺失，无法据此判断降雨影响。",3,1,1220,{
    par(mar=c(1.9,8,.8,2))
    for(i in 1:3){
      z <- list(d$departures,temp,d$humidity)[[i]]
      cc <- ifelse(d$date=="2020-12-23",red,teal)
      plot(1:5,z,type="n",xlim=c(.55,5.45),ylim=c(0,max(z)*1.25),axes=FALSE,xlab="",ylab="",yaxs="i")
      mtext(c("出发次数","平均气温 (°C)","湿度 (%)")[i],2,.6,cex=.92)
      rect(1:5-.24,0,1:5+.24,z,col=cc,border=NA)
      text(1:5,z,if(i==1) format(z,big.mark=",") else sprintf("%.2f",z),pos=3,cex=.9)
      axis(1,at=1:5,labels=substr(d$date,6,10),tick=FALSE,cex.axis=.85)
    }
  })
})
