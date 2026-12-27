# 先执行 pilot_population.R，再从根目录运行本脚本。
local({
  a <- read.csv("data/interim/pilot/pilot_population_500.csv")
  valid <- subset(a, is.finite(population_density))
  stopifnot(nrow(valid)>2, !anyDuplicated(a$region_id))
  rho <- cor(valid$population_density, valid$ride_count, method="spearman")
  dir.create("results/figures", recursive=TRUE, showWarnings=FALSE)
  png("results/figures/xiamen_population.png", width=1480, height=950,
      res=150, type="cairo", family=if (.Platform$OS.type=="windows") "Microsoft YaHei" else "sans")
  tryCatch({
    par(mar=c(6,6,5,2), bty="n",las=1, col.axis="#375367",col.main="#17334A")
    # 骑行量跨越多个数量级，纵轴取对数，刻度标注原始次数。
    stopifnot(all(valid$ride_count>0))
    plot(valid$population_density, valid$ride_count, type="n", log="y",
         axes=FALSE, xlab="", ylab="")
    ticks <- c(1,3,10,30,100,300,1000,3000,10000)
    abline(h=ticks,col="#DFE8EE")
    axis(1)
    axis(2,at=ticks,labels=ticks)
    points(valid$population_density,valid$ride_count,pch=16,cex=1.1,col="#007D7970")
    title("厦门早高峰骑行量与估计人口密度",line=2.4)
    mtext(sprintf("500 米网格    /    覆盖完整 %d 格，共 %d 格    /    Spearman ρ = %.3f",
                  nrow(valid),nrow(a),rho),3,.6,col="#375367")
    mtext("估计人口密度（人 / 平方千米）",1,2.4)
    mtext("五日出发次数（对数刻度）",2,4,las=0)
    mtext("2020 年 12 月 21—25 日 06:00–10:00    ·    WorldPop R2025A v1 / Johnvon, Shared bicycle data",
          1,4.4,cex=.78,col="#375367")
  }, finally=dev.off())
})
