# 从仓库根目录运行，依赖 pilot_population.R 的输出。仅供探索，不改正式字段。
local({
  p <- "data/interim/pilot"
  a <- read.csv(file.path(p,"pilot_population_500.csv"))
  stopifnot(!anyDuplicated(a$region_id))
  active <- a
  # 先独立汇总矩形范围内的 OSM 图层，不用骑行记录筛选地图对象。
  cells <- expand.grid(x=10:40,y=-18:14)
  a <- data.frame(region_id=paste(500,cells$x,cells$y,sep="_"))
  # 复用 pilot_grid 的局部坐标，以 500 米为 1 个单位
  k <- pi/180*6371008.8/500
  gx <- function(lon) (lon-118)*k*cos(24.5*pi/180)
  gy <- function(lat) (lat-24.5)*k
  grid <- function(x,y) paste(500,floor(x),floor(y),sep="_")
  f <- read.delim("data/raw/xiamen_poi.psv",sep="|",quote="",fileEncoding="UTF-8",
                  colClasses="character",fill=FALSE)
  stopifnot(nrow(f)>0,!anyDuplicated(f[1:2]))
  f$region <- grid(gx(as.numeric(f$X.lon)),gy(as.numeric(f$X.lat)))
  count <- function(mask) {
    z <- f[mask,]
    # 同格同名只保留一个，未命名对象按类型与编号区分。
    key <- ifelse(nzchar(trimws(z$name)),trimws(z$name),paste(z$X.type,z$X.id))
    tabulate(match(z$region[!duplicated(paste(z$region,key))],a$region_id),nbins=nrow(a))
  }
  a$commercial_poi <- count(!f$shop %in% c("","no","vacant") |
    f$amenity %in% c("restaurant","cafe","fast_food","bank","marketplace"))
  a$residential_buildings <- tabulate(match(f$region[f$building %in% c("apartments","house","residential")],a$region_id),nbins=nrow(a))
  a$residential_areas <- tabulate(match(f$region[f$landuse=="residential"],a$region_id),nbins=nrow(a))
  a$school_poi <- count(f$amenity=="school")
  a$metro_count <- count(f$railway=="station" & f$station=="subway")
  a$bus_count <- count(f$highway=="bus_stop")

  # 仅处理随附查询返回的 Overpass XML。沿每段穿过的网格边界切分线段。
  xml <- readLines("data/raw/xiamen_roads.osm",encoding="UTF-8")
  stopifnot(any(grepl("</osm>",xml)),!any(grepl("<remark",xml)))
  attrval <- function(lines,key) sub(paste0('.* ',key,'="([^"]+)".*'),'\\1',lines)
  nodes <- xml[grepl("<node ",xml)]
  x <- gx(as.numeric(attrval(nodes,"lon")))
  y <- gy(as.numeric(attrval(nodes,"lat")))
  ref <- grepl("<nd ",xml)
  way <- cumsum(grepl("<way ",xml))[ref]
  v <- match(attrval(xml[ref],"ref"),attrval(nodes,"id"))
  stopifnot(length(v)>0,!anyNA(v),all(is.finite(c(x,y))))
  i <- which(diff(way)==0)
  from <- v[i]; to <- v[i+1]
  x0 <- x[from]; y0 <- y[from]
  dx <- x[to]-x0; dy <- y[to]-y0
  cuts <- function(u,d) {
    if (floor(u)==floor(u+d)) return(numeric())
    edges <- seq(min(floor(u),floor(u+d))+1,max(floor(u),floor(u+d)))
    (edges-u)/d
  }
  km <- sqrt(dx^2+dy^2)*0.5
  ids <- grid(x0,y0)
  cross <- which(ids!=grid(x[to],y[to]))
  pieces <- lapply(cross,function(j) {
    t <- c(cuts(x0[j],dx[j]),cuts(y0[j],dy[j]))
    t <- sort(unique(c(0,t[t>0 & t<1],1)))
    mid <- head(t,-1)+diff(t)/2
    list(id=grid(x0[j]+mid*dx[j],y0[j]+mid*dy[j]),km=diff(t)*km[j])
  })
  lengths_km <- c(km[-cross],unlist(lapply(pieces,"[[","km")))
  groups <- c(ids[-cross],unlist(lapply(pieces,"[[","id")))
  stopifnot(abs(sum(lengths_km)-sum(km))<1e-6)
  roads <- tapply(lengths_km,groups,sum)[a$region_id]
  a$road_density <- round(ifelse(is.na(roads),0,roads)/0.25,4)
  write.csv(a,file.path(p,"osm_layer.csv"),row.names=FALSE)
  stopifnot(all(active$region_id %in% a$region_id))
  a <- cbind(active,a[match(active$region_id,a$region_id),-1,drop=FALSE])
  fields <- c("commercial_poi","residential_buildings","residential_areas","school_poi",
              "metro_count","bus_count","road_density")
  # 零表示地图没有记录，不能证明实际为零。
  stats <- do.call(rbind,lapply(fields,function(field) {
    z <- a[[field]]
    data.frame(field,quantity=if(field=="road_density") sum(z)/4 else sum(z),
               nonzero=sum(z>0),rho=cor(z,a$ride_count,method="spearman"))
  }))
  sens <- do.call(rbind,lapply(c(1,.95,.9,.75),function(limit) {
    b <- a[a$coverage>=limit,]
    data.frame(limit,n=nrow(b),rho=cor(b$known_population/(.25*b$coverage),
                                         b$ride_count,method="spearman"))
  }))
  print(stats); print(sens)
  write.csv(stats,file.path(p,"osm_summary.csv"),row.names=FALSE)
  write.csv(sens,file.path(p,"coverage_sensitivity.csv"),row.names=FALSE)
  write.csv(a,file.path(p,"pilot_environment_500.csv"),row.names=FALSE,na="")
})
