source("code/R/data.R",encoding="UTF-8")
source("code/preprocessing/read_xiamen.R",encoding="UTF-8")
b <- read_xiamen()
o <- read_xiamen(observed=TRUE)
f <- read_xiamen(include_fence=TRUE)
s <- read.csv("data/processed/population_support.csv")
i <- match(b$data$region_id,s$region_id)
stopifnot(nrow(b$data)==499, !anyNA(b$data), sum(b$data$ride_count)==220675,
          identical(b$split,o$split),identical(f$split,b$split),
          identical(b$features,bike_features),identical(f$features,c(bike_features,"fence_count")),
          sum(f$data$fence_count)==10517,sum(b$data$residential_poi)==661,
          !anyNA(i),!anyDuplicated(s$region_id),length(i)==nrow(s))
s <- s[i,]
stopifnot(identical(b$report$population_coverage$region_id, b$data$region_id),
          identical(b$report$population_coverage$incomplete, is.na(o$data$population_density)))
stopifnot(all(tapply(b$split$split,s$block,function(x)length(unique(x)))==1))
z <- o$data$population_density
m <- is.na(z)
base <- median(z[b$split$split=="train"],na.rm=TRUE)
z[m] <- round(s$known_population[m]*4+(1-s$coverage[m])*base,2)
stopifnot(sum(m)==163,max(abs(z-b$data$population_density))<=0.011)
print(table(b$split$split))
cat("PASS: Xiamen v1\n")
