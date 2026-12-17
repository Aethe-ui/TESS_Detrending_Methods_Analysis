source("config.R")
source("R/lib/drifts.R")
same <- function(x,y) stopifnot(max(abs(x-y))<1e-13)
same(generate_linear_drift(1:3),c(0,-.0015,-.003))
same(generate_ramp_drift(c(0,1,1.3),c(1,2,2)),c(0,-.004,-.004/exp(1)))
for(i in 1:3) {
  a <- config$sines$amplitude[i]
  p <- config$sines$period_days[i]
  same(generate_sine_drift((0:4)*p/4,a,p),a*c(0,1,0,-1,0))
}
stopifnot(inherits(try(generate_linear_drift(c(1,1)),silent=TRUE),"try-error"),
          inherits(try(generate_ramp_drift(1:3,rep(1,3)),silent=TRUE),"try-error"),
          inherits(try(generate_sine_drift(1:3,.1,0),silent=TRUE),"try-error"))
d <- readRDS("data/known_drifts.rds")
x <- load_baseline()
s <- read.csv("results/drift_summary.csv")
stopifnot(identical(d[1:4],as.data.frame(x[names(d)[1:4]])),all(is.finite(as.matrix(d))),
          all(1+d[5:9]>0),all(d$ramp[d$segment==1]==0),
          all(abs(s$actual_min-s$theoretical_min)<1e-7),
          all(abs(s$actual_max-s$theoretical_max)<1e-7),
          all(abs(s$actual_range-s$theoretical_range)<2e-7))
cat("PASS analytical values, invalid inputs, row alignment, finite positive factors, extrema and ranges\n")
