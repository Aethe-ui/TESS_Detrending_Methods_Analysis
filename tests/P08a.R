source("config.R")
source("R/lib/depth.R")
t <- seq(-.2,.2,length.out=401)
signal <- function(d) 1+.01*t-d*pmin(1,pmax(0,(.5-abs(t)/.125)/.15))
fit <- function(y,truth=.005,mask=t>2) score_depth(t,y,rep(1,length(t)),mask,0,3,truth)
stopifnot(abs(fit(signal(.005))$estimate-.005)<1e-12,
          abs(fit(signal(0))$estimate)<1e-12,
          fit(signal(-.001))$estimate<0,
          abs(fit(signal(.007))$signed_error-40)<1e-8,
          !fit(signal(.007))$success,fit(signal(.006))$success,
          fit(signal(.005),truth=0)$status=="invalid_truth",
          fit(signal(.005)*NA)$status=="no_support",
          fit(signal(.005),mask=t<0)$status=="insufficient_baseline",
          fit(signal(.005),mask=abs(t)<.07)$status=="insufficient_in_transit",
          fit(signal(.005)-2)$status=="invalid_baseline",
          identical(fit(signal(.005),mask=t==0),fit(replace(signal(.005),t==0,100),mask=t==0)))
x <- load_baseline()
m <- read.csv("results/trial_manifest.csv")
block <- read.csv("results/P01/results/light_curve_regions.csv")$observing_block
# Synthetic unity baseline only. No benchmark flux evaluation.
for(i in seq_len(nrow(m))) {
  z <- abs(x$time-m$centre[i])*24/m$duration_hours[i]
  fake <- 1-m$depth[i]*pmax(0,pmin(1,(.5-z)/config$ingress_fraction))
  ans <- score_depth(x$time,fake,block,x$real_transit,m$centre[i],m$duration_hours[i],m$depth[i])
  stopifnot(ans$status=="ok",ans$absolute_error<1e-7)
}
for(centre in read.csv("results/transit_timings.csv")$predicted_center) {
  ans <- score_depth(x$time,rep(1,nrow(x)),x$segment,rep(FALSE,nrow(x)),centre,config$duration_hours)
  stopifnot(ans$status=="ok",abs(ans$estimate)<1e-10,is.na(ans$success))
}
print("420 A fixtures and 8 C fixtures passed")
sessionInfo()
