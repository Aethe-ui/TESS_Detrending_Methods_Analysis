source("config.R")
source("R/lib/bins.R")
source("R/lib/detrend_ssa.R")
x <- load_baseline()
reg <- ssa_registry(config$windows_days)
b <- with(x,bin_30(time,sap_norm,segment,real_transit))
stopifnot(all(is.na(b$flux)==(b$n<8)),sum(b$n)==sum(!x$real_transit))
print(table(b$segment,is.na(b$flux)))
fit <- function(y,p) fit_trend_ssa(x$time,y,x$segment,x$real_transit,p)
linear <- 1-.003*(x$time-min(x$time))/diff(range(x$time))
for(i in 1:5) {
  p <- reg[i,]
  constant <- fit(x$segment,p)
  stopifnot(max(abs(constant$trend-x$segment),na.rm=TRUE)<1e-9,
            identical(constant,fit(replace(x$segment,x$real_transit,1e5),p)))
  recovery <- fit(linear,p)
  reg$linear_rmse[i] <- sqrt(mean((recovery$trend-linear)^2,na.rm=TRUE))
  stopifnot(reg$linear_rmse[i]<.0003)
  reg$seconds[i] <- system.time(actual <- fit(x$sap_norm,p))[["elapsed"]]
  print(actual$diagnostics)
  stopifnot(length(actual$trend)==nrow(x),all(actual$trend>0,na.rm=TRUE),
            mean(is.finite(actual$trend))>.8)
  reg$valid[i] <- sum(is.finite(actual$trend))
}
print(reg)
write.csv(reg,"results/P07a_registry.csv",row.names=FALSE)
sessionInfo()
