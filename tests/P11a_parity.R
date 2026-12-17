source("config.R")
source("R/lib/registry.R")
source("R/lib/depth.R")
source("R/lib/metrics.R")
source("R/rolling_update.R")
source("R/p11a_helpers.R")
# Synthetic baseline on actual timestamps. No injections bank or performance metrics.
x <- load_baseline()
x$sap_norm <- 1+.003*sin(x$time)
r <- method_registry(config)
f <- make_fit_A(x,r)
for(s in 1:2) {
  y <- x$sap_norm
  k <- which(x$segment==s)[100:200]
  y[k] <- y[k]-.005
  for(j in 1:40) {
    p <- as.list(r[j,])
    if(s==2 && p$method_id%in%c("median","biweight")) next
    z <- f(x$time,y,x$segment,x$real_transit,p)
    exact <- fit_trend(x$time,y,x$segment,x$real_transit,p)
    cat(s,p$method_id,p$param_id,identical(z,exact),"\n")
    stopifnot(identical(z,exact))
  }
}
