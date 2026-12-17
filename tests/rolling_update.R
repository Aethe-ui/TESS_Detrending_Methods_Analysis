source("config.R")
source("R/lib/registry.R")
source("R/rolling_update.R")
x <- load_baseline()
r <- subset(method_registry(config),method_id %in% c("median","biweight"))
cache <- build_cache(x$time,x$sap_norm,x$segment,x$real_transit,r)
flux <- x$sap_norm
# Synthetic perturbations on both segments, including masked and edge samples.
flux[c(1:50,9010:9070,9410:9460,15000:15006,18278)] <- .992
for(i in seq_len(nrow(r))) {
  p <- as.list(r[i,])
  a <- fit_A(x$time,flux,x$segment,x$real_transit,p,cache)
  b <- fit_trend(x$time,flux,x$segment,x$real_transit,p)
  stopifnot(identical(a,b))
  cat(p$method_id,p$window_days,"PASS\n")
}
