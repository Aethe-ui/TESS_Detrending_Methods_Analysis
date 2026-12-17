source("R/lib/bins.R")
source("R/lib/detrend_r1.R")
source("R/lib/detrend_r2.R")
source("R/lib/detrend_ssa.R")
source("R/lib/detrend_gp.R")

method_registry <- function(cfg) {
  w <- cfg$windows_days
  r <- rbind(transform(r1_registry(w),degree=NA_integer_),
             r2_registry(w,cfg$degrees),transform(ssa_registry(w),degree=NA_integer_),
             data.frame(method_id="gp",window_days=w,degree=NA_integer_))
  r$param_id <- ifelse(is.na(r$degree),paste0("w",r$window_days),paste0("d",r$degree))
  r$setting <- ifelse(is.na(r$degree),match(r$window_days,w),match(r$degree,cfg$degrees))
  r$core <- !r$method_id %in% c("ssa","gp")
  r$input_grid <- ifelse(r$core,"native","30min")
  r$kernel_days <- ifelse(r$method_id=="gp",r$window_days,NA_real_)
  r$embedding_bins <- ifelse(r$method_id=="ssa",round(48*r$window_days),NA_integer_)
  r$sg_order <- ifelse(r$method_id=="sg",2L,NA_integer_)
  r[order(r$setting,r$method_id),]
}

fit_trend <- function(time,flux,segment,fit_mask,params) {
  f <- switch(as.character(params$method_id),
    biweight=,median=,loess=,spline=fit_trend_r1,
    sg=,polynomial=fit_trend_r2,ssa=fit_trend_ssa,gp=fit_trend_gp,
    stop("Unknown method"))
  f(time,flux,segment,fit_mask,params)
}
