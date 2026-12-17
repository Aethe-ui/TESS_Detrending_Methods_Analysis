# Exact updates for timestamp-based local windows only.
# Source R/lib/registry.R first. Baseline cache is immutable and in memory.
build_cache <- function(time,sap,segment,fit_mask,registry) {
  stopifnot(all(is.finite(sap)),all(sap>0))
  cache <- list(time=time,sap=sap,segment=segment,fit_mask=fit_mask,windows=list())
  rows <- which(registry$method_id %in% c("median","biweight"))
  for(i in rows) {
    p <- as.list(registry[i,])
    w <- p$window_days
    key <- paste(p$method_id,w)
    z <- fit_trend(time,sap,segment,fit_mask,p)
    stopifnot(z$status=="ok")
    cache$windows[[key]] <- z
  }
  cache
}

fit_A <- function(time,flux,segment,fit_mask,params,cache) {
  method <- params$method_id
  if(!method %in% c("median","biweight") || !all(is.finite(flux)) || any(flux<=0))
    return(fit_trend(time,flux,segment,fit_mask,params))
  stopifnot(identical(time,cache$time),identical(segment,cache$segment),
            identical(fit_mask,cache$fit_mask),length(flux)==length(time))
  w <- params$window_days
  result <- cache$windows[[paste(method,w)]]
  stopifnot(!is.null(result))
  changed <- which(flux!=cache$sap & !fit_mask)
  fun <- if(method=="median") median else biweight_location
  for(s in unique(segment[changed])) {
    j <- which(segment==s & !fit_mask)
    x <- time[j]
    y <- flux[j]
    i <- which(segment==s)
    first <- findInterval(time[i]-w/2,x,left.open=TRUE)+1L
    last <- findInterval(time[i]+w/2,x)
    # Count changed input samples inside the exact original interval.
    total <- c(0L,cumsum(flux[j]!=cache$sap[j]))
    use <- which(total[last+1L]>total[first])
    result$trend[i[use]] <- vapply(use,function(h) fun(y[first[h]:last[h]]),numeric(1))
  }
  result
}
