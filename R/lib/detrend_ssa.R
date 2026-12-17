# Source R/lib/bins.R before use.
ssa_registry <- function(windows) data.frame(method_id="ssa",window_days=windows)

ssa_recover <- function(y,L) {
  observed <- is.finite(y)
  stopifnot(length(y)>=2*L,sum(observed)>=2*L)
  filled <- y
  filled[!observed] <- mean(y[observed])
  # Only the trajectory matrix uses estimated missing entries.
  for(step in seq_len(60L)) {
    obj <- Rssa::ssa(filled,L=L,neig=1L,svd.method="eigen")
    smooth <- as.numeric(Rssa::reconstruct(obj,groups=list(1))[[1]])
    if(all(observed) || max(abs(smooth[!observed]-filled[!observed]))<=1e-7)
      return(list(trend=smooth,iterations=step))
    filled[!observed] <- smooth[!observed]
  }
  stop("rank-one reconstruction failed to converge in 60 steps")
}

fit_trend_ssa <- function(time,flux,segment,fit_mask,params) {
  w <- params$window_days
  stopifnot(length(w)==1,is.numeric(w),w %in% c(.25,.5,1,2,4))
  L <- as.integer(w*48)
  bins <- bin_30(time,flux,segment,fit_mask)
  trend <- rep(NA_real_,length(time))
  diagnostics <- list()
  for(s in unique(segment)) {
    i <- which(segment==s)
    b <- bins[bins$segment==s,]
    ok <- is.finite(b$flux)
    info <- list(window_days=w,L=L,n_bins=nrow(b),empty=sum(!ok),warnings=character())
    z <- tryCatch(ssa_recover(b$flux,L),error=function(e)e)
    if(inherits(z,"error")) {
      info$error <- conditionMessage(z)
    } else {
      info$iterations <- z$iterations
      # No predictions across missing bins or outside first/last centres.
      for(j in split(which(ok),cumsum(!ok)[ok])) {
        if(length(j)<2) next
        use <- i[time[i]>=min(b$time[j]) & time[i]<=max(b$time[j])]
        if(length(use)) trend[use] <- approx(b$time[j],z$trend[j],xout=time[use])$y
      }
    }
    info$nonpositive <- sum(trend[i]<=0,na.rm=TRUE)
    trend[i[!is.finite(trend[i])|trend[i]<=0]] <- NA_real_
    info$unsupported <- sum(is.na(trend[i]))
    diagnostics[[as.character(s)]] <- info
  }
  status <- if(all(is.na(trend))) "unsupported" else if(anyNA(trend)) "partial" else "ok"
  list(trend=trend,status=status,diagnostics=diagnostics)
}
