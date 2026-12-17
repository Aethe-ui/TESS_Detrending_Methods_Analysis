# Segment-local unweighted methods. See checkpoints/P05.md for support rules.
r1_registry <- function(windows) {
  expand.grid(method_id=c("biweight","median","loess","spline"),
              window_days=windows,stringsAsFactors=FALSE)
}

biweight_location <- function(y) {
  m <- median(y)
  delta <- y-m
  scale <- median(abs(delta))
  if (scale==0) return(m)
  u <- delta/(6*scale)
  w <- pmax(0,1-u^2)^2
  m+sum(delta*w)/sum(w)
}

fit_trend_r1 <- function(time, flux, segment, fit_mask, params) {
  w <- params$window_days
  method <- params$method_id
  n <- length(time)
  stopifnot(n>0, length(flux)==n, length(segment)==n, length(fit_mask)==n,
            is.logical(fit_mask), !anyNA(fit_mask), !anyNA(segment),
            all(is.finite(time)), all(diff(time)>0), all(is.finite(flux[!fit_mask])),
            is.numeric(w),length(w)==1,is.finite(w),w>0,length(method)==1,
            method %in% c("median","biweight","loess","spline"))
  trend <- rep(NA_real_,n)
  diagnostics <- list()
  for (s in unique(segment)) {
    i <- which(segment==s)
    j <- i[!fit_mask[i]]
    x <- time[j]
    y <- flux[j]
    t <- time[i]
    k <- length(x)
    info <- list(n_fit=k,window_days=w,warnings=character())
    z <- tryCatch(withCallingHandlers({
      if (k<5) stop("fewer than five fit samples")
      inside <- t>=min(x) & t<=max(x)
      pred <- rep(NA_real_,length(i))
      if (method %in% c("median","biweight")) {
        first <- findInterval(t-w/2,x,left.open=TRUE)+1L
        last <- findInterval(t+w/2,x)
        use <- which(inside & last-first+1>=5)
        fun <- if(method=="median") median else biweight_location
        pred[use] <- vapply(use,function(h) fun(y[first[h]:last[h]]),numeric(1))
      } else if (method=="loess") {
        info$span <- min(1,max(5/k,w/diff(range(x))))
        fit <- stats::loess(y~x,span=info$span,degree=1,
                           control=loess.control(surface="interpolate",statistics="approximate",trace.hat="approximate"))
        pred[inside] <- predict(fit,newdata=data.frame(x=t[inside]))
      } else {
        info$target_df <- min(k-1,max(3,1+diff(range(x))/w))
        fit <- stats::smooth.spline(x,y,df=info$target_df)
        info$actual_df <- fit$df
        info$spar <- fit$spar
        pred[inside] <- predict(fit,t[inside])$y
      }
      pred
    },warning=function(e) {
      info$warnings <<- c(info$warnings,conditionMessage(e))
      invokeRestart("muffleWarning")
    }),error=function(e) {
      info$error <<- conditionMessage(e)
      rep(NA_real_,length(i))
    })
    info$nonpositive <- sum(z<=0,na.rm=TRUE)
    z[!is.finite(z)|z<=0] <- NA_real_
    info$unsupported <- sum(is.na(z))
    trend[i] <- z
    diagnostics[[as.character(s)]] <- info
  }
  status <- if(all(is.na(trend))) "unsupported" else if(anyNA(trend)) "partial" else "ok"
  list(trend=trend,status=status,diagnostics=diagnostics)
}
