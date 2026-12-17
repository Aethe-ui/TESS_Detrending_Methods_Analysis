# Requires source("R/lib/bins.R"). GP on fractional normalized flux.
gp_posterior <- function(x,y,ell,amplitude=.003,noise=.0003,jitter=1e-12) {
  K <- amplitude^2*exp(-.5*(outer(x,x,"-")/ell)^2)
  sigma <- K
  diag(sigma) <- diag(K)+noise^2+jitter
  R <- chol(sigma)
  mu <- mean(y)
  alpha <- backsolve(R,forwardsolve(t(R),y-mu))
  as.vector(mu+K%*%alpha)
}

fit_trend_gp <- function(time,flux,segment,fit_mask,params) {
  ell <- params$window_days
  stopifnot(is.numeric(ell),length(ell)==1,is.finite(ell),ell>0)
  bins <- bin_30(time,flux,segment,fit_mask)
  trend <- rep(NA_real_,length(time))
  diagnostics <- list()
  for(s in unique(segment)) {
    i <- which(segment==s)
    b <- bins[bins$segment==s,]
    ok <- is.finite(b$flux)
    info <- list(n_bins=nrow(b),n_fit=sum(ok),empty=sum(b$n==0),ell_days=ell,
                 amplitude=.003,noise=.0003,jitter=1e-12)
    if(sum(ok)<5) {
      info$error <- "fewer than five usable bins"
    } else {
      post <- tryCatch(gp_posterior(b$time[ok],b$flux[ok],ell),
                       error=function(e) {info$error <<- conditionMessage(e); NULL})
      if(!is.null(post)) {
        # Interpolate posterior means only between adjacent supported bins.
        good <- which(ok)
        post[post<=0 | !is.finite(post)] <- NA_real_
        info$invalid <- sum(is.na(post))
        if (sum(is.finite(post)) >= 2) trend[i] <- approx(b$time,replace(rep(NA_real_,nrow(b)),good,post),
                           xout=time[i],na.rm=FALSE,rule=1)$y
      }
    }
    info$unsupported <- sum(is.na(trend[i]))
    diagnostics[[as.character(s)]] <- info
  }
  list(trend=trend,status=if(all(is.na(trend))) "unsupported" else if(anyNA(trend)) "partial" else "ok",
       diagnostics=diagnostics)
}
