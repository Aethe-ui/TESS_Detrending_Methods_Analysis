r2_registry <- function(windows,degrees) {
  rbind(data.frame(method_id="sg",window_days=windows,degree=NA_integer_),
        data.frame(method_id="polynomial",window_days=NA_real_,degree=degrees))
}

# Quadratic least squares on actual times. Block-local coordinates
# keep cumulative sums stable. Evaluate at u for each target.
sg_quadratic <- function(t,x,y,w) {
  out <- rep(NA_real_,length(t))
  h <- w/2
  eps <- 8*.Machine$double.eps*max(1,abs(t))
  for (ii in split(seq_along(t),floor((t-min(t))/h))) {
    v <- t[ii]
    j <- which(x>=min(v)-h-eps & x<=max(v)+h+eps)
    if(length(j)<5) next
    a <- x[j]
    origin <- mean(range(v))
    z <- (a-origin)/h
    u <- (v-origin)/h
    l <- findInterval(v-h-eps,a,left.open=TRUE)
    r <- findInterval(v+h+eps,a)
    sums <- function(q) {
      cum <- c(0,cumsum(q))
      cum[r+1L]-cum[l+1L]
    }
    n <- r-l
    b <- sums(z)
    c2 <- sums(z*z)
    d <- sums(z*z*z)
    e <- sums(z*z*z*z)
    # Symmetric adjugate of 3x3 quadratic normal matrix.
    A <- c2*e-d*d
    B <- c2*d-b*e
    C <- b*d-c2*c2
    D <- n*e-c2*c2
    E <- b*c2-n*d
    F <- n*c2-b*b
    det <- n*A+b*B+c2*C
    keep <- n>=5 & det>1e-10*n^3 & v>=a[pmin(l+1L,length(a))] & v<=a[pmax(r,1L)]
    pred <- ((A+u*B+u*u*C)*sums(y[j])+(B+u*D+u*u*E)*sums(y[j]*z)+
             (C+u*E+u*u*F)*sums(y[j]*z*z))/det
    out[ii[keep]] <- pred[keep]
  }
  out
}

fit_trend_r2 <- function(time,flux,segment,fit_mask,params) {
  n <- length(time)
  method <- params$method_id
  stopifnot(n>0,length(flux)==n,length(segment)==n,length(fit_mask)==n,
            is.logical(fit_mask),!anyNA(fit_mask),!anyNA(segment),
            all(is.finite(time)),all(diff(time)>0),all(is.finite(flux[!fit_mask])),
            length(method)==1,method %in% c("sg","polynomial"))
  if(method=="sg") {
    w <- params$window_days
    stopifnot(length(w)==1,is.numeric(w),is.finite(w),w>0,
              is.null(params$order)||identical(as.numeric(params$order),2))
  } else {
    degree <- params$degree
    stopifnot(length(degree)==1,is.numeric(degree),degree %in% c(1,2,3,5,8))
  }
  trend <- rep(NA_real_,n)
  diagnostics <- list()
  for(s in unique(segment)) {
    i <- which(segment==s)
    j <- i[!fit_mask[i]]
    x <- time[j]
    y <- flux[j]
    t <- time[i]
    info <- list(n_fit=length(j),warnings=character())
    z <- rep(NA_real_,length(i))
    if(method=="sg") {
      info$window_days <- w
      info$order <- 2L
      info$nominal_samples <- 2*floor(w/(2*median(diff(t)))+1e-8)+1
      if(length(j)>=5) z <- sg_quadratic(t,x,y,w)
      else info$error <- "fewer than five fit samples"
    } else {
      info$degree <- degree
      if(length(j)>degree) {
        u <- (t-mean(range(x)))/(diff(range(x))/2)
        X <- outer(u,0:degree,"^")
        fit <- lm.fit(X[!fit_mask[i],,drop=FALSE],y)
        if(fit$rank==degree+1) {
          z <- drop(X%*%fit$coefficients)
          z[abs(u)>1+1e-10] <- NA_real_
        } else info$error <- "rank deficient"
      } else info$error <- "insufficient support for degree"
    }
    info$nonpositive <- sum(z<=0,na.rm=TRUE)
    z[!is.finite(z)|z<=0] <- NA_real_
    info$unsupported <- sum(is.na(z))
    trend[i] <- z
    diagnostics[[as.character(s)]] <- info
  }
  status <- if(all(is.na(trend))) "unsupported" else if(anyNA(trend)) "partial" else "ok"
  list(trend=trend,status=status,diagnostics=diagnostics)
}
