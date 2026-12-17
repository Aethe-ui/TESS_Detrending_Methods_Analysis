# A: block = continuous observing block. C: block = major segment.
# For paired comparisons mask both vectors to identical finite support.
score_depth <- function(time,cleaned,block,exclude,centre,duration_hours,truth=NULL) {
  n <- length(time)
  stopifnot(n>0,all(is.finite(time)),all(diff(time)>0),length(cleaned)==n,
            is.logical(exclude),length(exclude)==n,!anyNA(exclude),
            length(block)==n,!anyNA(block),length(centre)==1,is.finite(centre),
            length(duration_hours)==1,is.finite(duration_hours),duration_hours>0)
  out <- list(estimate=NA_real_,signed_error=NA_real_,absolute_error=NA_real_,
              success=NA,coverage=0,status="unsupported")
  fail <- function(reason) {out$status <- reason; out}
  if(!is.null(truth) && (length(truth)!=1 || !is.finite(truth) || truth<=0 || truth>=1))
    return(fail("invalid_truth"))
  z <- (time-centre)/(duration_hours/24)
  if(min(z)>0 || max(z)<0) return(fail("outside_range"))
  eligible <- abs(z)<=1.5 & block==block[which.min(abs(z))] & !exclude
  use <- eligible & is.finite(cleaned)
  if(!any(use)) return(fail("no_support"))
  out$coverage <- sum(use)/sum(eligible)
  u <- z[use]
  if(sum(u< -.5)<5 || sum(u>.5)<5) return(fail("insufficient_baseline"))
  if(sum(abs(u)<=.5)<10) return(fail("insufficient_in_transit"))
  shape <- pmin(1,pmax(0,(.5-abs(u))/.15))
  fit <- lm.fit(cbind(1,u,-shape),cleaned[use])
  if(fit$rank!=3) return(fail("rank_deficient"))
  b <- unname(fit$coefficients)
  if(!all(is.finite(b)) || b[1]<=0) return(fail("invalid_baseline"))
  out$estimate <- b[3]/b[1]
  if(!is.null(truth)) {
    out$signed_error <- 100*(out$estimate-truth)/truth
    out$absolute_error <- abs(out$signed_error)
    out$success <- out$absolute_error<=20+1e-10
  }
  out$status <- "ok"
  out
}
