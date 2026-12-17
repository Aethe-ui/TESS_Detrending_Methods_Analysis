# One column per method on the identical timestamp grid.
score_B <- function(T1,T0,d,fit_mask,segment,ramp_region) {
  T1 <- as.matrix(T1)
  T0 <- as.matrix(T0)
  n <- length(d)
  stopifnot(n>0,identical(dim(T1),dim(T0)),identical(dimnames(T1),dimnames(T0)),
            nrow(T1)==n,ncol(T1)>0,all(is.finite(d)),all(1+d>0),
            length(fit_mask)==n,length(segment)==n,length(ramp_region)==n,
            is.logical(fit_mask),is.logical(ramp_region),!anyNA(fit_mask),
            !anyNA(ramp_region),!anyNA(segment),all(segment[ramp_region]==2))
  ids <- colnames(T1)
  if(is.null(ids)) ids <- as.character(seq_len(ncol(T1)))
  stopifnot(!anyDuplicated(ids))
  valid <- is.finite(T1)&is.finite(T0)&T1>0&T0>0&is.finite(T1/T0)
  common <- rowSums(valid)==ncol(T1)
  sets <- list(overall=rep(TRUE,n),segment2=segment==2,ramp=ramp_region)
  do.call(rbind,lapply(names(sets),function(area) {
    eligible <- sets[[area]] & !fit_mask
    use <- common & eligible
    paired <- T1[use,,drop=FALSE]/T0[use,,drop=FALSE]-1-d[use]
    direct <- T1[use,,drop=FALSE]-1-d[use]
    average <- function(z) if(any(use)) colMeans(z) else rep(NA_real_,ncol(T1))
    data.frame(method_id=ids,area=area,eligible=sum(eligible),
               method_valid=colSums(valid[eligible,,drop=FALSE]),n=sum(use),
               coverage=if(any(eligible)) sum(use)/sum(eligible) else NA_real_,
               rmse=sqrt(average(paired^2)),mae=average(abs(paired)),
               direct_rmse=sqrt(average(direct^2)),direct_mae=average(abs(direct)),
               status=if(!any(eligible)) "empty_subset" else if(!any(use)) "no_common_support"
                      else if(sum(use)<sum(eligible)) "partial" else "ok")
  }))
}

residual_noise <- function(time,cleaned,exclude,block,depth=NA_real_,min_points=24L) {
  n <- length(time)
  stopifnot(n>0,all(is.finite(time)),all(diff(time)>0),is.logical(exclude),
            length(exclude)==n,length(block)==n,length(cleaned)==n,
            !anyNA(block),!anyNA(exclude),length(depth)==1,
            length(min_points)==1,min_points>=2,min_points==as.integer(min_points))
  use <- !exclude & is.finite(cleaned)
  bin <- floor((time-min(time))*24)
  # Reject hours split across multiple observing blocks.
  whole <- !(bin %in% unique(bin[which(diff(as.integer(factor(block)))!=0 & diff(bin)==0)]))
  hourly <- split(cleaned[use & whole],bin[use & whole])
  means <- vapply(hourly[lengths(hourly)>=min_points],mean,numeric(1))
  scatter <- function(x) if(length(x)>=2) mad(x,constant=1.4826) else NA_real_
  sigma <- scatter(cleaned[use]-1)
  list(noise=sigma,noise_1h=scatter(means-1),n_points=sum(use),n_hours=length(means),
       snr=if(is.finite(sigma)&&sigma>0&&is.finite(depth)) depth/sigma else NA_real_,
       status=if(!is.finite(sigma)) "insufficient_points" else if(sigma==0) "zero_scatter"
              else if(length(means)<2) "insufficient_hours" else "ok")
}

time_fit <- function(fit,...) {
  start <- proc.time()[["elapsed"]]
  result <- tryCatch(fit(...),error=function(e)
    list(status="failed",trend=NULL,diagnostics=list(reason=conditionMessage(e))))
  list(result=result,elapsed_seconds=proc.time()[["elapsed"]]-start)
}
