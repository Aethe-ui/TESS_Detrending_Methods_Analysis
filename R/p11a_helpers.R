# Segment-local fit wrapper, one case per atomic checkpoint.
sha_A <- function(obj) digest::digest(obj,algo="sha256")
read_case_A <- function(path,key) {
  obj <- readRDS(path)
  stopifnot(identical(obj$key,key),identical(obj$checksum,sha_A(obj$result)))
  obj$result
}
cache_case_A <- function(path,key,compute) {
  if(!file.exists(path)) {
    value <- compute()
    tmp <- tempfile(tmpdir=dirname(path))
    saveRDS(list(key=key,checksum=sha_A(value),result=value),tmp,compress=FALSE)
    stopifnot(file.rename(tmp,path))
  }
  read_case_A(path,key)
}

fit_case_A <- function(x,flux,registry,fit_function) {
  records <- vector("list",nrow(registry))
  trend <- matrix(NA_real_,nrow(x),nrow(registry))
  for (j in seq_len(nrow(registry))) {
    p <- as.list(registry[j,])
    z <- time_fit(fit_function,x$time,flux,x$segment,x$real_transit,p)
    res <- z$result
    if(res$status!="failed") {
      stopifnot(length(res$trend)==nrow(x),all(is.na(res$trend)|(is.finite(res$trend)&res$trend>0)))
      trend[,j] <- res$trend
    }
    records[[j]] <- data.frame(runtime_seconds=z$elapsed_seconds,fit_status=res$status,
      fit_coverage=mean(is.finite(trend[,j])),
      diagnostics=paste(capture.output(dput(res$diagnostics)),collapse=" "))
  }
  list(trend=trend,info=do.call(rbind,records))
}
score_case_A <- function(x,block,flux,case,registry,fit,locked) {
  cleaned <- flux/fit$trend
  exclude_noise <- x$real_transit | abs(x$time-case$centre)<=case$duration_hours/48
  metrics <- function(y,j) {
    v <- score_depth(x$time,y,block,x$real_transit,case$centre,case$duration_hours,case$depth)
    if(fit$info$fit_status[j]%in%c("failed","unsupported")) v$status <- fit$info$fit_status[j]
    data.frame(v,failure_reason=if(v$status=="ok") NA_character_ else v$status)
  }
  own <- do.call(rbind,lapply(seq_len(ncol(cleaned)),function(j) {
    y <- cleaned[,j]
    d <- metrics(y,j)
    noise <- residual_noise(x$time,y,exclude_noise,block,d$estimate)
    names(noise)[names(noise)=="status"] <- "noise_status"
    data.frame(d,noise)
  }))
  meta <- case[rep(1L,nrow(registry)),c("trial_id","region","duration_hours","depth","centre",
               "observing_block","split","location_group","input_hash","config_hash")]
  grid <- data.frame(experiment="A",case_id=meta$trial_id,meta,registry,fit$info,own,
                     locked=locked,truth=meta$depth,row.names=NULL)
  paired <- function(group) {
    idx <- which(locked & (group=="eight"|registry$core))
    y <- cleaned[,idx,drop=FALSE]
    y[!is.finite(rowSums(y)),] <- NA_real_
    data.frame(group=group,grid[idx,c("trial_id","method_id","param_id")],
        do.call(rbind,lapply(seq_along(idx),function(k) metrics(y[,k],idx[k]))),row.names=NULL)
  }
  list(grid=grid,paired=rbind(paired("core"),paired("eight")))
}

# Keep the exact reference predictions on the unaffected major segment.
# Recompute every bin and prediction on the changed segment for nonrolling fits.
make_fit_A <- function(x,registry) {
  rolling <- build_cache(x$time,x$sap_norm,x$segment,x$real_transit,registry)
  other <- which(!registry$method_id%in%c("median","biweight"))
  key <- function(p) paste(p$method_id,p$param_id)
  ref <- list()
  for(j in other) {
    p <- as.list(registry[j,])
    ref[[key(p)]] <- fit_trend(x$time,x$sap_norm,x$segment,x$real_transit,p)
  }
  function(time,flux,segment,fit_mask,params) {
    if(params$method_id%in%c("median","biweight"))
      return(fit_A(time,flux,segment,fit_mask,params,rolling))
    stopifnot(identical(time,x$time),identical(segment,x$segment),identical(fit_mask,x$real_transit))
    updated <- ref[[key(params)]]
    stopifnot(!is.null(updated))
    for(s in unique(segment[flux!=x$sap_norm])) {
      use <- segment==s
      part <- fit_trend(time[use],flux[use],segment[use],fit_mask[use],params)
      updated$trend[use] <- part$trend
      updated$diagnostics[[as.character(s)]] <- part$diagnostics[[as.character(s)]]
    }
    updated$status <- if(all(is.na(updated$trend))) "unsupported" else if(anyNA(updated$trend)) "partial" else "ok"
    updated
  }
}
