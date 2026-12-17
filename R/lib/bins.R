# Closed-left bins anchored to the first sample in each segment.
bin_30 <- function(time,flux,segment,fit_mask) {
  n <- length(time)
  stopifnot(n>0,length(flux)==n,length(segment)==n,length(fit_mask)==n,
            all(is.finite(time)),all(diff(time)>0),!anyNA(segment),
            is.logical(fit_mask),!anyNA(fit_mask),all(is.finite(flux[!fit_mask])))
  do.call(rbind,lapply(unique(segment),function(s) {
    idx <- which(segment==s)
    origin <- time[idx[1]]
    bin <- floor((time[idx]-origin)*48+1e-10)+1L
    id <- seq_len(max(bin))
    use <- !fit_mask[idx]
    counts <- tabulate(bin[use],length(id))
    value <- rep(NA_real_,length(id))
    if(any(use)) {
      means <- tapply(flux[idx[use]],bin[use],mean)
      value[as.integer(names(means))] <- means
    }
    value[counts<8] <- NA_real_
    data.frame(time=origin+(id-.5)/48,flux=value,segment=s,bin_id=id,n=counts)
  }))
}
