source("R/lib/depth.R")
paired_depth <- function(time,cleaned,reference,segment,centre,duration_hours) {
  stopifnot(length(cleaned)==length(reference))
  lost <- !is.finite(cleaned)|!is.finite(reference)
  cleaned[lost] <- reference[lost] <- NA_real_
  score <- function(y) score_depth(time,y,segment,rep(FALSE,length(time)),centre,duration_hours)
  list(primary=score(cleaned),reference=score(reference))
}
