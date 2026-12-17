# Proposal only. No fits, scores, injected flux or parameter selection.
source("config.R")
source("R/lib/bins.R")
stopifnot(grepl("PASS",readLines("checkpoints/C9.md",n=1)))
x <- load_baseline()
t <- x$time
m <- readr::read_csv("results/trial_manifest.csv",show_col_types=FALSE)
stopifnot(all(m$split=="unassigned"),nrow(m)==420)
# Block 99 + 67 yield 6 each for 3/6h and 3 for 1.5h.
# Blocks 53 and 285 supply three more short cases across both segments.
m$split <- ifelse(m$observing_block%in%c(53,67,99,131,285),"tune","test")
m$split_group <- paste0("block_",m$observing_block)
stopifnot(!anyDuplicated(m$trial_id),all(m$split[m$pilot_tuning_only]=="tune"),
          all(m$split[m$region=="ramp"]=="test"),
          all(m$split[m$observing_block==120]=="test"))
a <- which(m$split=="tune")
b <- which(m$split=="test")
distances <- abs(outer(m$centre[a],m$centre[b],"-"))
widths <- outer(m$duration_hours[a],m$duration_hours[b],"+")/24
print(c(min_clearance_days=min(distances-1.5*widths),
        overlap_pairs=sum(distances<=1.5*widths),
        shared_blocks=length(intersect(m$observing_block[a],m$observing_block[b]))))
stopifnot(all(distances>1.5*widths),!length(intersect(m$observing_block[a],m$observing_block[b])))
# Support geometry only, using unit values instead of light curves.
seg <- x$segment
block <- 1+c(0,cumsum(diff(t)>median(diff(t))*config$gap_multiplier))
v <- bin_30(t,rep(1,length(t)),seg,x$real_transit)
bin_ok <- rep(FALSE,length(t))
for(s in unique(seg)) {
  g <- subset(v,segment==s)
  for(j in split(which(g$n>=8),cumsum(g$n<8)[g$n>=8])) {
    if(length(j)>1) bin_ok <- bin_ok | (seg==s & t>=min(g$time[j]) & t<=max(g$time[j]))
  }
}
support <- function(i,valid) {
  z <- (t-m$centre[i])*24/m$duration_hours[i]
  u <- z[valid & !x$real_transit & block==m$observing_block[i] & abs(z)<=1.5]
  sum(u< -.5)>=5 && sum(u>.5)>=5 && sum(abs(u)<=.5)>=10
}
m$native_possible <- vapply(seq_len(nrow(m)),support,logical(1),valid=TRUE)
m$binned_possible <- vapply(seq_len(nrow(m)),support,logical(1),valid=bin_ok)
stopifnot(all(m$native_possible))
summ <- aggregate(cbind(n=rep(1L,nrow(m)),native=m$native_possible,binned=m$binned_possible),
                  m[c("region","duration_hours","depth","split")],sum)
stopifnot(all(summ$n[summ$split=="tune"]==6),length(a)==96,length(b)==324)
print(aggregate(cbind(n,native,binned)~region+duration_hours+split,summ,sum))
print(table(m$split,m$observing_block))
dir.create("results/P10a",showWarnings=FALSE)
readr::write_csv(m,"results/P10a/proposed_split_manifest.csv")
readr::write_csv(summ,"results/P10a/proposed_counts.csv")
