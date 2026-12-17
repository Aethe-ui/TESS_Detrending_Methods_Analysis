# Run from project root. Keep the original diagnostic exports isolated.
source("config.R")
light_curve <- load_baseline()
original <- normalizePath("R/02_region_gap_validation.R")
out <- "results/P01"
dir.create(out, recursive=TRUE, showWarnings=FALSE)
replay <- function() {
  wd <- setwd(out)
  on.exit(setwd(wd))
  pdf("original.pdf")
  on.exit(dev.off(), add=TRUE)
  source(original, local=.GlobalEnv)
}
replay()
x <- light_curve
t <- x$time
dt <- diff(t)
stopifnot(identical(x$segment == 2,x$major_segment == 2),
          all(x$observing_block == 1+c(0,cumsum(dt>config$gap_multiplier*median(dt)))),
          setequal(gap_table$left_index,which(dt>config$gap_multiplier*median(dt))),
          all(config$noisy_btjd==c(noisy_start,noisy_end)))
print(sapply(c(1.4,1.5,1.6),function(k)sum(dt>median(dt)*k)))
emit <- function(df,name) write_csv(df,file.path(out,paste0(name,".csv")))
emit(intervals_forbidden,"forbidden")
mask <- real_transit_intervals
inside <- function(i) t>=mask$interval_start[i] & t<=mask$interval_end[i]
stopifnot(all(Reduce("|",lapply(seq_len(nrow(mask)),inside))==x$real_transit))
# Proposal only: first of 3 successive 72-minute medians reaching
# 90% of the change from bin 0 to late first-day median (0.7-1 d).
bins <- x |> filter(!real_transit, time>=ramp_start,time<ramp_start+1) |>
  group_by(bin=floor((time-ramp_start)/.05)) |>
  summarise(flux=median(sap_norm),n=n())
emit(bins,"ramp_bins")
target <- bins$flux[1]+.9*(median(bins$flux[bins$bin>=14])-bins$flux[1])
good <- bins$bin[bins$flux>=target & bins$n>=18]
proposal <- min(good[(good+1)%in%good & (good+2)%in%good])*.05
print(c(target=target,proposed_days=proposal))
emit(tibble(ramp_start,ramp_end,proposed_end=ramp_start+proposal,noisy_start,noisy_end,gap_threshold),"boundaries")
png(file.path(out,"review.png"),width=1200,height=900)
par(mfrow=c(3,1),mar=c(4,4,2,1))
plot(t,x$sap_norm,pch=16,cex=.25,col=ifelse(x$real_transit,"red","grey40"),main="SAP • masked in red, gaps in grey, region boundaries in blue",xlab="BTJD",ylab="SAP")
abline(v=gap_table$gap_start,col="#55555544")
abline(v=c(ramp_start,ramp_end,noisy_start,noisy_end),col="blue")
plot((bins$bin+.5)*.05,bins$flux,type="b",xlab="Days since segment 2 began",ylab="Median SAP",main="Unmasked 72-minute bins • provisional (red) and proposed (blue)")
abline(h=target,lty=2)
abline(v=c(.3,proposal),col=c("red","blue"))
plot(t,x$sap_norm,xlim=config$noisy_btjd,pch=16,cex=.4,col=ifelse(x$real_transit,"red","grey40"),main="Noisy interval • shaded gaps",xlab="BTJD",ylab="SAP")
with(gap_table,rect(gap_start,-Inf,gap_end,Inf,col="#77777755",border=NA))
dev.off()
allowed <- function(a,b,l,r,buffer=0) {
  sep <- pmax(l-b,a-r)
  all(sep>0 & sep>=buffer)
}
stopifnot(!allowed(1,2,2,3),allowed(1,2,3,4,1),!allowed(1,2,3,4,1.1),
          !allowed(1.6,1.9,c(1,1.5),c(2,1.7)))
# Support sensitivity only. No P08 estimator locked.
scan_cell <- function(hours,region_name,end_days) {
  D <- hours/24
  re <- ramp_start+end_days
  a <- t-D/2
  b <- t+D/2
  ok <- switch(region_name,quiet=(b<ramp_start|a>re)&(b<noisy_start|a>noisy_end),
               ramp=a>=ramp_start & b<=re,noisy=a>=noisy_start & b<=noisy_end)
  j <- which(ok & a>=min(t) & b<=max(t))
  j <- j[vapply(j,function(i) allowed(a[i],b[i],intervals_forbidden$interval_start,
    intervals_forbidden$interval_end,if(region_name=="quiet")1.5*D else 0),logical(1))]
  # Precompute valid timestamps per continuous block for side counts.
  byblock <- split(t[!x$real_transit],x$observing_block[!x$real_transit])
  points <- function(i) {
    z <- byblock[[as.character(x$observing_block[i])]]
    diff(findInterval(c(t[i]-1.5*D,a[i],b[i],t[i]+1.5*D),z))
  }
  counts <- t(vapply(j,points,numeric(3)))
  tibble(center=t[j],row_id=j,duration_hours=hours,region=region_name,ramp_days=end_days,
         segment=x$segment[j],observing_block=x$observing_block[j],injection_start=a[j],
         injection_end=b[j],left=counts[,1],inside=counts[,2],right=counts[,3],
         supported=left>=5 & inside>=10 & right>=5)
}
grid <- expand_grid(hours=config$durations_hours,region_name=config$regions,end_days=unique(c(.3,proposal)))
bank <- pmap_dfr(grid,scan_cell)
emit(bank,"candidates")
summary1 <- grid |> rename(duration_hours=hours,region=region_name,ramp_days=end_days) |>
  left_join(bank |> group_by(duration_hours,region,ramp_days) |>
    summarise(n=n(),with_support=sum(supported),.groups="drop"),by=c("duration_hours","region","ramp_days")) |>
  replace_na(list(n=0,with_support=0))
emit(summary1,"feasibility")
print(summary1,n=Inf)
z <- subset(x,time>=noisy_start & time<=noisy_end)
print(max(sapply(split(z$time,z$observing_block),function(v)diff(range(v))))*24)
