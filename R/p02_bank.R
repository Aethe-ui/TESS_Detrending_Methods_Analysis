source("config.R")
stopifnot(grepl("PASS",readLines("checkpoints/C1.md",n=1)))
original <- normalizePath("R/02_signal_generation.R")
sandbox <- tempfile()
dir.create(sandbox)
dir.create(file.path(sandbox,"data"))
dir.create(file.path(sandbox,"results"))
stopifnot(file.copy(config$baseline,file.path(sandbox,config$baseline)))
replay_transits <- function() {
  wd <- setwd(sandbox)
  on.exit(setwd(wd))
  source(original,local=TRUE)
  stopifnot(nrow(transit_tests)==12,all(transit_tests$passed))
  environment(generate_transit) <- baseenv()
  generate_transit
}
generate_transit <- replay_transits()
x <- load_baseline()
t <- x$time
raw <- x$sap_norm
pool <- read_csv("results/P01/candidates.csv",show_col_types=FALSE) |>
  filter(supported,ramp_days==config$ramp_days)
draw <- function() {
  set.seed(config$seed)
  pool |> group_by(region,duration_hours) |> group_modify(function(d,k) {
    if(k$region=="noisy") {
      ids <- c(sample(which(d$observing_block==131),6),
               sample(which(d$observing_block==153),9))
    } else if(k$region=="quiet" && k$duration_hours==6) {
      ids <- c(sample(which(d$observing_block==99),4),
               sample(which(d$observing_block!=99),11))
    } else ids <- sample.int(nrow(d),config$repeats)
    d[ids,] |> mutate(repetition=row_number())
  }) |> ungroup() |> rename(centre=center) |>
    mutate(location_group=sprintf("row%05d",row_id),split="unassigned",
           pilot_tuning_only=observing_block%in%c(99,131)) |>
    crossing(depth=config$depths) |> arrange(region,duration_hours,depth,repetition) |>
    mutate(trial_id=sprintf("A%04d",row_number()),.before=1)
}
m <- draw()
stopifnot(identical(m,draw()),nrow(m)==config$approved_trials,
          !anyDuplicated(m$trial_id),!anyDuplicated(m[c("region","duration_hours","depth","centre")]),
          all(count(m,region,duration_hours,depth)$n==config$repeats),
          !any(m$region=="noisy"&m$duration_hours%in%config$excluded_noisy_hours))
cad <- median(diff(t))
g <- which(diff(t)>config$gap_multiplier*cad)
block <- 1+c(0,cumsum(diff(t)>config$gap_multiplier*cad))
ramp <- min(t[x$segment==2])+c(0,config$ramp_days)
Fleft <- c(t[g],t[x$real_transit]-cad/2)
Fright <- c(t[g+1],t[x$real_transit]+cad/2)
validate <- function(z) {
  D <- z$duration_hours/24
  a <- z$centre-D/2
  b <- z$centre+D/2
  sep <- min(pmax(Fleft-b,a-Fright))
  noisy <- config$noisy_btjd
  stopifnot(z$centre==t[z$row_id],block[z$row_id]==z$observing_block,
    z$segment==x$segment[z$row_id],a>=min(t),b<=max(t),sep>0,
    switch(z$region,quiet=sep>=1.5*D && (b<ramp[1]||a>ramp[2]) && (b<noisy[1]||a>noisy[2]),
      ramp=a>=ramp[1] && b<=ramp[2],noisy=a>=noisy[1] && b<=noisy[2]))
  for(shift in c(cad*.37,0)) {
    dip <- generate_transit(t,z$centre+shift,z$depth,z$duration_hours,config$ingress_fraction)
    flux <- raw*(1-dip)
    outside <- abs(t-z$centre-shift)>D/2+1e-10
    err <- max(abs(1-flux/raw-dip))
    stopifnot(abs(max(dip)-z$depth)<1e-12,err<1e-12,all(flux[outside]==raw[outside]),
              all(dip[x$real_transit]==0),all(is.finite(flux)),all(flux>0))
  }
  list(flux=flux,peak=max(dip),error=err)
}
v <- lapply(seq_len(nrow(m)),function(i)validate(m[i,]))
flux <- do.call(cbind,lapply(v,"[[","flux"))
colnames(flux) <- m$trial_id
bank <- list(row_id=x$row_id,time=t,sap_norm=raw,real_transit=x$real_transit,flux=flux)
saveRDS(bank,"data/injections.rds",compress=FALSE)
stopifnot(identical(bank,readRDS("data/injections.rds")))
sha <- function(f) digest::digest(file=f,algo="sha256")
m$input_hash <- sha(config$baseline)
m$config_hash <- sha("config.R")
write_csv(m,"results/trial_manifest.csv")
write_csv(tibble(trial_id=m$trial_id,requested=m$depth,sampled=sapply(v,"[[","peak"),
                 error=sapply(v,"[[","error")),"results/P02_validation.csv")
print(count(m,region,duration_hours,observing_block),n=Inf)
png("plots/P02.png",width=1200,height=1050)
par(mfrow=c(3,1),mar=c(4,4,2,1))
for(r in config$regions) {
  i <- which(m$region==r & m$duration_hours==1.5 & m$depth==.006)[1]
  sel <- abs(t-m$centre[i])<.12
  plot(t[sel],raw[sel],pch=16,col=ifelse(x$real_transit[sel],"red","grey35"),
       ylim=range(raw[sel],flux[sel,i]),main=paste(r,m$trial_id[i]),xlab="BTJD",ylab="Normalized SAP")
  rect(t[g],-Inf,t[g+1],Inf,col="#77777755",border=NA)
  points(t[sel],flux[sel,i],col="blue",pch=1)
  abline(v=c(m$injection_start[i],m$injection_end[i]),lty=2)
  legend("bottomleft",c("Original","Injected","Masked","Gap"),col=c("grey35","blue","red","grey70"),pch=c(16,1,16,15),horiz=TRUE,bty="n")
}
dev.off()
sessionInfo()
