source("config.R")
source("R/lib/registry.R")
source("R/lib/depth.R")
sha <- function(p) digest::digest(file=p,algo="sha256")
splitfile <- "results/P10a/proposed_split_manifest.csv"
stopifnot(sha(splitfile)=="c61e9bdb47e68580aaa85c12bb50c79b45ff832fd639310eb591b586bf8cecaf")
if(!file.exists("results/split_manifest.csv")) stopifnot(file.copy(splitfile,"results/split_manifest.csv"))
stopifnot(sha("results/split_manifest.csv")==sha(splitfile))
a <- subset(read.csv(splitfile),split=="tune")
r <- method_registry(config)
x <- load_baseline()
bank <- readRDS("data/injections.rds")
stopifnot(nrow(a)==96,sum(a$region=="quiet")==72,all(a$config_hash==sha("config.R")),
 identical(x$time,bank$time),identical(x$real_transit,bank$real_transit),
 identical(x$row_id,bank$row_id),all(a$trial_id %in% colnames(bank$flux)),nrow(r)==40)
flux <- bank$flux[,a$trial_id]
rm(bank)
files <- c("R/tune.R","config.R",list.files("R/lib",pattern="\\.R$",full.names=TRUE),splitfile,"data/injections.rds",config$baseline)
hash <- data.frame(file=files,sha256=vapply(files,sha,""))
key <- digest::digest(list(hash,R.version.string,packageVersion("Rssa")),algo="sha256")
out <- file.path("logs/run01/tuning",key)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
write.csv(hash,file.path(out,"inputs.csv"),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(out,"session.txt"))
t <- x$time
block <- 1+c(0,cumsum(diff(t)>config$gap_multiplier*median(diff(t))))
set.seed(config$seed)
job <- function(i){
 d <- a[i,]
 p <- file.path(out,paste0(d$trial_id,".rds"))
 if(file.exists(p)) return(readRDS(p))
 y <- flux[,i]
 stopifnot(all(is.finite(y)),all(y>0),block[d$row_id]==d$observing_block)
 rows <- lapply(seq_len(nrow(r)),function(j){
  start <- proc.time()[3]
  f <- tryCatch(fit_trend(t,y,x$segment,x$real_transit,r[j,]),error=function(e)list(trend=rep(NA_real_,length(t)),status=conditionMessage(e)))
  elapsed <- unname(proc.time()[3]-start)
  stopifnot(length(f$trend)==length(t),all(is.na(f$trend)|(is.finite(f$trend)&f$trend>0)))
  s <- score_depth(t,y/f$trend,block,x$real_transit,d$centre,d$duration_hours,d$depth)
  data.frame(trial_id=d$trial_id,region=d$region,depth=d$depth,duration_hours=d$duration_hours,r[j,],as.data.frame(s),fit_status=f$status,elapsed=elapsed,run_hash=key)
 })
 z <- do.call(rbind,rows)
 saveRDS(z,paste0(p,".tmp"))
 stopifnot(file.rename(paste0(p,".tmp"),p))
 cat(d$trial_id,"complete\n")
 z
}
parts <- parallel::mclapply(seq_len(nrow(a)),job,mc.cores=4,mc.preschedule=FALSE)
stopifnot(all(vapply(parts,is.data.frame,logical(1))))
v <- do.call(rbind,parts)
stopifnot(nrow(v)==3840,!anyDuplicated(v[c("trial_id","method_id","param_id")]),setequal(v$trial_id,a$trial_id))
write.csv(v,"results/tuning_results.csv",row.names=FALSE)
summary_grid <- do.call(rbind,lapply(seq_len(nrow(r)),function(j){
 q <- subset(v,region=="quiet"&method_id==r$method_id[j]&param_id==r$param_id[j])
 stopifnot(nrow(q)==72)
 n <- sum(q$status=="ok"&is.finite(q$absolute_error))
 data.frame(r[j,],supported=n,loss=if(n==72)mean(q$absolute_error) else NA_real_,success_rate=if(n==72)mean(q$success) else NA_real_)
}))
write.csv(summary_grid,"results/tuning_summary.csv",row.names=FALSE)
eligible <- subset(summary_grid,supported==72)
eligible <- eligible[order(eligible$method_id,eligible$loss,-eligible$success_rate,eligible$setting),]
locked <- eligible[!duplicated(eligible$method_id),names(r)]
stopifnot(nrow(locked)==8)
write.csv(locked,"results/locked_parameters.csv",row.names=FALSE)
print(locked)
