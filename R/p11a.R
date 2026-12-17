# Execute only once split and selection have passed independent audit.
stopifnot(file.exists("checkpoints/C10.md"),
          grepl("PASS",readLines("checkpoints/C10.md",n=1)))
source("config.R")
source("R/lib/registry.R")
source("R/lib/depth.R")
source("R/lib/metrics.R")
source("R/rolling_update.R")
source("R/p11a_helpers.R")
set.seed(config$seed)
sha <- function(p) digest::digest(file=p,algo="sha256")
splitfile <- "results/split_manifest.csv"
stopifnot(sha(splitfile)=="c61e9bdb47e68580aaa85c12bb50c79b45ff832fd639310eb591b586bf8cecaf")
r <- method_registry(config)
lock <- read.csv("results/locked_parameters.csv")
idx <- match(lock$method_id,r$method_id)
locked <- paste(r$method_id,r$param_id)%in%paste(lock$method_id,lock$param_id)
stopifnot(nrow(lock)==8,!anyDuplicated(lock$method_id),sum(locked)==8,
          setequal(lock$method_id,r$method_id),nrow(r)==40,
          isTRUE(all.equal(r[locked,],lock[match(r$method_id[locked],lock$method_id),names(r)],check.attributes=FALSE)))
files <- c("config.R","R/rolling_update.R","R/p11a.R","R/p11a_helpers.R",
           list.files("R/lib",pattern="\\.R$",full.names=TRUE),config$baseline,
           "data/injections.rds",splitfile,"results/locked_parameters.csv","results/method_registry.csv")
hashes <- data.frame(file=files,sha256=vapply(files,sha,""))
fingerprint <- sha_A(list(hashes,R.version.string,packageVersion("Rssa")))
out <- file.path("logs/run01/A",fingerprint)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
dir.create("results/A",recursive=TRUE,showWarnings=FALSE)
write.csv(hashes,file.path(out,"inputs.csv"),row.names=FALSE)
cat("Run",fingerprint,"\n")
x <- load_baseline()
bank <- readRDS("data/injections.rds")
m <- subset(read.csv(splitfile),split=="test")
stopifnot(identical(x$row_id,bank$row_id),identical(x$time,bank$time),
          identical(x$real_transit,bank$real_transit),identical(x$sap_norm,bank$sap_norm),
          !anyDuplicated(m$trial_id),all(m$trial_id%in%colnames(bank$flux)),
          all(m$input_hash==sha(config$baseline)),all(m$config_hash==sha("config.R")),
          nrow(m)==324,!any(m$pilot_tuning_only))
block <- 1+c(0,cumsum(diff(x$time)>config$gap_multiplier*median(diff(x$time))))
cache_time <- system.time(fit <- make_fit_A(x,r))
print(cache_time)
job <- function(i) {
  d <- m[i,]
  path <- file.path(out,paste0(d$trial_id,".rds"))
  key <- sha_A(list(fingerprint,d))
  y <- bank$flux[,d$trial_id]
  stopifnot(all(is.finite(y)),all(y>0),block[d$row_id]==d$observing_block)
  z <- cache_case_A(path,key,function() {
    result <- fit_case_A(x,y,r,fit)
    scores <- score_case_A(x,block,y,d,r,result,locked)
    list(trend=result$trend,grid=scores$grid,paired=scores$paired)
  })
  z[c("grid","paired")]
}
parts <- vector("list",nrow(m))
for(start in seq(1L,nrow(m),by=24L)) {
  ids <- start:min(start+23L,nrow(m))
  parts[ids] <- parallel::mclapply(ids,job,mc.cores=3,mc.preschedule=TRUE,mc.set.seed=FALSE)
  stopifnot(all(vapply(parts[ids],function(z) identical(names(z),c("grid","paired")),logical(1))))
  cat(format(Sys.time()),max(ids),"completed\n")
}
grid <- do.call(rbind,lapply(parts,"[[","grid"))
paired <- do.call(rbind,lapply(parts,"[[","paired"))
grid$run_hash <- paired$run_hash <- fingerprint
stopifnot(nrow(grid)==12960,sum(grid$locked)==2592,nrow(paired)==4536,
          !anyDuplicated(grid[c("trial_id","method_id","param_id")]),
          !anyDuplicated(paired[c("trial_id","group","method_id")]),
          setequal(grid$trial_id,m$trial_id),all(vapply(files,sha,"")==hashes$sha256))
for(id in unique(r$method_id)) {
  q <- subset(grid,method_id==id & (status!="ok"|fit_status!="ok"))
  readr::write_csv(q,file.path(out,paste0(id,"_exceptions.csv")))
}
readr::write_csv(grid,"results/A/runs.csv")
readr::write_csv(subset(grid,locked),"results/A/primary.csv")
readr::write_csv(paired,"results/A/common.csv")
readr::write_csv(subset(grid,!locked),"results/A/sensitivity.csv")
print(with(grid,table(method_id,status)))
print(with(paired,table(group,status)))
capture.output(sessionInfo(),file=file.path(out,"session.txt"))
