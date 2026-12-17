source("config.R")
source("R/lib/registry.R")
source("R/lib/metrics.R")
source("R/lib/paired_depth.R")
source("R/lib/config_B.R")
set.seed(config$seed)
stopifnot(grepl("PASS",readLines("checkpoints/C10.md",n=1)))
sha <- function(p) digest::digest(file=p,algo="sha256")
stopifnot(sha("results/locked_parameters.csv")=="001a378346f35413bfe3c5d46d6a700234a109444680db8af3b2feb4ed8e1c9f")
files <- c("config.R",list.files("R/lib",full.names=TRUE),"R/p11b.R",config$baseline,
           "data/experiment_B_inputs.rds","results/transit_timings.csv","results/locked_parameters.csv")
hashes <- vapply(files,sha,character(1))
run <- digest::digest(list(hashes,R.version.string,packageVersion("Rssa")),algo="sha256")
dir <- file.path("logs/agent2/P11b",run)
dir.create(dir,recursive=TRUE,showWarnings=FALSE)
write.csv(data.frame(path=files,sha256=hashes),file.path(dir,"hashes.csv"),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(dir,"session.txt"))
cat("run",run,"\n")
x <- load_baseline()
b <- readRDS("data/experiment_B_inputs.rds")
r <- method_registry(config)
lock <- read.csv("results/locked_parameters.csv")
stopifnot(identical(b$policy,config_B),nrow(lock)==8,nrow(r)==40)
for(v in b$scenarios) stopifnot(identical(v$row_id,x$row_id),identical(v$time,x$time),
  identical(v$fit_mask,x$real_transit),identical(v$y0,x$pdc_norm),identical(v$segment,x$segment))
inputs <- c(list(B0=x$pdc_norm),lapply(b$scenarios,function(v)v$y1),list(C=x$sap_norm))
getfit <- function(id,p) {
  path <- file.path(dir,paste(id,p$method_id,p$param_id,"rds",sep="."))
  key <- digest::digest(list(run,id,p),algo="sha256")
  if(file.exists(path)) {
    z <- readRDS(path)
    stopifnot(identical(key,z$key),identical(z$checksum,digest::digest(z$fit,algo="sha256")))
    return(z$fit)
  }
  mask <- if(id=="C") rep(FALSE,nrow(x)) else x$real_transit
  flux <- inputs[[id]]
  fit <- time_fit(fit_trend,x$time,flux,x$segment,mask,p)
  if(fit$result$status=="failed") fit$result$trend <- rep(NA_real_,nrow(x))
  v <- fit$result$trend
  stopifnot(length(v)==nrow(x),all(is.na(v)|(is.finite(v)&v>0)))
  tmp <- tempfile(tmpdir=dir)
  saveRDS(list(key=key,fit=fit,checksum=digest::digest(fit,algo="sha256")),tmp)
  stopifnot(file.rename(tmp,path))
  fit
}
job <- function(i) {
  p <- as.list(r[i,])
  do.call(rbind,lapply(names(inputs),function(id) {
    z <- getfit(id,p)
    data.frame(case_id=id,r[i,],run=run,elapsed=z$elapsed_seconds,
               fit_status=z$result$status,valid=sum(is.finite(z$result$trend)),
               diagnostics=paste(capture.output(dput(z$result$diagnostics)),collapse=" "))
  }))
}
parts <- parallel::mclapply(seq_len(nrow(r)),job,mc.cores=2,mc.preschedule=FALSE)
stopifnot(all(vapply(parts,is.data.frame,logical(1))))
fits <- do.call(rbind,parts)
stopifnot(nrow(fits)==280,!anyDuplicated(fits[c("case_id","method_id","param_id")]))
write.csv(fits,file.path(dir,"fits.csv"),row.names=FALSE)
print(table(fits$method_id,fits$fit_status))
