# Development diagnostics only. No access to performance-based selection.
source("R/lib/registry.R")
source("R/lib/paired_depth.R")
source("R/lib/metrics.R")
source("R/lib/drifts.R")
source("R/lib/config_B.R")
library(ggplot2)
library(digest)
stopifnot(stage=="pilot")
files <- c("main.R","R/run_experiments.R","config.R",list.files("R/lib",full.names=TRUE),
           config$baseline,"data/injections.rds","data/experiment_B_inputs.rds",
           "results/trial_manifest.csv","results/transit_timings.csv","results/method_registry.csv")
hashes <- data.frame(file=files,sha256=vapply(files,digest,character(1),algo="sha256",file=TRUE))
versions <- sapply(c("stats","Rssa","digest","ggplot2"),function(id) as.character(packageVersion(id)))
fingerprint <- digest(list(hashes,versions,R.version.string),algo="sha256")
out <- file.path("results","P09",fingerprint)
dir.create(out,recursive=TRUE,showWarnings=FALSE)
cat("Pilot",out,"\n")
write.csv(hashes,file.path(out,"hashes.csv"),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(out,"session.txt"))
x <- load_baseline()
bank <- readRDS("data/injections.rds")
trials <- read.csv("results/trial_manifest.csv")
b <- readRDS("data/experiment_B_inputs.rds")
centres <- read.csv("results/transit_timings.csv")$predicted_center
r <- method_registry(config)
stopifnot(identical(x$row_id,bank$row_id),identical(x$time,bank$time),
          identical(x$real_transit,bank$real_transit),identical(x$sap_norm,bank$sap_norm),
          identical(colnames(bank$flux),trials$trial_id),nrow(trials)==420,
          identical(b$policy,config_B),length(centres)==8,
          all(trials$config_hash==hashes["config.R","sha256"]),
          isTRUE(all.equal(r,read.csv("results/method_registry.csv"),check.attributes=FALSE)))
t <- x$time
n <- length(t)
seg <- x$segment
mask <- x$real_transit
block <- 1+c(0,cumsum(diff(t)>config$gap_multiplier*median(diff(t))))
ramp <- seg==2 & t<min(t[seg==2])+config$ramp_days
pick <- function(region_id,d,h) {
  use <- which(trials$region==region_id & trials$depth==d & trials$duration_hours==h & trials$pilot_tuning_only)
  stopifnot(length(use)>0)
  trials[use[1],]
}
a <- rbind(pick("quiet",.00075,6),pick("quiet",.0015,6),pick("noisy",.003,1.5))
stopifnot(all(a$observing_block %in% c(99,131)),all(a$split=="unassigned"))
inputs <- setNames(lapply(a$trial_id,function(id) bank$flux[,id]),a$trial_id)
rm(bank)
# Same timing grid, synthetic flux only. Never use actual ramp trial flux.
a <- a[c("trial_id","region","duration_hours","centre","depth","observing_block")]
mid <- min(t[seg==2])+.325
a <- rbind(a,data.frame(trial_id="synthetic_ramp",region="ramp",duration_hours=3,
                       centre=mid,depth=.006,observing_block=block[which.min(abs(t-mid))]))
inputs$synthetic_ramp <- (1+generate_ramp_drift(t,seg))*
  (1-.006*pmin(1,pmax(0,(.5-abs(t-mid)*8)/.15)))
write.csv(a,file.path(out,"pilot_cases.csv"),row.names=FALSE)
for(v in b$scenarios) stopifnot(identical(v$row_id,x$row_id),identical(v$time,t),
      identical(v$fit_mask,mask),identical(v$y0,x$pdc_norm),identical(v$segment,seg))
inputs <- c(inputs,list(B0=x$pdc_norm),lapply(b$scenarios,function(v) v$y1),list(C=x$sap_norm))
# Every setting in the subset shares the same input vectors.
fit_one <- function(id,p) {
  path <- file.path(out,paste(id,p$method_id,p$param_id,"rds",sep="."))
  flux <- inputs[[id]]
  fit_mask <- if(id=="C") rep(FALSE,n) else mask
  key <- digest(list(fingerprint,id,p,flux,fit_mask),algo="sha256")
  if(file.exists(path)) {
    z <- readRDS(path)
    stopifnot(identical(z$key,key),identical(z$checksum,digest(z$result,algo="sha256")))
    return(z$result)
  }
  stopifnot(length(flux)==n,all(is.finite(flux)),all(flux>0))
  timed <- time_fit(fit_trend,t,flux,seg,fit_mask,p)
  z <- timed$result
  if(z$status=="failed") z$trend <- rep(NA_real_,n)
  stopifnot(length(z$trend)==n,all(is.na(z$trend)|(is.finite(z$trend)&z$trend>0)))
  z$elapsed <- timed$elapsed_seconds
  tmp <- tempfile(tmpdir=out)
  saveRDS(list(key=key,result=z,checksum=digest(z,algo="sha256")),tmp)
  stopifnot(file.rename(tmp,path))
  z
}
fits <- list()
records <- list()
for(id in names(inputs)) {
  settings <- if(id %in% a$trial_id) c(1,3,5) else 3
  for(i in which(r$setting %in% settings)) {
    p <- as.list(r[i,])
    z <- fit_one(id,p)
    k <- paste(id,p$method_id,p$param_id,sep="_")
    fits[[k]] <- z$trend
    records[[k]] <- data.frame(case_id=id,r[i,],elapsed=z$elapsed,
         status=z$status,coverage=mean(is.finite(z$trend)),details=paste(capture.output(dput(z$diagnostics)),collapse=" "))
  }
  cat(id,"completed\n")
}
log <- do.call(rbind,records)
stopifnot(!anyDuplicated(log[c("case_id","method_id","param_id")]),nrow(log)==152)
write.csv(log,file.path(out,"fits.csv"),row.names=FALSE)
# Diagnostics by shared support. Primary analysis is outside this stage.
gather <- function(id,setting,group) {
  use <- log$case_id==id & log$setting==setting & (group=="eight"|log$core)
  mat <- do.call(cbind,fits[rownames(log)[use]])
  colnames(mat) <- log$method_id[use]
  mat
}
scores <- list()
for(group in c("core","eight")) {
  for(i in seq_len(nrow(a))) for(setting in c(1,3,5)) {
    case <- a[i,]
    id <- case$trial_id
    trend <- gather(id,setting,group)
    cleaned <- inputs[[id]]/trend
    cleaned[!is.finite(rowSums(cleaned)),] <- NA_real_
    for(method in colnames(cleaned)) {
      val <- score_depth(t,cleaned[,method],block,mask,case$centre,case$duration_hours,case$depth)
      scores[[length(scores)+1]] <- data.frame(experiment="A",case_id=id,group,setting,method,
                                              val,stringsAsFactors=FALSE)
    }
  }
  cclean <- x$sap_norm/gather("C",3,group)
  cclean[!is.finite(rowSums(cclean)),] <- NA_real_
  for(j in seq_along(centres)) for(method in colnames(cclean)) {
    pair <- paired_depth(t,cclean[,method],x$pdc_norm,seg,centres[j],config$duration_hours)
    scores[[length(scores)+1]] <- data.frame(experiment="C",case_id=paste0("C",j),group,setting=3,method,
                         pair$primary,reference=pair$reference$estimate)
  }
  for(id in names(b$scenarios)) {
    val <- score_B(gather(id,3,group),gather("B0",3,group),b$scenarios[[id]]$d,mask,seg,ramp)
    names(val)[1] <- "method"
    scores[[length(scores)+1]] <- data.frame(experiment="B",case_id=id,group,setting=3,val)
  }
}
scores <- dplyr::bind_rows(scores)
scores$area[is.na(scores$area)] <- "event"
stopifnot(nrow(scores)==490,!anyDuplicated(scores[c("experiment","case_id","group","setting","method","area")]))
write.csv(scores,file.path(out,"diagnostic_only.csv"),row.names=FALSE)
print(with(scores,table(experiment,group,status)))
# Constant unity reference, excluded from registry.
ref <- do.call(rbind,lapply(seq_len(nrow(a)),function(i)
  data.frame(case_id=a$trial_id[i],baseline="unity",score_depth(t,inputs[[a$trial_id[i]]],
            block,mask,a$centre[i],a$duration_hours[i],a$depth[i]))))
write.csv(ref,file.path(out,"unity_reference.csv"),row.names=FALSE)
views <- list()
for(id in c(a$trial_id,"linear","C")) {
  trend <- gather(id,3,"core")[,"median"]
  views[[id]] <- data.frame(id,time=t,segment=seg,trend,cleaned=inputs[[id]]/trend)
}
view <- tidyr::pivot_longer(do.call(rbind,views),c(trend,cleaned))
plot <- ggplot(view,aes(time,value,group=segment))+
  geom_line(linewidth=.2,colour="#125B76",na.rm=TRUE)+facet_grid(id~name,scales="free_y")+
  labs(title="Development diagnostics | One-day moving median",x="Time (BTJD)",y="Normalized flux")+
  theme_minimal()+theme(strip.text.y=element_text(angle=0))
ggsave(file.path(out,"diagnostics.png"),plot=plot,width=13,height=10,dpi=140)
cat("Verified",nrow(log),"fits and",nrow(scores),"diagnostic rows\n")
