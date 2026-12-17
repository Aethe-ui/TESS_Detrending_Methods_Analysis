source("config.R")
source("R/lib/registry.R")
source("R/p11a_helpers.R")
stopifnot(grepl("PASS",readLines("checkpoints/C10.md",n=1)))
meta <- read.csv("results/split_manifest.csv")
m <- subset(meta,split=="test")
x <- load_baseline()
bank <- readRDS("data/injections.rds")
primary <- read.csv("results/A/primary.csv")
r <- method_registry(config)
hash <- unique(primary$run_hash)
stopifnot(length(hash)==1)
png("plots/P11a.png",width=1800,height=1350,res=145)
par(mfrow=c(3,2),mar=c(4,4,2,1))
traces <- list()
for(region in config$regions) {
  d <- m[which(m$region==region & m$duration_hours==1.5 & m$depth==.003)[1],]
  id <- d$trial_id
  f <- read_case_A(file.path("logs/run01/A",hash,paste0(id,".rds")),sha_A(list(hash,d)))
  pid <- primary$param_id[primary$trial_id==id & primary$method_id=="median"]
  j <- which(r$method_id=="median" & r$param_id==pid)
  stopifnot(length(j)==1)
  hours <- (x$time-d$centre)*24
  use <- abs(hours)<3.5
  y <- bank$flux[use,id]
  v <- f$trend[use,j]
  a <- hours[use]
  traces[[region]] <- data.frame(trial_id=id,region,method="median",param_id=pid,hours=a,
                                  injected=y,trend=v,cleaned=y/v)
  plot(a,y,cex=.5,pch=16,col="#797979",xlab="Hours from centre",ylab="Normalized SAP",
       main=paste(region,id,"| median",pid),ylim=range(y,v,na.rm=TRUE))
  points(a,v,pch=16,cex=.45,col="#E77621")
  plot(a,y/v,pch=16,cex=.55,col="#036A75",xlab="Hours from centre",
       ylab="Cleaned SAP",main="Cleaned signal and injected template")
  lines(a,1-.003*pmin(1,pmax(0,(.5-abs(a)/1.5)/.15)),col="#E77621",lwd=2)
}
dev.off()
write.csv(do.call(rbind,traces),"results/A/traces.csv",row.names=FALSE)
