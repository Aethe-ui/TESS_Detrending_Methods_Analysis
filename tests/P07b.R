source("config.R")
source("R/lib/bins.R")
source("R/lib/detrend_gp.R")
library(ggplot2)
t <- (0:719)/720
time <- c(t,t+3)
s <- rep(1:2,each=720)
m <- rep(FALSE,1440)
m[31:45] <- TRUE
m[61:67] <- TRUE
m[76:83] <- TRUE
b <- bin_30(time,s,s,m)
stopifnot(nrow(b)==96,identical(b$bin_id,rep(1:48,2)),b$n[3]==0,is.na(b$flux[3]),
          b$n[5]==8,b$flux[5]==1,b$n[6]==7,is.na(b$flux[6]))
x <- load_baseline()
cases <- readRDS("data/experiment_B_inputs.rds")$scenarios
rows <- plots <- list()
for(w in config$windows_days) {
  p <- list(window_days=w)
  run <- function(y) fit_trend_gp(time,y,s,m,p)
  const <- run(s)
  stopifnot(all(abs(const$trend-s)<1e-10,na.rm=TRUE),all(is.na(const$trend[31:45])),
            all(is.na(const$trend[c(1,720,721,1440)])),length(const$trend)==length(time),
            all(is.na(run(-s)$trend)))
  y <- 1-.003*time/4
  a <- run(y)
  z <- y
  z[m] <- 1e8
  stopifnot(identical(a$trend,run(z)$trend),mean(is.finite(a$trend))>.85,
            identical(a$trend[s==1],run(y+as.numeric(s==2))$trend[s==1]),
            max(abs(a$trend-y),na.rm=TRUE)<.0005)
  for(id in c("SAP","linear","slow_small")) {
    flux <- if(id=="SAP") x$sap_norm else cases[[id]]$y1
    elapsed <- system.time(fit <- fit_trend_gp(x$time,flux,x$segment,x$real_transit,p))[["elapsed"]]
    stopifnot(length(fit$trend)==nrow(x),mean(is.finite(fit$trend))>.8)
    rows[[length(rows)+1]] <- data.frame(method_id="gp",window_days=w,input=id,elapsed=elapsed,
        coverage=mean(is.finite(fit$trend)),status=fit$status,
        diagnostics=paste(capture.output(dput(fit$diagnostics)),collapse=" "))
    if(id=="SAP") plots[[length(plots)+1]] <- data.frame(time=x$time,trend=fit$trend,w=w,segment=x$segment)
  }
}
out <- do.call(rbind,rows)
write.csv(out,"results/P07b_smoke.csv",row.names=FALSE)
write.csv(data.frame(method_id="gp",window_days=config$windows_days),"results/registry_gp.csv",row.names=FALSE)
p <- ggplot(do.call(rbind,plots),aes(time,trend,group=segment))+
  geom_line(colour="#005566",na.rm=TRUE)+facet_grid(w~.)+theme_minimal()+
  labs(title="GP smoke test | SAP trends by kernel length (days)",x="Time (BTJD)",y="Trend")
ggsave("plots/P07b.png",plot=p,width=10,height=8,dpi=150)
print(out[1:6])
