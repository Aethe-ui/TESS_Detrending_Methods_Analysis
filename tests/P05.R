source("config.R")
source("R/lib/detrend_r1.R")
library(ggplot2)
set.seed(config$seed)
registry <- r1_registry(config$windows_days)
write.csv(registry,"results/registry_r1.csv",row.names=FALSE)
x <- load_baseline()
b <- readRDS("data/experiment_B_inputs.rds")$scenarios$linear
st <- rep(1:2,each=301)
t <- c(seq(0,3,.01),seq(5,8,.01))
m <- rep(FALSE,length(t))
m[151] <- TRUE
stopifnot(biweight_location(c(1,1,1,1,100))==1)
rows <- list()
views <- list()
for(i in seq_len(nrow(registry))) {
  p <- as.list(registry[i,])
  run <- function(y,mask=m,time=t) fit_trend_r1(time,y,st,mask,p)
  const <- run(st)
  stopifnot(length(const$trend)==length(t),all(abs(const$trend-st)<1e-6))
  y <- 1+.001*t+.001*sin(2*pi*t)
  ti <- t+runif(length(t),0,.001)
  clean <- run(y,time=ti)
  changed <- y
  changed[m] <- 1e5
  stopifnot(identical(clean$trend,run(changed,time=ti)$trend),
            max(abs(clean$trend-y))<.005,
            identical(clean$trend[st==1],run(y+as.numeric(st==2),time=ti)$trend[st==1]),
            all(is.na(run(y,st==1)$trend[st==1])),
            all(is.na(run(-st)$trend)),
            all(is.na(run(y,t<1)$trend[t<1])),
            fit_trend_r1(1:4,1:4,rep(1,4),rep(FALSE,4),p)$status=="unsupported",
            inherits(try(fit_trend_r1(t,y,st,m,modifyList(p,list(window_days=-1))),silent=TRUE),"try-error"))
  spike <- run(changed,rep(FALSE,length(t)))
  cat(p$method_id,p$window_days,"unmasked outlier response",spike$trend[151],"\n")
  for (id in c("SAP","B_linear")) {
    flux <- if(id=="SAP") x$sap_norm else b$y1
    elapsed <- system.time(z <- fit_trend_r1(x$time,flux,x$segment,x$real_transit,p))[["elapsed"]]
    stopifnot(length(z$trend)==nrow(x),mean(is.finite(z$trend))>.95)
    rows[[length(rows)+1L]] <- data.frame(p,input=id,elapsed=elapsed,status=z$status,
       coverage=mean(is.finite(z$trend)),details=paste(capture.output(dput(z$diagnostics)),collapse=" "))
    if(p$window_days==1) views[[length(views)+1L]] <- data.frame(time=x$time,segment=x$segment,
        input=id,method=p$method_id,trend=z$trend)
  }
}
write.csv(do.call(rbind,rows),"results/P05_smoke.csv",row.names=FALSE)
g <- ggplot(do.call(rbind,views),aes(time,trend,group=segment))+
  geom_line(colour="#156080",linewidth=.35)+facet_grid(input~method,scales="free_y")+
  theme_minimal()+labs(x="Time (BTJD)",y="Estimated trend",title="One-day nominal settings | Smoke test")
ggsave("plots/P05_smoke.png",plot=g,width=12,height=6,dpi=140)
cat("PASS 20 settings across synthetic checks and 40 real-input runs\n")
