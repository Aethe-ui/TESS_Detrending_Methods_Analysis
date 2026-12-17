source("config.R")
source("R/lib/detrend_r2.R")
reg <- r2_registry(config$windows_days,config$degrees)
t <- seq(0,10,by=.01)
y <- 1+.01*sin(t*6)
fit <- function(p,v=y,z=t,m=rep(FALSE,length(z)),s=rep(1,length(z)))
  fit_trend_r2(z,v,s,m,p)
sg <- reg[1,]
poly <- reg[7,]
for(i in 1:10) {
  p <- reg[i,]
  if(i<=5) {
    k <- floor(p$window_days*50)
    reference <- signal::sgolayfilt(y,p=2,n=2*k+1)
    inside <- (1+k):(length(t)-k)
    err <- max(abs(fit(p)$trend[inside]-reference[inside]))
    print(err)
    stopifnot(err<1e-9)
  }
  z <- t[-(300:350)] + sin(t[-(300:350)])*.001
  m <- seq_along(z)%%11==0
  s <- 1+(z>5)
  v <- s+z*.01+if(i==6)0 else z*z*.001
  a <- fit(p,v,z,m,s)
  b <- fit(p,replace(v,m,1e6),z,m,s)
  stopifnot(identical(a,b),max(abs(a$trend-v),na.rm=TRUE)<1e-8,
            sum(is.finite(a$trend))>.98*length(z),length(a$trend)==length(z),
            max(abs(fit(p,0*y+1)$trend-1))<1e-8,
            fit(p,-y)$status=="unsupported",
            fit(p,m=rep(TRUE,length(t)))$status=="unsupported")
}
for(p in list(transform(sg,window_days=0),transform(sg,order=3),transform(poly,degree=7)))
  stopifnot(inherits(try(fit(p),silent=TRUE),"try-error"))
x <- load_baseline()
png("plots/P06.png",width=1400,height=1200)
par(mfrow=c(5,2),mar=c(3,4,2,1))
for(i in as.vector(rbind(1:5,6:10))) {
  f <- fit(reg[i,],x$sap_norm,x$time,x$real_transit,x$segment)
  stopifnot(any(is.finite(f$trend)),all(f$trend>0,na.rm=TRUE))
  reg$valid[i] <- sum(is.finite(f$trend))
  plot(x$time,x$sap_norm,pch=16,cex=.2,col="grey70",xlab="",ylab="SAP",
       main=if(i<=5)paste("Local quadratic SG",reg$window_days[i],"d") else paste("Polynomial degree",reg$degree[i]))
  for(j in 1:2) {
    k <- x$segment==j
    lines(x$time[k],f$trend[k],col="blue")
  }
}
dev.off()
print(reg)
write.csv(reg,"results/P06_registry.csv",row.names=FALSE)
sessionInfo()
