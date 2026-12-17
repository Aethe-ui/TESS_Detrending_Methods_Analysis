source("config.R")
source("R/lib/registry.R")
r <- method_registry(config)
stopifnot(nrow(r)==40,!anyDuplicated(r[c("method_id","param_id")]),
          all(table(r$method_id)==5),sum(r$core)==30)
t <- (0:6479)/720
m <- rep(FALSE,length(t))
m[500] <- TRUE
y <- rep(1,length(t))
y[m] <- 9
for(i in seq_len(nrow(r))) {
  z <- fit_trend(t,y,rep(1,length(t)),m,as.list(r[i,]))
  stopifnot(z$status %in% c("ok","partial"),length(z$trend)==length(t),
            mean(is.finite(z$trend))>.95,max(abs(z$trend-1),na.rm=TRUE)<1e-6)
}
write.csv(r,"results/method_registry.csv",row.names=FALSE)
cat("PASS 40 unique method-setting pairs, aligned positive synthetic predictions, masked spike\n")
