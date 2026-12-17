source("R/lib/paired_depth.R")
source("R/lib/metrics.R")
t <- (-180:180)/720
block <- rep(1,length(t))
shape <- pmax(0,pmin(1,(.5-abs(t)*8)/.15))
ref <- 1-.003*shape
obs <- 1-.002*shape
obs[140:150] <- NA_real_
ref[145] <- 10
z <- paired_depth(t,obs,ref,block,0,3)
stopifnot(z$primary$coverage==z$reference$coverage,
          abs(z$primary$estimate-.002)<1e-10,abs(z$reference$estimate-.003)<1e-10)
noise <- residual_noise(t,obs,shape>0,block,z$primary$estimate)
stopifnot(is.na(noise$snr))
cat("PASS C common-support paired template and noise integration\n")
