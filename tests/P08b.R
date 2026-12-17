source("R/lib/metrics.R")
d <- c(.003,0,-.004,-.001)
mask <- c(FALSE,TRUE,FALSE,FALSE)
seg <- c(1,1,2,2)
ramp <- c(FALSE,FALSE,TRUE,FALSE)
t0 <- cbind(a=rep(2,4),b=rep(1,4))
t1 <- t0*(1+d)
t1[2,] <- 1e6
check <- function() score_B(t1,t0,d,mask,seg,ramp)
z <- check()
stopifnot(all(z$rmse<1e-14),all(z$mae<1e-14),all(z$coverage==1),
          all(z$direct_rmse[z$method_id=="a"]>.9),all(z$n==c(3,3,2,2,1,1)))
t1[3,"b"] <- 1
t0[4,"a"] <- 0
z <- check()
stopifnot(all(z$n[1:2]==2),abs(z$mae[2]-.002)<1e-14,abs(z$rmse[2]-.004/sqrt(2))<1e-14)
t0[,1] <- NA_real_
z <- check()
stopifnot(all(is.na(z$rmse)),all(z$status=="no_common_support"))
d[1] <- NA_real_
stopifnot(inherits(try(check(),silent=TRUE),"try-error"))
t <- (0:89)/720
y <- rep(c(.99,1,1.01),each=30)
e <- rep(FALSE,90)
b <- rep(1,90)
z <- residual_noise(t,y,e,b,.03)
stopifnot(z$n_hours==3,abs(z$noise-.014826)<1e-12,abs(z$noise_1h-z$noise)<1e-12,
          abs(z$snr-.03/.014826)<1e-12)
b[16:90] <- 2
e[31:37] <- TRUE
stopifnot(residual_noise(t,y,e,b)$n_hours==1,
          is.na(residual_noise(t,rep(1,90),e,b,.03)$snr),
          time_fit(function() stop("fake failure"))$result$status=="failed",
          time_fit(identity,1)$elapsed_seconds>=0)
a <- readRDS("data/experiment_B_inputs.rds")$scenarios$ramp
z <- score_B(a$y1,a$y0,a$d,a$fit_mask,a$segment,a$segment==2 & a$time<min(a$time[a$segment==2])+.3)
stopifnot(z$n[1]==17212,all(z$rmse<1e-14))
print(z)
cat("PASS fixture only. No fitted method performance.\n")
