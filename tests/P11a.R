source("config.R")
source("R/lib/registry.R")
source("R/lib/depth.R")
source("R/lib/metrics.R")
source("R/rolling_update.R")
source("R/p11a_helpers.R")
# Disposable artificial timing, no real data.
x <- data.frame(time=seq(0,19,by=1/720),real_transit=FALSE)
x$segment <- 1L+(x$time>=9.5)
x$sap_norm <- 1+.0001*sin(x$time)
d <- data.frame(trial_id="toy",region="quiet",duration_hours=3,depth=.003,
     centre=4,observing_block=1L,split="fixture",location_group="fixture",input_hash="toy",config_hash="toy")
y <- x$sap_norm*(1-d$depth*pmax(0,pmin(1,(.5-abs(x$time-d$centre)*8)/.15)))
r <- method_registry(config)
cache <- build_cache(x$time,x$sap_norm,x$segment,x$real_transit,r)
fn <- function(...) fit_A(...,cache=cache)
f <- tempfile()
a <- cache_case_A(f,"sample",function() fit_case_A(x,y,r,fn))
stopifnot(identical(a,cache_case_A(f,"sample",function() stop("unexpected recompute"))),
          inherits(try(read_case_A(f,"bad"),silent=TRUE),"try-error"))
s <- score_case_A(x,x$segment,y,d,r,a,r$setting==3)
print(table(s$grid$fit_status))
stopifnot(nrow(s$grid)==40,nrow(s$paired)==14,all(s$grid$status=="ok"),
          all(is.finite(s$paired$absolute_error)),all(s$paired$status=="ok"))
fail <- fit_case_A(x,y,r[1,,drop=FALSE],function(...) stop("intentional"))
stopifnot(fail$info$fit_status=="failed",all(is.na(fail$trend)))
a$trend[,r$method_id=="ssa"] <- NA_real_
a$info$fit_status[r$method_id=="ssa"] <- "failed"
s <- score_case_A(x,x$segment,y,d,r,a,r$setting==3)
stopifnot(sum(s$grid$status=="failed")==5,sum(s$paired$status=="ok")==6)
print("PASS fixtures")
