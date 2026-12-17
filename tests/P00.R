library(tidyverse)
library(zoo)
x <- load_baseline()
raw <- read.csv(config$raw)
dt <- diff(x$time)
print(table(x$segment))
print(c(rows=nrow(x), masks=sum(x$real_transit),
        transits=length(unique(x$transit_id[x$real_transit])),
        cadence_minutes=median(dt)*1440, largest_gap_days=max(dt),
        median_sap=median(x$sap_norm), median_pdc=median(x$pdc_norm)))
fields <- c("time","sap_flux","sap_flux_err","pdcsap_flux","pdcsap_flux_err","quality")
stopifnot(nrow(raw)==18278L, nrow(x)==18278L, all(is.finite(as.matrix(raw[fields]))),
          all(raw$quality==0), all(abs(raw$time-x$time)<1e-9),
          all(abs(x$sap_norm-raw$sap_flux/median(raw$sap_flux))<1e-10),
          all(abs(x$pdc_norm-raw$pdcsap_flux/median(raw$pdcsap_flux))<1e-10),
          identical(as.integer(table(x$segment)),c(9410L,8868L)),
          sum(x$real_transit)==1066L, length(unique(x$transit_id[x$real_transit]))==8L,
          abs(median(dt)*1440-2)<.01, abs(max(dt)-1.134725)<1e-6)
phase <- (x$time-config$epoch_btjd+config$period_days/2) %% config$period_days-config$period_days/2
stopifnot(all(x$real_transit==(abs(phase)*24<=config$mask_hours/2)))
print(sessionInfo())
