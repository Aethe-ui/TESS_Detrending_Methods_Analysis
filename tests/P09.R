out <- commandArgs(trailingOnly=TRUE)[1]
fits <- read.csv(file.path(out,"fits.csv"))
cases <- read.csv(file.path(out,"pilot_cases.csv"))
scores <- read.csv(file.path(out,"diagnostic_only.csv"))
m <- read.csv("results/trial_manifest.csv")
real <- subset(cases,trial_id!="synthetic_ramp")
stopifnot(nrow(fits)==152,nrow(scores)==490,all(real$observing_block %in% c(99,131)),
          all(real$trial_id %in% m$trial_id[m$pilot_tuning_only]),nrow(real)==3,
          all(table(fits$method_id)==19),length(unique(scores$case_id))==17,
          all(fits$status %in% c("ok","partial")),all(fits$coverage>0))
a <- subset(fits,case_id %in% cases$trial_id)
cost <- aggregate(elapsed~method_id+core,a,mean)
cost$projected_fit_minutes <- cost$elapsed*420*5/60
print(cost)
print(aggregate(projected_fit_minutes~core,cost,sum))
print(sum(cost$projected_fit_minutes))
print(with(fits,table(method_id,status)))
print(with(scores,table(experiment,group,status)))
cat("PASS manifest, reservation and smoke checks\n")
