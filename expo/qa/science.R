# Run from the project root: Rscript --vanilla expo/qa/science.R
# No tuning or benchmark outputs are modified.
qa_data <- function() {
  tab <- function(p) read.csv(file.path("results",p),stringsAsFactors=FALSE)
  curve <- readRDS("data/preprocessed_light_curve.rds")
  stopifnot(nrow(curve)==18278,all(diff(curve$time)>0),
            all(table(curve$segment)==c(9410,8868)),sum(curve$real_transit)==1066)
  trials <- tab("split_manifest.csv")
  locks <- tab("locked_parameters.csv")
  a <- tab("A/common.csv")
  b <- tab("B/primary.csv")
  c0 <- tab("C/primary.csv")
  key <- function(d) paste(d$method_id,d$param_id)
  stopifnot(nrow(trials)==420,sum(trials$split=="test")==324,
            sum(trials$split=="tune"&trials$region=="quiet")==72,
            all(key(a)%in%key(locks)),all(key(b)%in%key(locks)),all(key(c0)%in%key(locks)),
            setequal(a$trial_id,trials$trial_id[trials$split=="test"]))
  truth <- trials$depth[match(a$trial_id,trials$trial_id)]
  a$loss <- abs(100*(a$estimate/truth-1))
  stopifnot(isTRUE(all.equal(a$loss,a$absolute_error,tolerance=1e-10)))
  summary <- tab("P12a/paired_overall.csv")
  for(i in seq_len(nrow(summary))) {
    k <- summary[i,]
    v <- subset(a,group==k$group & method_id==k$method_id & status=="ok")
    stopifnot(nrow(v)==if(k$group=="eight")316 else 324,
              abs(median(v$loss)-k$median_loss)<1e-9,
              sum(v$loss<=20+1e-10)==k$successes,k$planned==324,k$supported==nrow(v))
  }
  errors <- tab("P12b/B_errors.csv")
  events <- tab("P12b/C_events.csv")
  stopifnot(isTRUE(all.equal(errors,b[names(errors)])),isTRUE(all.equal(events,c0[names(events)])),
            max(abs(c0$estimate-c0$reference-c0$difference))<1e-12)
  overall <- subset(b,comparison=="eight" & area=="overall")
  stopifnot(nrow(overall)==40,all(overall$n==16780),all(overall$eligible==17212),
            all(sapply(split(overall,overall$case_id),function(d)
              d$method_id[which.min(d$rmse)]==if(d$case_id[1]=="fast_wave")"loess" else "sg")))
  cat("PASS source evidence: 18,278 rows, 420 injections, 324/316 shared A trials, 40 paired B scores and 112 paired C rows.\n")
  invisible(list(curve=curve,locks=locks,trials=trials,summary=summary,b=b,c=c0,a=a))
}
if (sys.nframe()==0L) qa_data()
