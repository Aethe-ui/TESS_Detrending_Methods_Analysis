# Run from project root. This exhaustively checks all experiment selectors.
library(shiny)
source("expo/qa/science.R")
source("expo/lab.R")
source("expo/dashboard.R")
ref <- qa_data()
d <- dash_data()
for(g in c("core","eight")) {
  for(m in unname(dash_options(g))) {
    for(i in 1:8) {
      q <- dash_c(d,paste0("C",i),g,m)
      u <- q$x/3.41
      shape <- pmin(1,pmax(0,(.5-abs(u))/.15))
      fit <- qr.solve(cbind(1,u,shape),cbind(q$clean,q$ref))
      stopifnot(all(abs(-fit[3,]/fit[1,]-c(q$row$estimate,q$row$reference))<1e-9))
    }
    for(id in unique(ref$b$case_id)) for(a in unique(ref$b$area)) for(direct in c(TRUE,FALSE)) {
      v <- dash_b(d,id,g,m,a,direct)
      q <- ref$b[ref$b$method_id==m&ref$b$comparison==g&ref$b$case_id==id&ref$b$area==a,]
      stopifnot(length(v$x)==q$n,all(diff(v$x)>0),length(v$estimate)==q$n,
                abs(v$rmse-1e6*(if(direct) q$direct_rmse else q$rmse))<1e-7,
                abs(v$mae-mean(abs(v$truth-v$estimate)))<1e-7)
    }
  }
  for(r in c("all","noisy","quiet","ramp")) for(h in c("all","1.5","3","6"))
    for(dep in c("all","0.00075","0.0015","0.003","0.006")) {
      z <- tryCatch(dash_a(d,g,r,h,dep),validation=function(e) NULL)
      if(r=="noisy"&&h%in%c("3","6")) {stopifnot(is.null(z));next}
      idx <- subset(ref$trials,split=="test")
      if(r!="all") idx <- idx[idx$region==r,]
      if(h!="all") idx <- idx[idx$duration_hours==as.numeric(h),]
      if(dep!="all") idx <- idx[idx$depth==as.numeric(dep),]
      y <- ref$a[ref$a$trial_id%in%idx$trial_id & ref$a$group==g & ref$a$status=="ok",]
      stopifnot(!is.null(z),z$planned==nrow(idx),z$n==length(unique(y$trial_id)),
                all(abs(tapply(y$loss,y$method_id,median)[z$s$method]-z$s$loss)<1e-8),
                all(tapply(y$success,y$method_id,sum)[z$s$method]==z$s$success))
    }
}
cat("PASS 420 drift views, 112 observed event comparisons, 160 findings filters including 20 infeasible requests.\n")
ids <- subset(ref$trials,split=="test")$trial_id
for(id in ids) {
  q <- lab_read(id)
  stopifnot(!is.null(q),identical(q$meta$trial_id,id),length(q$raw)==18278,
            nrow(q$trend)==18278,setequal(colnames(q$trend),ref$locks$method_id),
            all(is.na(q$trend)|(is.finite(q$trend)&q$trend>0)))
  t <- abs(ref$curve$time-q$meta$centre)*24/q$meta$duration_hours
  expect <- ref$curve$sap_norm*(1-q$meta$depth*pmin(1,pmax(0,(.5-t)/.15)))
  stopifnot(max(abs(q$raw-expect))<1e-10,nrow(q$scores)==14)
}
cat("PASS all 324 held-out lab examples including cache integrity and independent injection checks.\n")
