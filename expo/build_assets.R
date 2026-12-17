# Maintainer-only export from the original verified fit caches.
library(shiny)
source("expo/lab.R")
lab_data <- local({
  obj <- NULL
  function() {
    if(is.null(obj)) {
      m <- subset(read.csv("results/split_manifest.csv"),split=="test")
      x <- readRDS("data/preprocessed_light_curve.rds")
      bank <- readRDS("data/injections.rds")
      r <- read.csv("results/method_registry.csv")
      lock <- read.csv("results/locked_parameters.csv")
      chk <- read.csv("results/A/common.csv")
      run <- unique(chk$run_hash)
      stopifnot(length(run)==1,nrow(m)==324,identical(x$time,bank$time),
                identical(x$real_transit,bank$real_transit),identical(x$sap_norm,bank$sap_norm),
                all(m$trial_id%in%colnames(bank$flux)),nrow(r)==40,nrow(lock)==8)
      obj <<- list(m=m,x=x,bank=bank,r=r,lock=lock,chk=chk,run=run)
    }
    obj
  }
})
lab_read <- function(id) {
  d <- lab_data()
  stopifnot(id%in%d$m$trial_id)
  path <- file.path("logs/run01/A",d$run,paste0(id,".rds"))
  if(!file.exists(path)) return(NULL)
  fit <- readRDS(path)
  if(!identical(digest::digest(fit$result,algo="sha256"),fit$checksum)) return(NULL)
  g <- fit$result$grid
  j <- match(names(lab_names),g$method_id[g$locked])
  jj <- which(g$locked)[j]
  stopifnot(all(g$trial_id==id),all(g$method_id==d$r$method_id),all(g$param_id==d$r$param_id),
            all(g$param_id[jj]==d$lock$param_id[match(names(lab_names),d$lock$method_id)]))
  z <- fit$result$trend[,jj,drop=FALSE]
  colnames(z) <- names(lab_names)
  list(meta=d$m[d$m$trial_id==id,],x=d$x,raw=d$bank$flux[,id],trend=z,
       scores=d$chk[d$chk$trial_id==id,],diag=setNames(g$diagnostics[jj],names(lab_names)))
}
dash_data <- local({
  data <- NULL
  function() {
    if(!is.null(data)) return(data)
    csv <- function(f) read.csv(paste0("results/",f,".csv"),stringsAsFactors=FALSE)
    a <- csv("A/common")
    m <- csv("split_manifest")
    i <- match(a$trial_id,m$trial_id)
    stopifnot(all(m$split[i]=="test"),!anyDuplicated(a[c("group","method_id","trial_id")]))
    a <- cbind(a,m[i,c("region","duration_hours","depth")])
    tim <- subset(csv("P12b/runtime_locked"),source=="A cached updates")
    b <- csv("P12b/B_errors")
    ev <- csv("P12b/C_events")
    x <- readRDS("data/preprocessed_light_curve.rds")
    d <- readRDS("data/known_drifts.rds")
    stopifnot(identical(d$time,x$time),identical(d$real_transit,x$real_transit))
    lock <- csv("locked_parameters")
    key <- unique(csv("B/primary")$run)
    stopifnot(length(key)==1)
    bank <- new.env(parent=emptyenv())
    getmat <- function(id) {
      if(exists(id,bank,inherits=FALSE)) return(bank[[id]])
      paths <- file.path("logs/agent2/P11b",key,paste(id,lock$method_id,lock$param_id,"rds",sep="."))
      if(!all(file.exists(paths))) return(NULL)
      mat <- vapply(paths,function(f) {
        z <- readRDS(f)
        stopifnot(identical(z$checksum,digest::digest(z$fit,algo="sha256")))
        z$fit$result$trend
      },numeric(nrow(x)))
      colnames(mat) <- lock$method_id
      bank[[id]] <- mat
      mat
    }
    data <<- list(a=a,b=b,c=ev,x=x,d=d,mat=getmat,
        timing=setNames(tim$median_seconds,tim$method_id),pairs=csv("P12a/paired_differences"),
        grid=csv("P12a/grid_sensitivity"))
    data
  }
})

dir.create("expo/assets",recursive=TRUE,showWarnings=FALSE)
d <- lab_data()
examples <- setNames(lapply(d$m$trial_id,function(id) {
  z <- lab_read(id)
  stopifnot(!is.null(z))
  i <- if(id=="A0153") seq_len(nrow(z$x)) else
    which(abs((z$x$time-z$meta$centre)*24)<=1.6*z$meta$duration_hours)
  stopifnot(all(z$raw[-i]==z$x$sap_norm[-i]))
  list(i=i,raw=z$raw[i],trend=z$trend[i,,drop=FALSE],diag=if(id=="A0153")z$diag)
}),d$m$trial_id)
b <- dash_data()
ids <- c("B0",unique(b$b$case_id),"C")
curves <- setNames(lapply(ids,b$mat),ids)
stopifnot(length(curves)==7,all(vapply(curves,is.matrix,logical(1))))
saveRDS(list(run=d$run,examples=examples),"expo/assets/transits.rds")
saveRDS(list(run=unique(read.csv("results/B/primary.csv")$run),curves=curves),"expo/assets/drifts-events.rds")
paths <- c("expo/assets/transits.rds","expo/assets/drifts-events.rds")
writeLines(paste(vapply(paths,function(p) digest::digest(file=p,algo="sha256"),""),paths,sep="  "),"expo/assets/SHA256SUMS")
