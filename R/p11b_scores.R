source("R/p11b.R")
library(ggplot2)
centres <- read.csv("results/transit_timings.csv")$predicted_center
t <- x$time
mask <- x$real_transit
seg <- x$segment
block <- 1+c(0,cumsum(diff(t)>median(diff(t))*config$gap_multiplier))
ramp <- seg==2 & t<min(t[seg==2])+config$ramp_days
noise <- function(y,exclude,a=NA_real_) {
  d <- residual_noise(t,y,exclude,block,a)
  names(d)[names(d)=="status"] <- "noise_status"
  as.data.frame(d)
}
results <- list()
plots <- list()
for(mode in c("primary",paste0("s",1:5))) for(group in c("core","eight")) {
  settings <- if(mode=="primary") lock else r[r$setting==as.integer(substring(mode,2)),]
  if(group=="core") settings <- settings[settings$core,]
  ids <- settings$method_id
  load_trends <- function(id) {
    z <- vapply(seq_len(nrow(settings)),function(i) {
      p <- as.list(r[r$method_id==ids[i]&r$param_id==settings$param_id[i],])
      getfit(id,p)$result$trend
    },numeric(length(t)))
    colnames(z) <- ids
    z
  }
  base <- load_trends("B0")
  for(id in setdiff(names(inputs),"B0")) {
    trend <- load_trends(id)
    clean <- inputs[[id]]/trend
    common <- is.finite(rowSums(clean))
    if(id!="C") common <- common & is.finite(rowSums(base))
    clean[!common,] <- NA_real_
    log <- fits[fits$case_id==id,]
    sel <- match(paste(ids,settings$param_id),paste(log$method_id,log$param_id))
    meta <- data.frame(log[sel,setdiff(names(log),c("case_id","diagnostics"))],
                       split="test",comparison=group,mode=mode)
    if(id=="C") {
      for(j in seq_along(centres)) for(k in seq_along(ids)) {
        d <- paired_depth(t,clean[,k],x$pdc_norm,seg,centres[j],config$duration_hours)
        z <- data.frame(experiment="C",case_id=paste0("C",j),meta[k,],centre=centres[j],
                        duration_hours=config$duration_hours,d$primary,reference=d$reference$estimate,
                        difference=d$primary$estimate-d$reference$estimate,
                        noise(clean[,k],mask,d$primary$estimate))
        results[[length(results)+1]] <- z
      }
    } else {
      d <- score_B(trend,base,b$scenarios[[id]]$d,mask,seg,ramp)
      ref <- fits[fits$case_id=="B0",]
      meta$baseline_elapsed <- ref$elapsed[sel]
      meta$baseline_status <- ref$fit_status[sel]
      ns <- do.call(rbind,lapply(seq_along(ids),function(k) noise(clean[,k],mask)))
      ii <- match(d$method_id,ids)
      z <- data.frame(experiment="B",case_id=id,meta[ii,],d[setdiff(names(d),"method_id")],ns[ii,])
      results[[length(results)+1]] <- z
    }
    if(mode=="primary" && group=="eight" && id %in% c("ramp","C")) {
      for(k in seq_along(ids)) {
        plots[[length(plots)+1]] <- data.frame(case=id,method=ids[k],time=t,segment=seg,
                                               trend=trend[,k],cleaned=clean[,k])
      }
    }
  }
}
scores <- dplyr::bind_rows(results)
scores$area[scores$experiment=="C"] <- "event"
scores$failure_reason <- ifelse(scores$status %in% c("partial","ok"),NA_character_,scores$status)
stopifnot(nrow(scores)==1932,!anyDuplicated(scores[c("experiment","case_id","comparison","mode","method_id","param_id","area")]))
for(e in c("B","C")) {
  folder <- file.path("results",e)
  dir.create(folder,showWarnings=FALSE)
  v <- subset(scores,experiment==e)
  write.csv(subset(v,mode=="primary"),file.path(folder,"primary.csv"),row.names=FALSE)
  write.csv(subset(v,mode!="primary"),file.path(folder,"sensitivity.csv"),row.names=FALSE)
}
print(with(scores,table(experiment,comparison,status)))
view <- do.call(rbind,plots)
saveRDS(view,file.path(dir,"plot_data.rds"))
for(id in c("ramp","C")) {
  p <- ggplot(tidyr::pivot_longer(subset(view,case==id),c(trend,cleaned)),
              aes(time,value,group=segment))+
    geom_line(linewidth=.2,colour="#195D72",na.rm=TRUE)+facet_grid(method~name,scales="free_y")+
    labs(title=paste("Locked settings |",if(id=="C") "Experiment C" else "Experiment B ramp"),
         x="Time (BTJD)",y="Normalized flux")+theme_minimal()+theme(strip.text.y=element_text(angle=0))
  ggsave(paste0("plots/P11b_",id,".png"),plot=p,width=12,height=11,dpi=150)
}
