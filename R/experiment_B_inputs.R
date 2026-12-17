source("config.R")
source("R/lib/config_B.R")
library(ggplot2)
x <- load_baseline()
d <- readRDS("data/known_drifts.rds")
stopifnot(identical(d[1:4],as.data.frame(x[names(d)[1:4]])))
base <- transform(d[1:4],y0=x$pdc_norm,fit_mask=real_transit)
stopifnot(all(is.finite(base$y0)),all(base$y0>0))
inject <- function(base,d) {
  stopifnot(length(d)==nrow(base),all(is.finite(d)),all(1+d>0))
  transform(base,d=d,trend_factor=1+d,y1=y0*(1+d))
}
stopifnot(identical(inject(base,numeric(nrow(x)))$y1,base$y0))
cases <- lapply(d[5:9],function(v) inject(base,v))
manifest <- do.call(rbind,lapply(names(cases),function(name) {
  a <- cases[[name]]
  peak <- which.max(abs(a$d))
  err <- max(abs(a$y1/a$y0-1-a$d))
  stopifnot(identical(a,inject(base,d[[name]])),identical(a$fit_mask,x$real_transit),
            all(is.finite(a$y1)),all(a$y1>0),err<1e-14,
            abs(a$y1[peak]-a$y0[peak]-a$y0[peak]*d[[name]][peak])<1e-14)
  data.frame(scenario=name,rows=nrow(a),eligible=sum(!a$fit_mask),peak_row=peak,max_error=err)
}))
print(manifest)
saveRDS(list(baseline=base,scenarios=cases,policy=config_B),"data/experiment_B_inputs.rds")
write.csv(manifest,"results/B_manifest.csv",row.names=FALSE)
view <- dplyr::bind_rows(cases,.id="scenario")
view <- tidyr::pivot_longer(view,c(y0,y1,d))
view$panel <- ifelse(view$name=="d","Drift (%)","PDCSAP (%)")
view$value <- 100*(view$value-as.integer(view$name!="d"))
p <- ggplot(view,aes(time,value,colour=name,group=interaction(segment,name)))+
  geom_line(linewidth=.23)+facet_grid(scenario~panel,scales="fixed")+
  scale_colour_manual(values=c(y0="#427DAB",y1="#D25C24",d="#056958"))+
  labs(x="Time (BTJD)",y="Deviation (%)",colour=NULL,title="Experiment B | Paired inputs and known drift",
       subtitle="All rows shown. Real transits excluded during fitting and scoring.")+
  theme_minimal()+theme(strip.text.y=element_text(angle=0),legend.position="bottom")
ggsave("plots/B_inputs.png",plot=p,width=13,height=10,dpi=160)
