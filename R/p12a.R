stopifnot(grepl("PASS",readLines("checkpoints/C11.md",n=1)))
library(dplyr)
library(readr)
library(ggplot2)
library(tidyr)
set.seed(42)
out <- "results/P12a"
dir.create(out,recursive=TRUE,showWarnings=FALSE)
dir.create("plots/P12a",recursive=TRUE,showWarnings=FALSE)
emit <- function(d,id) write_csv(d,file.path(out,paste0(id,".csv")))
get_A <- function(name) read_csv(file.path("results/A",paste0(name,".csv")),show_col_types=FALSE,guess_max=Inf)
grid <- get_A("runs")
native <- get_A("primary")
joint <- get_A("common") |>
  left_join(select(native,trial_id,method_id,param_id,region,depth,duration_hours,
                   observing_block,window_days),by=c("trial_id","method_id","param_id"))
stopifnot(nrow(grid)==12960,nrow(native)==2592,nrow(joint)==4536,
          all(grid$split=="test"),!anyNA(joint$region),!anyDuplicated(joint[c("group","trial_id","method_id")]))
joint <- joint |> group_by(group,trial_id) |>
  mutate(complete=n()==if_else(group=="core",6L,8L) & all(status=="ok"&is.finite(absolute_error))) |> ungroup()
valid <- filter(joint,complete)
stopifnot(nrow(valid)==4472,all(abs(valid$absolute_error-abs(valid$signed_error))<1e-8))
emit(valid,"common_valid")
emit(joint |> filter(!complete),"common_excluded")
summ <- function(d,vars) {
  d |> group_by(across(all_of(vars))) |>
    summarise(planned=n(),supported=sum(status=="ok"),failed=planned-supported,
      blocks=n_distinct(observing_block[status=="ok"]),
      signed_median=median(signed_error,na.rm=TRUE),
      signed_iqr=IQR(signed_error,na.rm=TRUE),
      median_loss=median(absolute_error,na.rm=TRUE),
      q25=quantile(absolute_error,.25,na.rm=TRUE),q75=quantile(absolute_error,.75,na.rm=TRUE),
      loss_iqr=q75-q25,mean_loss=mean(absolute_error,na.rm=TRUE),
      successes=sum(success,na.rm=TRUE),success_pct=100*successes/supported,
      success_per_planned_pct=100*successes/planned,.groups="drop") |>
    mutate(across(where(is.numeric),function(v) replace(v,!is.finite(v),NA)))
}
emit(summ(native,"method_id"),"method_specific")
emit(summ(native,c("method_id","region","duration_hours","depth")),"method_specific_cells")
emit(count(native,method_id,region,fit_status,status),"failure_counts")
emit(count(joint,group,region,duration_hours,complete,name="method_rows") |>
       mutate(trials=method_rows/if_else(group=="core",6,8)),"paired_attrition")
# For incomplete pairs drop all methods from valid summary, retaining planned denominators.
paired <- joint |> mutate(across(c(signed_error,absolute_error,success),~replace(.x,!complete,NA)),
                          status=if_else(complete,"ok","incomplete"))
for(axis in c("overall","region","duration_hours","depth","cells")) {
  vars <- switch(axis,overall=character(),cells=c("region","depth","duration_hours"),axis)
  tab <- summ(paired,c("group","method_id",vars))
  emit(tab,paste0("paired_",axis))
  if(axis=="region") regions <- tab
}
ratios <- paired |> filter(method_id%in%c("median","biweight","sg")) |>
  mutate(window_to_duration=window_days*24/duration_hours)
emit(summ(ratios,c("group","method_id","duration_hours","window_days","window_to_duration")),"literal_window_ratios")
sens <- summ(grid,c("method_id","param_id","setting","window_days","degree","locked"))
emit(sens,"grid_sensitivity")
# Exploratory only. One shared bootstrap resample per replicate and comparison family.
compare <- function(g) {
  d <- filter(valid,group==g) |>
    select(trial_id,observing_block,method_id,absolute_error) |>
    pivot_wider(names_from=method_id,values_from=absolute_error) |> arrange(trial_id)
  y <- as.matrix(select(d,-trial_id,-observing_block))
  stopifnot(all(is.finite(y)))
  omnibus <- friedman.test(y)
  blocks <- split(seq_len(nrow(d)),d$observing_block)
  B <- length(blocks)
  draws <- replicate(2000,unlist(blocks[sample.int(B,B,replace=TRUE)],use.names=FALSE),simplify=FALSE)
  intervals <- function(z) {
    if(B<2) return(c(NA_real_,NA_real_))
    quantile(vapply(draws,function(i) median(z[i]),numeric(1)),c(.025,.975),names=FALSE)
  }
  diffs <- combn(colnames(y),2,function(k) {
    z <- y[,k[1]]-y[,k[2]]
    nz <- z[z!=0]
    test <- if(length(nz)) wilcox.test(z,mu=0,exact=FALSE,correct=TRUE,alternative="two.sided")
    ci <- intervals(z)
    tibble(group=g,first=k[1],second=k[2],n=length(z),blocks=B,
           zeros=sum(z==0),abs_tie_groups=sum(table(abs(nz))>1),
           median_diff=median(z),lo=ci[1],hi=ci[2],
           statistic=if(length(nz)) unname(test$statistic) else NA_real_,
           p=if(length(nz)) test$p.value else 1)
  },simplify=FALSE) |> bind_rows() |> mutate(p_holm=p.adjust(p,method="holm"))
  list(diffs=diffs,omnibus=tibble(group=g,n=nrow(d),blocks=B,methods=ncol(y),
       chi2=unname(omnibus$statistic),df=unname(omnibus$parameter),p=omnibus$p.value))
}
tests <- lapply(c("core","eight"),compare)
pairs <- bind_rows(lapply(tests,"[[","diffs"))
emit(pairs,"paired_differences")
emit(bind_rows(lapply(tests,"[[","omnibus")),"friedman")
theme_set(theme_minimal(base_size=12)+theme(plot.title=element_text(face="bold",colour="#132F48"),
  plot.title.position="plot",panel.grid.minor=element_blank(),strip.text=element_text(face="bold"),
  plot.subtitle=element_text(colour="#3F5966"),plot.caption=element_text(hjust=0)))
save_pair <- function(name,p,w=11,h=6) {
  for(ext in c("png","pdf")) ggsave(file.path("plots/P12a",paste0(name,".",ext)),
     plot=p,width=w,height=h,dpi=165,bg="white")
}
labels <- c(core="Six core methods | 324 trials",eight="Eight methods | 316 trials")
panels <- facet_wrap(~group,scales="free_y",labeller=as_labeller(labels))
for(v in c("signed_error","absolute_error")) {
  p <- ggplot(valid,aes(.data[[v]],method_id))+
    geom_vline(xintercept=0,colour="#657583",linewidth=.4)+
    geom_boxplot(fill="#63B8B2",colour="#183D55",outlier.size=.65,outlier.alpha=.38)+
    scale_x_continuous(transform=scales::pseudo_log_trans(sigma=10),
                       breaks=c(-1000,-500,-200,-100,-50,-20,0,20,50,100,200,500,1000,2000,5000))+
    panels+labs(title=if(v=="signed_error") "Depth bias across held-out trials" else "Magnitude of depth recovery errors",
       subtitle="Paired trials on common timestamps within each method set",
       x=if(v=="signed_error") "Signed relative error (%)" else "Absolute relative error (%)",
       y=NULL,caption="Symmetric pseudo-log scale. Boxes span quartiles. Each trial contributes once per method.")+
    theme(axis.text.x=element_text(angle=45,hjust=1))
  save_pair(v,p)
}
p <- ggplot(regions,aes(region,method_id,fill=success_pct))+
  geom_tile(colour="white",linewidth=1)+
  geom_text(aes(label=sprintf("%.1f%%\n%d/%d",success_pct,successes,supported),
                colour=success_pct>48),size=3.4)+
  scale_colour_manual(values=c("FALSE"="#142D40","TRUE"="white"),guide="none")+
  scale_fill_gradient(low="#E7F5F4",high="#004659",limits=c(0,100),name="Success (%)")+
  scale_x_discrete(limits=c("quiet","ramp","noisy"))+panels+
  labs(title="Transit recovery within 20% of injected depth",x=NULL,y=NULL,
    subtitle="Numerators count successes. Denominators count supported trials.",
    caption="Noisy trials cover 1.5 h only. One held-out block each for ramp and noisy conditions.")
save_pair("success_heatmap",p,11,6.6)
p <- ggplot(sens,aes(setting,median_loss))+
  geom_line(colour="#006960",linewidth=.75)+geom_point(colour="#006960",size=2)+
  geom_point(data=filter(sens,locked),colour="#DB5728",size=3.5)+
  facet_wrap(~method_id,nrow=2)+scale_x_continuous(breaks=1:5)+
  labs(title="Parameter sensitivity on the held-out grid",x="Setting index",y="Median absolute relative error (%)",
       subtitle="Orange marks the setting locked during tuning. No setting was reselected.",
       caption="Settings 1-5 map to 0.25, 0.5, 1, 2 and 4 days or polynomial degrees 1, 2, 3, 5 and 8. Method-specific support.")
save_pair("sensitivity",p)
p <- ggplot(pairs,aes(median_diff,paste(first,second,sep=" - ")))+
  geom_vline(xintercept=0,linetype="dashed",colour="#9F5038")+
  geom_segment(aes(x=lo,xend=hi,yend=paste(first,second,sep=" - ")),colour="#428D95",linewidth=.75)+
  geom_point(colour="#103856",size=1.8)+facet_wrap(~group,scales="free_y",labeller=as_labeller(labels))+
  labs(title="Paired differences in absolute relative depth error",y=NULL,x="First minus second (percentage points)",
       subtitle="Median difference and descriptive 95% block bootstrap interval",
       caption="2,000 draws from ten observation blocks. One target and overlapping placements limit inference.")+
  theme(axis.text.y=element_text(size=9))
save_pair("differences",p,12,8)
sessionInfo()
