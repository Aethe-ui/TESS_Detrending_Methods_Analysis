library(dplyr)
library(ggplot2)
stopifnot(grepl("PASS",readLines("checkpoints/C11.md",n=1)))
dir.create("results/P12b",showWarnings=FALSE)
dir.create("plots/P12b",showWarnings=FALSE)
save_table <- function(y,id) write.csv(y,paste0("results/P12b/",id,".csv"),row.names=FALSE)
read_set <- function(e,f="primary") read.csv(paste0("results/",e,"/",f,".csv"))
b <- read_set("B")
cdata <- read_set("C")
bs <- read_set("B","sensitivity")
cs <- read_set("C","sensitivity")
stopifnot(nrow(b)==210,nrow(cdata)==112,nrow(bs)==1050,nrow(cs)==560)
b_summary <- function(y) y |> select(comparison,case_id,area,method_id,param_id,setting,
                                     eligible,n,coverage,rmse,mae,direct_rmse,direct_mae,status)
save_table(b_summary(b),"B_errors")
save_table(b_summary(bs),"B_grid")
save_table(b |> filter(area=="overall") |> select(comparison,method_id,param_id,case_id,noise,noise_1h,n_points,n_hours,noise_status),"B_noise")
c_summary <- function(y) y |> group_by(comparison,method_id,param_id,setting) |>
  summarise(events=n(),supported=sum(status=="ok"),median_depth=median(estimate),
            median_reference=median(reference),median_difference=median(difference),
            median_absolute_difference=median(abs(difference)),median_snr=median(snr),
            noise=first(noise),noise_1h=first(noise_1h),n_hours=first(n_hours),.groups="drop")
save_table(c_summary(cdata),"C_summary")
save_table(c_summary(cs),"C_grid")
save_table(cdata |> select(comparison,method_id,param_id,case_id,centre,estimate,reference,difference,snr,status,coverage),"C_events")
a <- read_set("A","runs")
tun <- read.csv("results/tuning_results.csv")
lock <- read.csv("results/locked_parameters.csv")
bc <- read.csv(file.path("logs/agent2/P11b",unique(b$run),"fits.csv"))
stopifnot(nrow(a)==12960,nrow(tun)==3840,nrow(bc)==280,
          !anyDuplicated(bc[c("case_id","method_id","param_id")]))
runtime <- bind_rows(
  a |> transmute(source="A cached updates",case_id,method_id,param_id,elapsed=runtime_seconds,fit_status),
  tun |> transmute(source="A tuning full",case_id=trial_id,method_id,param_id,elapsed,fit_status),
  bc |> transmute(source=ifelse(case_id=="C","C full","B full"),case_id,method_id,param_id,elapsed,fit_status))
stopifnot(!anyDuplicated(runtime[c("source","case_id","method_id","param_id")]))
runtime <- runtime |> mutate(locked=paste(method_id,param_id) %in% paste(lock$method_id,lock$param_id))
timings <- function(y) y |> group_by(source,method_id) |>
  summarise(fits=n(),complete=sum(fit_status=="ok"),partial=sum(fit_status=="partial"),
            median_seconds=median(elapsed),iqr_seconds=IQR(elapsed),sum_fit_seconds=sum(elapsed),.groups="drop")
save_table(timings(runtime),"runtime_grid")
locked_time <- timings(filter(runtime,locked))
save_table(locked_time,"runtime_locked")
save_table(data.frame(input="A cached updates",setup_seconds=as.numeric(strsplit(trimws(readLines("logs/agent_1/P11a.log",n=3)[3])," +")[[1]][3])),"cache_setup")
common <- read_set("A","common")
coverage <- bind_rows(
  common |> group_by(comparison=group,method_id) |> summarise(input="A",eligible=n(),supported=sum(status=="ok"),.groups="drop"),
  b |> filter(area=="overall") |> group_by(comparison,method_id) |> summarise(input="B",eligible=first(eligible),supported=first(n),.groups="drop"),
  cdata |> group_by(comparison,method_id) |> summarise(input="C",eligible=n(),supported=sum(status=="ok"),.groups="drop")
) |> mutate(fraction=supported/eligible)
save_table(coverage,"common_coverage")
print(coverage |> distinct(input,comparison,eligible,supported))
export <- function(g,id,w=11,h=6) {
  g <- g+theme_minimal(base_size=11)+theme(panel.grid.minor=element_blank(),
    panel.grid.major.y=element_line(color="grey90"),legend.position="bottom",
    strip.text=element_text(face="bold"),plot.title=element_text(face="bold"))
  for(ext in c("pdf","png")) ggsave(paste0("plots/P12b/",id,".",ext),plot=g,width=w,height=h,dpi=175)
}
g <- ggplot(subset(b,area=="overall"),aes(1e6*rmse,method_id))+
  geom_point(colour="#046963",size=2)+facet_grid(comparison~case_id,scales="free_x")+
  labs(title="Drift recovery across five controlled inputs",x="Paired RMSE (ppm) | Independent horizontal scales",y=NULL,
       subtitle="Core uses 17,212 rows. Eight methods share 16,780 rows. Lower is better.")
export(g,"B_errors",12)
g <- ggplot(cdata,aes(case_id,100*estimate,colour=method_id))+
  geom_point(position=position_dodge(width=.7),size=2)+
  geom_point(aes(y=100*reference),shape=4,colour="black",size=2)+
  facet_grid(comparison~.)+scale_colour_viridis_d(end=.9)+
  labs(title="Observed transit depth and paired PDCSAP reference",x="Event",y="Depth (%)",
       subtitle="Black crosses mark reference depths. Each panel uses matched timestamps.",colour=NULL)
export(g,"C_depth")
g <- ggplot(locked_time,aes(median_seconds,method_id))+
  geom_point(colour="#235884",size=2.5)+facet_wrap(~source,nrow=1,scales="free_x")+
  labs(title="Runtime per fit at the locked settings",x="Median wall seconds | Independent horizontal scales",y=NULL,
       subtitle="A updates exclude 15.365 s setup. Full fits use different inputs and worker counts. I/O excluded.")
export(g,"runtime",12,4.8)
g <- coverage |> distinct(comparison,input,eligible,supported,fraction) |>
  ggplot(aes(input,fraction))+
  geom_col(fill="#066765",width=.55)+geom_text(aes(label=paste0(supported," / ",eligible)),vjust=-.6)+
  facet_wrap(~comparison)+scale_y_continuous(limits=c(0,1.13),breaks=seq(0,1,.25),labels=scales::label_percent())+
  labs(title="Shared support by experiment",subtitle="A counts trials, B counts unmasked timestamps, and C counts observed events.",
       x=NULL,y="Supported fraction")
export(g,"coverage",9,4.5)
g <- ggplot(filter(bs,area=="overall",comparison=="eight"),aes(setting,rmse*1e6,colour=case_id))+
  geom_line()+geom_point()+facet_wrap(~method_id,scales="free_y",nrow=2)+
  scale_colour_viridis_d(end=.9)+labs(title="Sensitivity of drift recovery across settings",
       subtitle="Eight-method support. Settings index increasing timescales or polynomial degrees. Vertical scales vary.",
       x="Setting index",y="Paired RMSE (ppm)",colour=NULL)
export(g,"B_sensitivity")
