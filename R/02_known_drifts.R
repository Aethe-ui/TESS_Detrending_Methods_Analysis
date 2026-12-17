source("config.R")
source("R/lib/drifts.R")
library(ggplot2)
x <- load_baseline()
drift_data <- as.data.frame(x[c("row_id","time","segment","real_transit")])
drift_data$linear <- generate_linear_drift(x$time,config$linear_amplitude)
drift_data$ramp <- generate_ramp_drift(x$time,x$segment,config$ramp_amplitude,config$ramp_tau_days)
waves <- c("slow_small","slow_large","fast_wave")
for (i in seq_along(waves)) {
  drift_data[[waves[i]]] <- generate_sine_drift(x$time,config$sines$amplitude[i],config$sines$period_days[i])
}
scenarios <- c("linear","ramp",waves)
summary_table <- data.frame(scenario=scenarios,
  theoretical_min=-c(.003,.004,.0005,.003,.0015),
  theoretical_max=c(0,0,.0005,.003,.0015),
  actual_min=sapply(drift_data[scenarios],min),
  actual_max=sapply(drift_data[scenarios],max))
summary_table$actual_range <- with(summary_table,actual_max-actual_min)
summary_table$theoretical_range <- with(summary_table,theoretical_max-theoretical_min)
print(summary_table)
saveRDS(drift_data,"data/known_drifts.rds")
write.csv(drift_data,"results/known_drifts.csv",row.names=FALSE)
write.csv(summary_table,"results/drift_summary.csv",row.names=FALSE)
p <- ggplot(tidyr::pivot_longer(drift_data,tidyselect::all_of(scenarios)),
            aes(time,100*value,group=segment)) +
  geom_hline(yintercept=0,colour="grey70") +
  geom_line(colour="#006675",linewidth=.4) + facet_grid(name~.) +
  labs(x="Time (BTJD)",y="Fractional drift (%)", title="Experiment B | Five known drift signals") +
  theme_minimal(base_size=12) + theme(strip.text.y=element_text(angle=0))
ggsave("plots/known_drifts.png",plot=p,width=10,height=7,dpi=160)
