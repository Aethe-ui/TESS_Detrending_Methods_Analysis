# Research: TESS Detrending
# Phase 1: Data Preprocessing

# Load libraries
library(tidyverse)
library(zoo)

# Import dataset
stars <- read_csv(
  "data/TIC_25155310_sector01_original.csv"
)

# Inspect dataset
head(stars)
str(stars)
summary(stars)
dim(stars)

# Check missing values
colSums(is.na(stars))

# Plot raw light curve
ggplot(stars, aes(time, sap_flux)) +
  geom_point(size = 0.4) +
  theme_minimal()

colnames(stars)
colSums(is.na(stars))
table(stars$quality)

light_curve <- stars |>
  select(
    time,
    sap_flux,
    sap_flux_err,
    pdcsap_flux,
    pdcsap_flux_err,
    quality
  )

head(light_curve)
colSums(is.na(light_curve))

ggplot(light_curve, aes(time, pdcsap_flux)) +
  geom_point(size = 0.4, alpha = 0.6) +
  labs(
    title = "PDCSAP Light Curve",
    x = "Time (days)",
    y = "Corrected Flux"
  ) +
  theme_minimal()

light_curve <- light_curve |>
  arrange(time) |>
  mutate(
    sap_norm = sap_flux / median(sap_flux, na.rm = TRUE),
    pdc_norm = pdcsap_flux / median(pdcsap_flux, na.rm = TRUE)
  )

head(light_curve)

median(light_curve$sap_norm, na.rm = TRUE)
median(light_curve$pdc_norm, na.rm = TRUE)

ggplot(light_curve, aes(x = time)) +
  geom_point(
    aes(y = sap_norm, color = "SAP"),
    size = 0.4,
    alpha = 0.5
  ) +
  geom_point(
    aes(y = pdc_norm, color = "PDCSAP"),
    size = 0.4,
    alpha = 0.5
  ) +
  labs(
    title = "Comparison of SAP and PDCSAP Light Curves",
    subtitle = "TIC 25155310 | TESS Sector 01",
    x = "Time (days)",
    y = "Normalized Flux",
    color = "Flux Type"
  ) +
  theme_minimal()

# -----------------------------------
# Find time gaps
# -----------------------------------

time_diff <- diff(light_curve$time)

summary(time_diff)
median(time_diff) * 24 * 60   # typical cadence in minutes
max(time_diff)                # largest gap in days
which.max(time_diff)          # where the largest gap occurs

gap_index <- which.max(time_diff)

gap_start <- light_curve$time[gap_index]
gap_end   <- light_curve$time[gap_index + 1]
largest_gap <- time_diff[gap_index]

gap_start
gap_end
largest_gap

light_curve$segment <- ifelse(
  seq_len(nrow(light_curve)) <= gap_index,
  1,
  2
)

table(light_curve$segment)

ggplot(light_curve, aes(x = time, y = sap_norm)) +
  geom_point(size = 0.4, alpha = 0.5) +
  facet_wrap(~ segment, scales = "free_x", ncol = 1) +
  labs(
    title = "Normalized SAP Flux by Segment",
    x = "Time (days)",
    y = "Normalized Flux"
  ) +
  theme_minimal()

ggplot(light_curve, aes(x = time, y = pdc_norm)) +
  geom_point(size = 0.4, alpha = 0.5) +
  facet_wrap(~ segment, scales = "free_x", ncol = 1) +
  labs(
    title = "Normalized PDCSAP Flux by Segment",
    x = "Time (days)",
    y = "Normalized Flux"
  ) +
  theme_minimal()

# -----------------------------------
# Independent orbital period estimate
# -----------------------------------

approx_centers <- c(
  1327.5,
  1330.8,
  1334.1,
  1337.4,
  1340.7,
  1344.0,
  1347.3,
  1350.5
)

find_transit_center <- function(guess) {
  
  candidates <- seq(
    guess - 0.2,
    guess + 0.2,
    by = 2 / 1440
  )
  
  scores <- sapply(candidates, function(center) {
    
    inside <- abs(light_curve$time - center) <= 3.4 / 48
    
    mean(
      light_curve$pdc_norm[inside],
      na.rm = TRUE
    )
  })
  
  candidates[which.min(scores)]
}

transit_centers <- sapply(
  approx_centers,
  find_transit_center
)

print(transit_centers)

measured_periods <- diff(transit_centers)

print(measured_periods)

mean(measured_periods)

median(measured_periods)

sd(measured_periods)

transit_data <- data.frame(
  cycle = 0:7,
  center = transit_centers
)

period_model <- lm(
  center ~ cycle,
  data = transit_data
)

summary(period_model)

estimated_period <- coef(period_model)[["cycle"]]

estimated_epoch <- coef(period_model)[["(Intercept)"]]

estimated_period
estimated_epoch

ggplot(transit_data, aes(cycle, center)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Orbital Period Estimation",
    x = "Transit Cycle",
    y = "Transit Centre (BTJD)"
  ) +
  theme_minimal()

confint(period_model, level = 0.95)

published_period <- 3.288787

absolute_error <- abs(
  estimated_period - published_period
)

percentage_error <-
  absolute_error / published_period * 100

error_minutes <- absolute_error * 1440

estimated_period
published_period
absolute_error
percentage_error
error_minutes

transit_data <- transit_data |>
  mutate(
    predicted_center = predict(period_model),
    residual_days = center - predicted_center,
    residual_minutes = residual_days * 1440
  )

print(transit_data)

ggplot(transit_data, aes(cycle, residual_minutes)) +
  geom_point(size = 3, color = "steelblue") +
  geom_line(color = "steelblue") +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Transit Timing Residuals",
    subtitle = "WASP-126 b | TESS Sector 01",
    x = "Orbital Cycle",
    y = "Observed - Calculated (minutes)"
  ) +
  theme_minimal()

# Published astronomical parameters

period <- 3.288787

t0 <- 1327.520637

duration_hours <- 3.41

duration_days <- duration_hours / 24

reference_depth <- 0.00595

mask_hours <- 4.5

#phase folding start 

get_phase <- function(time, t0, period) {
  ((time - t0 + period / 2) %% period) -
    period / 2
}

light_curve <- light_curve |>
  mutate(
    phase = get_phase(time, t0, period),
    phase_hours = phase * 24
  )
ggplot(light_curve, aes(phase_hours, pdc_norm)) +
  geom_point(size = 0.5, alpha = 0.4) +
  geom_vline(
    xintercept = 0,
    color = "red",
    linetype = "dashed"
  ) +
  coord_cartesian(xlim = c(-6, 6)) +
  labs(
    title = "Phase-Folded Light Curve",
    subtitle = "WASP-126 b",
    x = "Hours from Transit Centre",
    y = "Normalized Flux"
  ) +
  theme_minimal()

light_curve <- light_curve |>
  mutate(
    real_transit = abs(phase_hours) <= mask_hours / 2,
    transit_id = round((time - t0) / period) + 1
  )

table(light_curve$real_transit)

light_curve |>
  filter(abs(phase_hours) <= 6) |>
  ggplot(aes(phase_hours, pdc_norm)) +
  geom_point(
    aes(color = real_transit),
    size = 0.8
  ) +
  geom_vline(
    xintercept = c(-mask_hours / 2, mask_hours / 2),
    linetype = "dashed"
  ) +
  facet_wrap(~ transit_id, ncol = 4) +
  scale_color_manual(
    values = c(
      "TRUE" = "red",
      "FALSE" = "grey50"
    )
  ) +
  labs(
    title = "Individual Transit Mask Verification",
    x = "Hours from Transit Centre",
    y = "Normalized Flux",
    color = "Masked"
  ) +
  theme_minimal()

dir.create("results", showWarnings = FALSE)

orbital_parameters <- data.frame(
  parameter = c("Period (days)", "Epoch (BTJD)"),
  estimated = c(estimated_period, estimated_epoch),
  published = c(period, t0)
)

write_csv(
  orbital_parameters,
  "results/orbital_parameters.csv"
)

write_csv(
  transit_data,
  "results/transit_timings.csv"
)

# -----------------------------------
# Final preprocessing validation
# -----------------------------------

stopifnot(
  nrow(light_curve) == 18278,
  all(diff(light_curve$time) > 0),
  all(light_curve$quality == 0),
  !anyNA(light_curve)
)

# Check masked observations per transit
light_curve |>
  filter(real_transit) |>
  count(transit_id)

dir.create("results", showWarnings = FALSE)

saveRDS(
  light_curve,
  "data/preprocessed_light_curve.rds"
)

write_csv(
  light_curve,
  "data/preprocessed_light_curve.csv"
)
