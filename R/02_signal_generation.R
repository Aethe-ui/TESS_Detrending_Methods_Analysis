# Research: TESS Detrending
# Phase 2: Synthetic Signal Generation

library(tidyverse)

light_curve <- readRDS(
  "data/preprocessed_light_curve.rds"
)

generate_transit <- function(
    time,
    center,
    depth,
    duration_hours,
    ingress_fraction = 0.15
) {
  
  # Convert hours to days
  duration <- duration_hours / 24
  
  # Half of the total transit duration
  half_duration <- duration / 2
  
  # Duration of ingress or egress
  ingress <- duration * ingress_fraction
  
  # Distance of each reading from the centre
  distance <- abs(time - center)
  
  # Calculate transit shape
  shape <- (half_duration - distance) / ingress
  
  # Restrict shape to values between 0 and 1
  shape <- pmax(0, pmin(1, shape))
  
  # Return brightness reduction
  return(depth * shape)
}

test_time <- seq(
  -6 / 24,
  6 / 24,
  by = 2 / 1440
)

test_dip <- generate_transit(
  time = test_time,
  center = 0,
  depth = 0.006,
  duration_hours = 3
)

synthetic <- data.frame(
  time_hours = test_time * 24,
  dip = test_dip,
  flux = 1 - test_dip
)

ggplot(synthetic, aes(time_hours, flux)) +
  geom_line(color = "steelblue", linewidth = 1) +
  geom_hline(
    yintercept = 1,
    linetype = "dashed"
  ) +
  labs(
    title = "Synthetic Trapezoidal Transit",
    subtitle = "Depth: 0.6% | Duration: 3 hours",
    x = "Hours from Transit Centre",
    y = "Normalized Flux"
  ) +
  theme_minimal()

max(synthetic$dip)

min(synthetic$flux)

sum(synthetic$dip > 0)
length(test_time)

length(test_dip)

check_minutes <- c(
  -90, -76.5, -63, 0, 63, 76.5, 90
)

expected_dip <- c(
  0, 0.003, 0.006, 0.006,
  0.006, 0.003, 0
)

actual_dip <- generate_transit(
  time = check_minutes / 1440,
  center = 0,
  depth = 0.006,
  duration_hours = 3
)

data.frame(
  time_minutes = check_minutes,
  expected = expected_dip,
  actual = actual_dip
)

stopifnot(
  all(abs(actual_dip - expected_dip) < 1e-10)
)

print("Transit shape test passed.")

transit_tests <- expand_grid(
  depth = c(0.00075, 0.0015, 0.003, 0.006),
  duration = c(1.5, 3, 6)
)

print(transit_tests)

transit_tests$passed <- FALSE

for (i in seq_len(nrow(transit_tests))) {
  
  depth <- transit_tests$depth[i]
  duration <- transit_tests$duration[i]
  
  dip <- generate_transit(
    time = test_time,
    center = 0,
    depth = depth,
    duration_hours = duration
  )
  
  half_duration <- duration / 48
  
  transit_tests$passed[i] <-
    abs(max(dip) - depth) < 1e-10 &&
    all(dip >= 0) &&
    all(dip <= depth + 1e-10) &&
    all(abs(dip[abs(test_time) >=
                  half_duration + 1e-10]) < 1e-10) &&
    all(abs(dip - rev(dip)) < 1e-10) &&
    length(dip) == length(test_time)
}

print(transit_tests)

stopifnot(all(transit_tests$passed))

write_csv(
  transit_tests,
  "results/transit_generator_validation.csv"
)
