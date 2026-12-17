# ============================================================
# Experiment A preparation: region definitions and ALL gaps
# WASP-126 b | TESS Sector 01
#
# Run this AFTER 01_preprocessing.R.
# It expects an object named `light_curve` with:
#   time, sap_norm, real_transit
#
# This script does NOT generate or inject the 540 trials yet.
# It validates whether the proposed regions can support them.
# ============================================================

library(tidyverse)

# -----------------------------
# 1. Basic checks and cadence
# -----------------------------

stopifnot(
  exists("light_curve"),
  all(c("time", "sap_norm", "real_transit") %in% names(light_curve))
)

light_curve <- light_curve |>
  arrange(time) |>
  mutate(
    real_transit = as.logical(real_transit)
  )

stopifnot(
  nrow(light_curve) > 1,
  all(is.finite(light_curve$time)),
  all(diff(light_curve$time) > 0),
  !anyNA(light_curve$real_transit)
)

time_diff <- diff(light_curve$time)
typical_cadence <- median(time_diff, na.rm = TRUE)

cat("\nTypical cadence (days):", typical_cadence, "\n")
cat("Typical cadence (minutes):", typical_cadence * 24 * 60, "\n")

# -----------------------------
# 2. Detect EVERY observation gap
# -----------------------------
# A gap is flagged when adjacent observations are separated by
# more than 1.5 times the median cadence. This is an explicit,
# inspectable threshold; review the table before final analysis.

gap_multiplier <- 1.5
gap_threshold <- gap_multiplier * typical_cadence
gap_flag <- time_diff > gap_threshold

gap_table <- tibble(
  left_index = which(gap_flag),
  gap_start = light_curve$time[which(gap_flag)],
  gap_end = light_curve$time[which(gap_flag) + 1],
  gap_duration_days = time_diff[gap_flag]
) |>
  mutate(
    gap_duration_hours = gap_duration_days * 24,
    approx_missing_cadences = pmax(
      0,
      round(gap_duration_days / typical_cadence) - 1
    )
  ) |>
  arrange(desc(gap_duration_days))

cat("\nNumber of detected gaps:", nrow(gap_table), "\n")
print(gap_table, n = Inf)

if (nrow(gap_table) == 0) {
  warning("No gaps detected. Review the cadence threshold and timestamp series.")
}

# Label continuous observing blocks. A new block starts after each
# detected gap. Keep the original two-segment label as a separate field.
light_curve$observing_block <- c(
  1L,
  1L + cumsum(gap_flag)
)

major_gap_index <- which.max(time_diff)
light_curve$major_segment <- if_else(
  seq_len(nrow(light_curve)) <= major_gap_index,
  1L,
  2L
)

cat("\nObservations by major segment:\n")
print(table(light_curve$major_segment))

cat("\nObservations by continuous observing block:\n")
print(table(light_curve$observing_block))

# -----------------------------
# 3. Build gap intervals
# -----------------------------
# Each gap is represented by the interval between the last timestamp
# before the gap and the first timestamp after it.

gap_intervals <- gap_table |>
  transmute(
    interval_start = gap_start,
    interval_end = gap_end,
    interval_type = "observation_gap"
  )

# -----------------------------
# 4. Build real-transit intervals
# -----------------------------
# Convert consecutive TRUE runs in real_transit into time intervals.
# Half a typical cadence is added at either edge to represent the
# interval covered by the sampled observations.

mask_rle <- rle(light_curve$real_transit)
run_end <- cumsum(mask_rle$lengths)
run_start <- run_end - mask_rle$lengths + 1

true_runs <- which(mask_rle$values)

real_transit_intervals <- if (length(true_runs) == 0) {
  tibble(
    interval_start = numeric(),
    interval_end = numeric(),
    interval_type = character()
  )
} else {
  tibble(
    first_index = run_start[true_runs],
    last_index = run_end[true_runs]
  ) |>
    transmute(
      interval_start = pmax(
        light_curve$time[first_index] - typical_cadence / 2,
        min(light_curve$time)
      ),
      interval_end = pmin(
        light_curve$time[last_index] + typical_cadence / 2,
        max(light_curve$time)
      ),
      interval_type = "masked_real_transit"
    )
}

cat("\nDetected masked real-transit intervals:\n")
print(real_transit_intervals, n = Inf)

# -----------------------------
# 5. Define the three regions
# -----------------------------
# Quiet = everything outside ramp and noisy intervals.
# Noisy interval is specified in the research plan.
# Ramp is provisionally the first 0.3 days of Segment 2.
#
# IMPORTANT: The ramp endpoint is provisional until inspected in
# the SAP diagnostic plot. Do not silently extend it just to obtain
# more trial positions.

noisy_start <- 1347.0
noisy_end   <- 1349.6

second_segment_start <- min(
  light_curve$time[light_curve$major_segment == 2]
)

provisional_ramp_duration_days <- 0.3
ramp_start <- second_segment_start
ramp_end <- ramp_start + provisional_ramp_duration_days

cat("\nProvisional region boundaries (BTJD):\n")
cat("Ramp:", ramp_start, "to", ramp_end, "\n")
cat("Noisy:", noisy_start, "to", noisy_end, "\n")

# Confirm noisy interval overlaps the dataset.
if (noisy_end < min(light_curve$time) ||
    noisy_start > max(light_curve$time)) {
  stop("The specified noisy interval does not overlap the dataset.")
}

# Check ramp/noisy overlap.
if (ramp_start < noisy_end && ramp_end > noisy_start) {
  stop("Ramp and noisy regions overlap. Resolve boundaries before proceeding.")
}

light_curve <- light_curve |>
  mutate(
    region = case_when(
      time >= ramp_start & time <= ramp_end ~ "ramp",
      time >= noisy_start & time <= noisy_end ~ "noisy",
      TRUE ~ "quiet"
    ),
    region = factor(region, levels = c("quiet", "ramp", "noisy"))
  )

cat("\nObservations in each region:\n")
print(table(light_curve$region, useNA = "ifany"))

# -----------------------------
# 6. Diagnostic plot of the full light curve
# -----------------------------

region_plot <- ggplot(light_curve, aes(time, sap_norm)) +
  geom_point(aes(color = region), size = 0.45, alpha = 0.65) +
  geom_vline(
    xintercept = c(ramp_start, ramp_end, noisy_start, noisy_end),
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = c(gap_intervals$interval_start,
                   gap_intervals$interval_end),
    color = "grey35",
    alpha = 0.45,
    linewidth = 0.35
  ) +
  scale_color_manual(
    values = c(quiet = "grey45", ramp = "orange", noisy = "red")
  ) +
  labs(
    title = "Experiment A: provisional region definitions",
    subtitle = paste0(
      "Ramp is provisional (first 0.3 days of Segment 2); ",
      nrow(gap_table), " gaps detected"
    ),
    x = "BTJD",
    y = "Normalized SAP flux",
    color = "Region"
  ) +
  theme_minimal()

print(region_plot)

# Zoom into the start of Segment 2 to decide the ramp endpoint.
ramp_diagnostic <- ggplot(
  light_curve |>
    filter(
      major_segment == 2,
      time <= ramp_start + 1.0
    ),
  aes(time, sap_norm)
) +
  geom_point(size = 0.65, alpha = 0.7) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE,
              color = "blue") +
  geom_vline(
    xintercept = ramp_end,
    linetype = "dashed",
    color = "red"
  ) +
  labs(
    title = "Ramp diagnostic: first day of Segment 2",
    subtitle = "Red dashed line = provisional 0.3-day endpoint",
    x = "BTJD",
    y = "Normalized SAP flux"
  ) +
  theme_minimal()

print(ramp_diagnostic)

# -----------------------------
# 7. Candidate-centre eligibility
# -----------------------------
# Use every observed timestamp as a candidate (native cadence).
# A transit must fit fully inside its assigned region and one
# continuous observing block. It may not cross a gap or overlap
# a masked real transit.
#
# Quiet-region clearance:
# edge-to-edge distance from each gap / masked-real-transit interval
# must be >= 1.5 * injected transit duration.
#
# Ramp/noisy stress tests waive only this extra clearance. They still
# cannot overlap a real transit or cross a gap.

intervals_forbidden <- bind_rows(
  gap_intervals,
  real_transit_intervals
)

interval_distance <- function(a_start, a_end, b_start, b_end) {
  # 0 means overlap; positive means edge-to-edge separation.
  pmax(b_start - a_end, a_start - b_end, 0)
}

candidate_centres <- function(duration_hours, region_name) {
  duration_days <- duration_hours / 24
  half_duration <- duration_days / 2

  candidates <- light_curve |>
    filter(region == region_name) |>
    transmute(center = time, observing_block)

  if (nrow(candidates) == 0) {
    return(tibble(center = numeric(), observing_block = integer()))
  }

  candidates <- candidates |>
    mutate(
      injection_start = center - half_duration,
      injection_end = center + half_duration
    ) |>
    filter(
      injection_start >= min(light_curve$time),
      injection_end <= max(light_curve$time)
    )

  # Full injected interval must remain within the assigned region.
  if (region_name == "ramp") {
    candidates <- candidates |>
      filter(injection_start >= ramp_start,
             injection_end <= ramp_end)
  } else if (region_name == "noisy") {
    candidates <- candidates |>
      filter(injection_start >= noisy_start,
             injection_end <= noisy_end)
  } else {
    candidates <- candidates |>
      filter(
        !(injection_start < ramp_end & injection_end > ramp_start),
        !(injection_start < noisy_end & injection_end > noisy_start)
      )
  }

  if (nrow(candidates) == 0) {
    return(tibble(center = numeric(), observing_block = integer()))
  }

  # Exclude any transit window that overlaps a gap or masked real transit.
  if (nrow(intervals_forbidden) > 0) {
    overlaps_forbidden <- vapply(
      seq_len(nrow(candidates)),
      function(i) {
        any(
          candidates$injection_start[i] <
            intervals_forbidden$interval_end &
          candidates$injection_end[i] >
            intervals_forbidden$interval_start
        )
      },
      logical(1)
    )
    candidates <- candidates[!overlaps_forbidden, ]
  }

  # Quiet trials additionally require 1.5 transit durations of
  # edge-to-edge clearance from every gap and masked real transit.
  if (region_name == "quiet" && nrow(candidates) > 0 &&
      nrow(intervals_forbidden) > 0) {
    enough_clearance <- vapply(
      seq_len(nrow(candidates)),
      function(i) {
        distances <- interval_distance(
          candidates$injection_start[i],
          candidates$injection_end[i],
          intervals_forbidden$interval_start,
          intervals_forbidden$interval_end
        )
        all(distances >= 1.5 * duration_days)
      },
      logical(1)
    )
    candidates <- candidates[enough_clearance, ]
  }

  distinct(candidates, center, .keep_all = TRUE) |>
    select(center, observing_block)
}

# -----------------------------
# 8. Feasibility table for all durations and regions
# -----------------------------

duration_values_hours <- c(1.5, 3, 6)
region_values <- c("quiet", "ramp", "noisy")

eligibility_table <- expand_grid(
  duration_hours = duration_values_hours,
  region = region_values
) |>
  mutate(
    candidate_count = map2_int(
      duration_hours,
      region,
      ~ nrow(candidate_centres(.x, .y))
    ),
    can_supply_15_distinct_centres = candidate_count >= 15,
    status = if_else(
      can_supply_15_distinct_centres,
      "At least 15 distinct native-cadence centres",
      "INSUFFICIENT: region/boundary/rules need review"
    )
  )

cat("\nCandidate-centre feasibility (native 2-minute cadence):\n")
print(eligibility_table, n = Inf)

# -----------------------------
# 9. Save diagnostics
# -----------------------------

dir.create("results", showWarnings = FALSE)

write_csv(gap_table, "results/detected_observation_gaps.csv")
write_csv(
  light_curve |>
    select(time, sap_norm, real_transit, major_segment,
           observing_block, region),
  "results/light_curve_regions.csv"
)
write_csv(eligibility_table, "results/injection_position_feasibility.csv")

ggsave(
  "results/experiment_A_regions.png",
  region_plot,
  width = 11,
  height = 6,
  dpi = 300
)

ggsave(
  "results/ramp_region_diagnostic.png",
  ramp_diagnostic,
  width = 11,
  height = 6,
  dpi = 300
)

cat("\nSaved diagnostic files in the results/ folder.\n")
cat("Do NOT generate the 540 trials until the ramp endpoint and\n")
cat("candidate-centre feasibility table have been reviewed.\n")
