config <- list(
  version = 2L, ramp_days = .65, approved_trials = 420L,
  excluded_noisy_hours = c(3,6),
  raw = "data/TIC_25155310_sector01_original.csv",
  baseline = "data/preprocessed_light_curve.rds",
  seed = 42L, depths = c(.00075, .0015, .003, .006),
  durations_hours = c(1.5, 3, 6), regions = c("quiet", "ramp", "noisy"),
  repeats = 15L, ingress_fraction = .15,
  period_days = 3.288787, epoch_btjd = 1327.520637,
  duration_hours = 3.41, mask_hours = 4.5,
  windows_days = c(.25, .5, 1, 2, 4), degrees = c(1L, 2L, 3L, 5L, 8L),
  gap_multiplier = 1.5, # retained at C1
  noisy_btjd = c(1347, 1349.6), provisional_ramp_days = .3,
  linear_amplitude = .003, ramp_amplitude = .004, ramp_tau_days = .3,
  sines = data.frame(amplitude = c(.0005, .003, .0015), period_days = c(2, 2, .5))
)

load_baseline <- function(path = config$baseline) {
  x <- readRDS(path)
  stopifnot(all(is.finite(x$time)), all(diff(x$time) > 0))
  x$row_id <- seq_len(nrow(x))
  x
}
