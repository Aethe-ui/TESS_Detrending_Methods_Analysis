elapsed_days <- function(time) {
  stopifnot(is.numeric(time), length(time)>0L, all(is.finite(time)))
  time - min(time)
}

valid_scale <- function(x) {
  stopifnot(is.numeric(x), length(x)==1, is.finite(x), x>0)
}

generate_linear_drift <- function(time, amplitude=.003) {
  valid_scale(amplitude)
  t <- elapsed_days(time)
  stopifnot(max(t)>0)
  -amplitude*t/max(t)
}

generate_ramp_drift <- function(time, segment, amplitude=.004, tau=.3) {
  valid_scale(amplitude)
  valid_scale(tau)
  stopifnot(length(time)==length(segment), setequal(segment,1:2), all(is.finite(time)))
  d <- numeric(length(time))
  i <- segment==2
  d[i] <- -amplitude*exp(-elapsed_days(time[i])/tau)
  d
}

generate_sine_drift <- function(time, amplitude, period_days) {
  valid_scale(amplitude)
  valid_scale(period_days)
  amplitude*sin(2*pi*elapsed_days(time)/period_days)
}
