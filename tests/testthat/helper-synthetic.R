# Synthetic heat pulse traces with known answers, from the finite-pulse line
# source solution with convection (Marshall 1958):
#   rise(x, t) = integral over s in [0, min(t, t0)] of
#                exp(-(x - V (t - s))^2 / (4 k (t - s))) / (t - s) ds
# x is the needle position (cm, + downstream, - upstream), V the heat velocity
# (cm/s), k the thermal diffusivity (cm^2/s), t0 the pulse duration (s).

synthetic_rise <- function(t, x, v_cm_s, k, t0, n_steps = 400) {
  s <- (seq_len(n_steps) - 0.5) * t0 / n_steps
  tau <- outer(t, s, "-")
  g <- ifelse(tau > 0, exp(-(x - v_cm_s * tau)^2 / (4 * k * pmax(tau, 1e-9))) /
                pmax(tau, 1e-9), 0)
  rowSums(g) * t0 / n_steps
}

# One record per pulse: `pre` seconds before the pulse, `post` after, at `dt`.
synthetic_pulses <- function(v_cm_hr, x_down = 0.5, x_up = 0.5, k = 0.0025,
                             t0 = 2, dt = 1, pre = 30, post = 150,
                             start = as.POSIXct("2024-10-01 00:00", tz = "UTC"),
                             interval = 1800, noise_sd = 0, seed = 1,
                             amplitude = 25) {
  set.seed(seed)
  t <- seq(-pre, post - dt, by = dt)
  per_pulse <- lapply(seq_along(v_cm_hr), function(i) {
    v <- v_cm_hr[i] / 3600
    rise_d <- amplitude * synthetic_rise(t, x_down, v, k, t0)
    rise_u <- amplitude * synthetic_rise(t, -x_up, v, k, t0)
    n <- length(t)
    data.frame(
      datetime = start + (i - 1) * interval + t + pre,
      pulse_id = i,
      do = 20 + rise_d + stats::rnorm(n, sd = noise_sd),
      di = 21 + rise_d + stats::rnorm(n, sd = noise_sd),
      uo = 20 + rise_u + stats::rnorm(n, sd = noise_sd),
      ui = 21 + rise_u + stats::rnorm(n, sd = noise_sd)
    )
  })
  do.call(rbind, per_pulse)
}

# A diurnal velocity series: zero from 00:00 to 06:00, a daytime hump.
diurnal_velocity <- function(days = 3, peak = 20) {
  hour <- (seq_len(days * 48) - 1) %% 48 / 2
  ifelse(hour >= 6 & hour <= 18, peak * sin((hour - 6) / 12 * pi), 0)
}
