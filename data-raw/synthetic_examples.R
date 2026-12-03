# data-raw/synthetic_examples.R
#
# Builds every example file the package ships, and the import test fixtures,
# from invented values: nothing here comes from field measurements. Heat pulse
# traces come from the finite-pulse line-source solution with convection
# (Marshall 1958) driven by a made-up heat velocity, so the true velocity of
# every pulse is known (data-raw/synthetic_example_truth.csv). The file layouts
# copy the real logger exports byte for byte so the readers are exercised.
#
#   inst/extdata/Sample_Meteorological_Data.txt  10 days of spring weather
#   inst/extdata/Sample_HeatPulse_Data.txt.gz    480 pulse slots, ICT JSON (gzipped)
#   inst/extdata/Sample_Vine_7mm.csv             8 night pulses, Sap Flow Tool
#   tests/testthat/fixtures/import/*             weather, dendrometer, SFM1
#                                                and vine import fixtures
#   data/example_heat_pulse.rda, data/example_weather.rda
#
# inst/extdata/Sample_Wood_Config.yml is a hand-written, invented tree.
# Drafted by the Antigravity CLI from a spec and reviewed.
#
# Run from the package root: Rscript data-raw/synthetic_examples.R


set.seed(20241101L)

out_ext <- "inst/extdata"
out_fix <- "tests/testthat/fixtures/import"

dir.create(out_ext, recursive = TRUE, showWarnings = FALSE)
dir.create(out_fix, recursive = TRUE, showWarnings = FALSE)
dir.create("data-raw", recursive = TRUE, showWarnings = FALSE)

# dendro_daily_shape(): the daily stem cycle shared with the test fixtures.
source("tests/testthat/helper-tomst-fixture.R")

# ------------------------------------------------------------------------------
# Physics and signal-processing helpers
# ------------------------------------------------------------------------------

synthetic_rise <- function(t, x, v_cm_s, k, t0, n_steps = 200) {
  s <- (seq_len(n_steps) - 0.5) * t0 / n_steps
  tau <- outer(t, s, "-")
  g <- ifelse(tau > 0, exp(-(x - v_cm_s * tau)^2 / (4 * k * pmax(tau, 1e-9))) /
                pmax(tau, 1e-9), 0)
  rowSums(g) * t0 / n_steps
}

# Scale amplitude so zero-flow peak downstream temperature rise equals target_c.
scale_amplitude <- function(target_c, x, k, t0) {
  t_est <- x^2 / (4 * k) + t0 / 2
  peak <- stats::optimize(
    f = function(t) synthetic_rise(t, x = x, v_cm_s = 0, k = k, t0 = t0),
    interval = c(max(0.1, t_est * 0.2), t_est * 3 + t0),
    maximum = TRUE
  )$objective
  target_c / peak
}

calc_vpd_kpa <- function(temp_c, rh_pct) {
  0.6108 * exp(17.27 * temp_c / (temp_c + 237.3)) * (1 - rh_pct / 100)
}

# Smooth half-cosine interpolation between consecutive knots.
cosine_interp <- function(x, kx, ky) {
  idx <- findInterval(x, kx, rightmost.closed = TRUE)
  u <- (x - kx[idx]) / (kx[idx + 1L] - kx[idx])
  w <- 0.5 * (1 - cos(pi * u))
  ky[idx] + (ky[idx + 1L] - ky[idx]) * w
}

# Causal running mean with constant front padding to avoid leading NAs.
causal_running_mean <- function(x, width = 3L) {
  padded <- c(rep(x[1L], width - 1L), x)
  out <- stats::filter(padded, rep(1 / width, width), sides = 1L)
  as.numeric(out)[-seq_len(width - 1L)]
}

# Exponential smoothing filter with specified time step and time constant.
exp_smooth <- function(x, dt_min = 10, tau_min = 90) {
  alpha <- 1 - exp(-dt_min / tau_min)
  out <- stats::filter(alpha * x, 1 - alpha, method = "recursive", init = x[1L])
  as.numeric(out)
}

# Centred running mean over available points near boundaries.
centred_running_mean <- function(x, width = 144L) {
  n <- length(x)
  half <- width %/% 2L
  vapply(seq_len(n), function(i) {
    mean(x[max(1L, i - half):min(n, i + half)])
  }, numeric(1L))
}

# Cross-platform day-first timestamp without leading zeroes on day or hour.
format_dayfirst_dt <- function(dt) {
  lt <- as.POSIXlt(dt, tz = "UTC")
  sprintf(
    "%d/%02d/%04d %d:%02d",
    lt$mday,
    lt$mon + 1L,
    lt$year + 1900L,
    lt$hour,
    lt$min
  )
}

# Fixed-decimal formatting that normalises negative zero to positive zero.
fmt_fixed <- function(x, digits) {
  sprintf(paste0("%.", digits, "f"), round(x, digits) + 0)
}

write_bom_weather <- function(df, path) {
  header <- enc2utf8(
    "Date_Time,Air Temperature_\u00b0C ,Relative Humidity_%,Atmospheric Pressure_kPa"
  )
  body <- paste0(
    format_dayfirst_dt(df$datetime), ",",
    as.character(round(df$air_temp_c, 2)), ",",
    as.character(round(df$relative_humidity, 2)), ",",
    as.character(round(df$pressure_kpa, 2))
  )
  lines <- enc2utf8(c(header, body))
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  invisible(path)
}

# ------------------------------------------------------------------------------
# Part 1. Ten days of synthetic Perth spring weather
# ------------------------------------------------------------------------------

build_weather_knots <- function(daily, calm_days, pre_anchor, post_anchor) {
  kh <- pre_anchor$h
  kt <- pre_anchor$t
  krh <- pre_anchor$rh
  n_days <- nrow(daily)
  for (d in seq_len(n_days)) {
    h0 <- (d - 1) * 24
    if (d %in% calm_days) {
      # Hold calm, humid nights flat between 00:00 and 06:00 for low vapour demand.
      rh_calm <- if (d == 2L) 98.8 else 98.3
      kh <- c(kh, h0, h0 + 6.0, h0 + 14.5)
      kt <- c(kt, daily$t_min[d] + 0.08, daily$t_min[d], daily$t_max[d])
      krh <- c(krh, rh_calm, rh_calm, daily$rh_min[d])
    } else {
      kh <- c(kh, h0 + 5.5, h0 + 14.5)
      kt <- c(kt, daily$t_min[d], daily$t_max[d])
      krh <- c(krh, daily$rh_max[d], daily$rh_min[d])
    }
  }
  list(
    h = c(kh, post_anchor$h),
    t = c(kt, post_anchor$t),
    rh = c(krh, post_anchor$rh)
  )
}

make_weather <- function() {
  dt <- seq(
    from = as.POSIXct("2024-11-01 00:00:00", tz = "UTC"),
    by = 600,
    length.out = 1440L
  )
  daily <- data.frame(
    date = as.Date(sprintf("2024-11-%02d", 1:10)),
    t_min = c(13.1, 15.9, 11.1, 10.2, 13.8, 10.2, 7.1, 12.2, 12.3, 8.9),
    t_max = c(28.6, 22.3, 22.3, 21.7, 21.9, 21.2, 21.1, 23.2, 22.3, 23.0),
    rh_min = c(31, 60, 47, 57, 58, 44, 45, 55, 49, 48),
    rh_max = c(99, 99, 91, 94, 95, 88, 92, 94, 79, 92)
  )
  knots <- build_weather_knots(
    daily = daily,
    calm_days = c(2L, 10L),
    pre_anchor = list(h = -9.5, t = 22.5, rh = 40),
    post_anchor = list(h = 245.5, t = 10.5, rh = 92)
  )
  hours <- as.numeric(difftime(dt, dt[1L], units = "hours"))
  temp_base <- cosine_interp(hours, knots$h, knots$t)
  rh_base <- cosine_interp(hours, knots$h, knots$rh)

  lt <- as.POSIXlt(dt, tz = "UTC")
  hr_of_day <- lt$hour + lt$min / 60
  rec_date <- as.Date(dt, tz = "UTC")
  is_calm <- rec_date %in% as.Date(c("2024-11-02", "2024-11-10")) &
    hr_of_day >= 0 & hr_of_day <= 6

  n <- length(dt)
  air_temp <- temp_base + stats::rnorm(n, 0, 0.12)
  rh <- rh_base + stats::rnorm(n, 0, 0.8)

  # Keep calm-night temperature change below 0.3 C and RH within 97.5 to 99.5%.
  n_calm <- sum(is_calm)
  calm_t_noise <- pmin(pmax(stats::rnorm(n_calm, 0, 0.03), -0.06), 0.06)
  air_temp[is_calm] <- temp_base[is_calm] + calm_t_noise
  rh[is_calm] <- pmin(
    pmax(rh_base[is_calm] + stats::rnorm(n_calm, 0, 0.25), 97.5),
    99.5
  )
  rh <- pmin(pmax(rh, 0), 100)

  p_slow <- 101.4 - 0.36 * cos(2 * pi * hours / 240)
  p_tide <- 0.08 * cos(2 * pi * (hours - 10) / 12)
  pressure <- pmin(pmax(p_slow + p_tide + stats::rnorm(n, 0, 0.01), 100.9), 101.9)

  data.frame(
    datetime = dt,
    air_temp_c = air_temp,
    relative_humidity = rh,
    pressure_kpa = pressure
  )
}

# ------------------------------------------------------------------------------
# Part 2. Synthetic ICT SFM1 raw heat pulse traces
# ------------------------------------------------------------------------------

simulate_heat_velocities <- function(slots, slot_weather) {
  vpd <- calc_vpd_kpa(slot_weather$air_temp_c, slot_weather$relative_humidity)
  lt <- as.POSIXlt(slots, tz = "UTC")
  hr <- lt$hour + lt$min / 60
  slot_date <- as.Date(slots, tz = "UTC")
  n <- length(slots)

  # Broad, flat-topped days: demand saturates and the cap below (Peclet < 1)
  # takes the top off, as HRM does in the field.
  light <- ifelse(
    hr > 5.5 & hr < 19.5,
    pmax(0, sin(pi * (hr - 5.5) / 14))^0.5,
    0
  )
  vh_day <- causal_running_mean(23.0 * light * (1 - exp(-vpd / 0.9)), width = 3L)

  in_refill <- hr >= 19.5 | hr <= 1.5
  hrs_refill <- ifelse(hr >= 19.5, hr - 19.5, hr + 4.5)
  vh_refill <- ifelse(in_refill, 0.4 * vpd * pmax(0, 1 - hrs_refill / 6), 0)

  is_predawn <- hr >= 2 & hr <= 5.5
  is_calm_date <- slot_date %in% as.Date(c("2024-11-02", "2024-11-10"))
  vh_predawn <- ifelse(is_predawn & !is_calm_date, stats::runif(n, 0, 0.5), 0)

  vh_outer <- pmin(
    vh_day + vh_refill + vh_predawn + stats::rnorm(n, 0, 0.12),
    16.2 + stats::rnorm(n, 0, 0.1)
  )
  vh_inner <- 0.015 * vh_outer + stats::rnorm(n, 0, 0.03)
  list(vh_outer = vh_outer, vh_inner = vh_inner)
}

compute_stem_baselines <- function(weather, slot_idx) {
  smoothed_air <- exp_smooth(weather$air_temp_c, dt_min = 10, tau_min = 90)
  daily_mean <- centred_running_mean(weather$air_temp_c, width = 144L)
  outer_all <- daily_mean + 0.55 * (smoothed_air - daily_mean)
  inner_all <- daily_mean + 0.35 * (smoothed_air - daily_mean) + 0.45

  outer <- outer_all[slot_idx]
  inner <- inner_all[slot_idx]
  n <- length(outer)
  rate_outer <- c(diff(outer), outer[n] - outer[n - 1L]) / 1800
  rate_inner <- c(diff(inner), inner[n] - inner[n - 1L]) / 1800
  list(
    outer = outer,
    inner = inner,
    rate_outer = rate_outer,
    rate_inner = rate_inner
  )
}

format_heatpulse_record <- function(start_time, bv, bt, do_v, di_v, uo_v, ui_v) {
  hdr <- sprintf(
    '[{"date":"%s","bv":%.2f,"bc":15.00,"bt":%.2f,"ep":0,"ev":0.00,"ec":0.00,',
    format(start_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    round(bv, 2),
    round(bt, 2)
  )
  samples <- paste(
    sprintf(
      '{"do":%.3f,"di":%.3f,"uo":%.3f,"ui":%.3f}',
      round(do_v, 3),
      round(di_v, 3),
      round(uo_v, 3),
      round(ui_v, 3)
    ),
    collapse = ","
  )
  paste0(hdr, samples, ",")
}

generate_heatpulse_data <- function(weather, out_path, truth_path) {
  slots <- seq(
    from = as.POSIXct("2024-11-01 00:00:00", tz = "UTC"),
    by = 1800,
    length.out = 480L
  )
  n_slots <- length(slots)
  is_missing <- slots == as.POSIXct("2024-11-10 21:30:00", tz = "UTC")
  slot_idx <- match(slots, weather$datetime)
  slot_weather <- weather[slot_idx, , drop = FALSE]

  vel <- simulate_heat_velocities(slots, slot_weather)
  stems <- compute_stem_baselines(weather, slot_idx)

  k <- 0.0025
  t0 <- 2
  x_od <- 0.500
  x_ou <- 0.535
  x_id <- 0.500
  x_iu <- 0.530
  amp_outer <- scale_amplitude(0.80, x = x_od, k = k, t0 = t0)
  amp_inner <- scale_amplitude(0.76, x = x_id, k = k, t0 = t0)

  jitter <- c(0L, sample(c(0L, 1L), n_slots - 1L, replace = TRUE))
  record_start <- slots + jitter
  bv <- seq(4.04, 3.98, length.out = n_slots) + stats::rnorm(n_slots, 0, 0.005)
  bt <- slot_weather$air_temp_c - 1.5 + stats::rnorm(n_slots, 0, 0.3)

  sample_i <- 0:139
  t_pulse <- sample_i - 39
  keep_idx <- which(!is_missing)
  records <- character(length(keep_idx))

  for (m in seq_along(keep_idx)) {
    j <- keep_idx[m]
    v_out <- vel$vh_outer[j] / 3600
    v_in <- vel$vh_inner[j] / 3600

    base_do <- stems$outer[j] + stems$rate_outer[j] * sample_i
    base_di <- stems$inner[j] + stems$rate_inner[j] * sample_i
    base_uo <- base_do - 0.008
    base_ui <- base_di - 0.008

    do_v <- base_do + amp_outer * synthetic_rise(t_pulse, x_od, v_out, k, t0) +
      stats::rnorm(140L, 0, 0.0015)
    uo_v <- base_uo + amp_outer * synthetic_rise(t_pulse, -x_ou, v_out, k, t0) +
      stats::rnorm(140L, 0, 0.0015)
    di_v <- base_di + amp_inner * synthetic_rise(t_pulse, x_id, v_in, k, t0) +
      stats::rnorm(140L, 0, 0.0015)
    ui_v <- base_ui + amp_inner * synthetic_rise(t_pulse, -x_iu, v_in, k, t0) +
      stats::rnorm(140L, 0, 0.0015)

    records[m] <- format_heatpulse_record(
      record_start[j], bv[j], bt[j], do_v, di_v, uo_v, ui_v
    )
  }

  full_text <- paste(records, collapse = "")
  con <- file(out_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeChar(full_text, con, eos = NULL, useBytes = TRUE)

  truth <- data.frame(
    slot_time = slots,
    vh_outer = round(vel$vh_outer, 4),
    vh_inner = round(vel$vh_inner, 4),
    missing = is_missing
  )
  utils::write.csv(truth, truth_path, row.names = FALSE)
  invisible(truth)
}

# ------------------------------------------------------------------------------
# Part 3. Synthetic grapevine traces at 7 mm spacing (3 Hz)
# ------------------------------------------------------------------------------

format_vine_timestamps <- function(ms_of_day) {
  ms <- ms_of_day %% 1000L
  sec_total <- ms_of_day %/% 1000L
  sec <- sec_total %% 60L
  min_total <- sec_total %/% 60L
  mins <- min_total %% 60L
  hrs <- min_total %/% 60L
  sprintf("09/07/2013 %02d:%02d:%02d.%03d", hrs, mins, sec, ms)
}

generate_vine_7mm <- function(paths) {
  k <- 0.0045
  x <- 0.7
  t0 <- 2
  n_pulses <- 8L
  n_samp <- 434L
  amp_outer <- scale_amplitude(1.13, x = x, k = k, t0 = t0)
  amp_inner <- scale_amplitude(1.10, x = x, k = k, t0 = t0)

  vh_outer <- -0.25 + stats::rnorm(n_pulses, 0, 0.05)
  vh_inner <- -0.10 + stats::rnorm(n_pulses, 0, 0.05)
  jitter_s <- c(0L, sample(0:2, n_pulses - 1L, replace = TRUE))

  sample_i <- 0:(n_samp - 1L)
  t_pulse <- sample_i * 0.333 - 36.63

  header <- c(
    "Exported from Sap Flow Tool (1.6.0) on 01/12/2026 at 9:00 AM",
    paste0(
      "date time,DOY,Example Vine (SFM0TEST),Example Vine (SFM0TEST),",
      "Example Vine (SFM0TEST),Example Vine (SFM0TEST),"
    ),
    paste0(
      "dd/MM/yyyy hh:mm:ss.zzz,DOY,0_OuterDownstream(DegC),",
      "1_OuterUpstream(DegC),2_InnerDownstream(DegC),3_InnerUpstream(DegC),"
    )
  )

  blocks <- vector("list", n_pulses)
  for (p in seq_len(n_pulses)) {
    start_ms <- 7000L + ((p - 1L) * 1800L + jitter_s[p]) * 1000L
    ms_of_day <- start_ms + sample_i * 333L
    elapsed_min <- (ms_of_day - 7000L) / 60000

    v_out <- vh_outer[p] / 3600
    v_in <- vh_inner[p] / 3600
    cooling <- 0.0015 * elapsed_min

    do_v <- 6.743 - cooling + amp_outer * synthetic_rise(t_pulse, x, v_out, k, t0) +
      stats::rnorm(n_samp, 0, 0.00012)
    uo_v <- 6.761 - cooling + amp_outer * synthetic_rise(t_pulse, -x, v_out, k, t0) +
      stats::rnorm(n_samp, 0, 0.00012)
    di_v <- 7.078 - cooling + amp_inner * synthetic_rise(t_pulse, x, v_in, k, t0) +
      stats::rnorm(n_samp, 0, 0.00012)
    ui_v <- 7.171 - cooling + amp_inner * synthetic_rise(t_pulse, -x, v_in, k, t0) +
      stats::rnorm(n_samp, 0, 0.00012)

    blocks[[p]] <- sprintf(
      "%s,190,%.9g,%.9g,%.9g,%.9g,",
      format_vine_timestamps(ms_of_day),
      do_v, uo_v, di_v, ui_v
    )
  }

  lines <- c(header, unlist(blocks, use.names = FALSE))
  for (p in paths) {
    con <- file(p, open = "wb")
    writeLines(lines, con, sep = "\n", useBytes = TRUE)
    close(con)
  }
  invisible(paths)
}

# ------------------------------------------------------------------------------
# Part 4. Small synthetic import test fixtures
# ------------------------------------------------------------------------------

generate_fixture_weather <- function(path) {
  dt <- seq(
    from = as.POSIXct("2026-08-03 13:40:00", tz = "UTC"),
    by = 600,
    length.out = 432L
  )
  daily <- data.frame(
    t_min = c(8.6, 8.2, 9.1, 8.8),
    t_max = c(19.4, 18.8, 19.6, 19.1),
    rh_min = c(48, 52, 46, 50),
    rh_max = c(93, 94, 91, 92)
  )
  knots <- build_weather_knots(
    daily = daily,
    calm_days = integer(0L),
    pre_anchor = list(h = -9.5, t = 18.5, rh = 52),
    post_anchor = list(h = 101.5, t = 8.9, rh = 92)
  )
  origin <- as.POSIXct("2026-08-03 00:00:00", tz = "UTC")
  hours <- as.numeric(difftime(dt, origin, units = "hours"))
  n <- length(dt)

  air_temp <- pmin(
    pmax(cosine_interp(hours, knots$h, knots$t) + stats::rnorm(n, 0, 0.12), 8),
    20
  )
  rh <- pmin(
    pmax(cosine_interp(hours, knots$h, knots$rh) + stats::rnorm(n, 0, 0.8), 45),
    95
  )
  pressure <- 101.85 + 0.24 * sin(2 * pi * seq_len(n) / n) +
    0.06 * cos(2 * pi * (hours - 10) / 12) + stats::rnorm(n, 0, 0.01)
  pressure <- pmin(pmax(pressure, 101.5), 102.2)

  df <- data.frame(
    datetime = dt,
    air_temp_c = air_temp,
    relative_humidity = rh,
    pressure_kpa = pressure
  )
  write_bom_weather(df, path)
}

make_tomst_tree <- function(tree_name, v1_start, base_dendro, temp_offset) {
  n <- 288L
  dt_utc <- seq(
    from = as.POSIXct("2026-08-01 16:00:00", tz = "UTC"),
    by = 900,
    length.out = n
  )
  dt_local <- dt_utc + 8 * 3600
  hrs_elapsed <- as.numeric(difftime(dt_local, dt_local[1L], units = "hours"))
  tod <- hrs_elapsed %% 24
  days_elapsed <- hrs_elapsed / 24

  temp <- 14.0 + temp_offset - 5.2 * cos(2 * pi * (tod - 5.5) / 24) +
    stats::rnorm(n, 0, 0.15)
  temp <- round(pmin(pmax(temp, 8), 20), 4)

  # Stem largest at about 08:00 and smallest at about 17:00 local time, as in
  # the real eucalypt records (see dendro_daily_shape()).
  dendro_cycle <- 25 * dendro_daily_shape(tod)
  v7 <- as.integer(round(
    base_dendro + dendro_cycle + 3 * days_elapsed + stats::rnorm(n, 0, 1.0)
  ))

  data.frame(
    Tree = rep(tree_name, n),
    V1 = seq.int(from = v1_start, length.out = n),
    V2 = format(dt_utc, "%Y.%m.%d %H:%M", tz = "UTC"),
    V3 = rep(50L, n),
    V4 = temp,
    V5 = rep(-200L, n),
    V6 = rep(-200L, n),
    V7 = v7,
    V8 = rep(206L, n),
    V9 = rep(0L, n),
    V10 = rep(NA, n),
    date = format(dt_local, "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    stringsAsFactors = FALSE
  )
}

generate_fixture_dendro <- function(path) {
  df <- rbind(
    make_tomst_tree("tree_a", v1_start = 1954L, base_dendro = 40, temp_offset = 0.0),
    make_tomst_tree("tree_b", v1_start = 3120L, base_dendro = 1150, temp_offset = -0.3)
  )
  utils::write.csv(df, path, row.names = FALSE)
  invisible(path)
}

compute_sfm1_channel <- function(vh, rise_tu, baseline) {
  ratio_raw <- exp(vh * 0.5 / (0.0025 * 3600))
  rise_td <- rise_tu * ratio_raw
  max_tu <- baseline + rise_tu
  max_td <- baseline + rise_td

  ratio <- round(ratio_raw, 3)
  uncorr <- round((0.0025 / 0.5) * log(ratio) * 3600, 3) + 0
  corr <- round(uncorr * 1.112, 3) + 0
  sap_flow <- round(corr * 0.01, 3) + 0

  list(
    uncorr = uncorr,
    corr = corr,
    sap_flow = sap_flow,
    max_td = round(max_td, 3),
    max_tu = round(max_tu, 3),
    rise_td = round(rise_td, 3),
    rise_tu = round(rise_tu, 3),
    ratio = ratio
  )
}

generate_fixture_sfm1 <- function(path) {
  if (!file.exists(path)) {
    stop("Existing SFM1 fixture file not found: ", path)
  }
  old_size <- file.info(path)$size
  raw_old <- readBin(path, what = "raw", n = old_size)
  has_crlf <- length(raw_old) >= 2L &&
    any(raw_old[-length(raw_old)] == as.raw(0x0d) & raw_old[-1L] == as.raw(0x0a))
  eol <- if (has_crlf) "\r\n" else "\n"
  header_lines <- readLines(path, n = 18L, encoding = "latin1", warn = FALSE)

  n <- 60L
  base_dt <- seq(
    from = as.POSIXct("2028-07-14 17:00:00", tz = "UTC"),
    by = 3600,
    length.out = n
  )
  dt <- base_dt + sample(c(0L, 1L), n, replace = TRUE)
  hr <- as.POSIXlt(dt, tz = "UTC")$hour

  day_shape <- ifelse(hr >= 7 & hr <= 19, sin(pi * (hr - 7) / 12)^1.5, 0)
  vh_out <- pmin(pmax(0.7 + 7.0 * day_shape + stats::rnorm(n, 0, 0.15), 0.5), 8.0)
  vh_in <- pmin(
    pmax(0.35 * sin(2 * pi * (hr - 7) / 24) + stats::rnorm(n, 0, 0.08), -0.6),
    0.6
  )

  base_out <- pmin(
    pmax(26.0 + 0.8 * sin(2 * pi * (hr - 8) / 24) + stats::rnorm(n, 0, 0.04), 25),
    27
  )
  base_in <- pmin(
    pmax(25.8 + 0.6 * sin(2 * pi * (hr - 9) / 24) + stats::rnorm(n, 0, 0.04), 25),
    27
  )
  rise_tu_out <- pmin(
    pmax(1.15 - 0.15 * day_shape + stats::rnorm(n, 0, 0.02), 0.9),
    1.4
  )
  rise_tu_in <- pmin(
    pmax(1.18 + 0.06 * cos(2 * pi * hr / 24) + stats::rnorm(n, 0, 0.02), 0.9),
    1.4
  )

  out_ch <- compute_sfm1_channel(vh_out, rise_tu_out, base_out)
  in_ch <- compute_sfm1_channel(vh_in, rise_tu_in, base_in)

  bv <- pmin(pmax(seq(4.04, 3.99, length.out = n) + stats::rnorm(n, 0, 0.005), 3.98), 4.05)
  bt <- pmin(
    pmax(24.0 + 1.5 * sin(2 * pi * (hr - 8) / 24) + stats::rnorm(n, 0, 0.15), 22.0),
    26.0
  )

  data_lines <- paste(
    format(dt, "%d/%m/%Y", tz = "UTC"),
    format(dt, "%H:%M:%S", tz = "UTC"),
    fmt_fixed(out_ch$uncorr, 3),
    fmt_fixed(in_ch$uncorr, 3),
    fmt_fixed(out_ch$corr, 3),
    fmt_fixed(in_ch$corr, 3),
    fmt_fixed(out_ch$sap_flow, 3),
    fmt_fixed(in_ch$sap_flow, 3),
    fmt_fixed(out_ch$max_td, 3),
    fmt_fixed(out_ch$max_tu, 3),
    fmt_fixed(out_ch$rise_td, 3),
    fmt_fixed(out_ch$rise_tu, 3),
    fmt_fixed(out_ch$ratio, 3),
    fmt_fixed(in_ch$max_td, 3),
    fmt_fixed(in_ch$max_tu, 3),
    fmt_fixed(in_ch$rise_td, 3),
    fmt_fixed(in_ch$rise_tu, 3),
    fmt_fixed(in_ch$ratio, 3),
    "2.68",
    fmt_fixed(bv, 2),
    fmt_fixed(bt, 1),
    "not present ",
    "0",
    "0",
    "",
    sep = ","
  )

  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(c(header_lines, data_lines), con, sep = eol, useBytes = TRUE)
  invisible(path)
}

# ------------------------------------------------------------------------------
# Run full generation pipeline and summarise written files
# ------------------------------------------------------------------------------

path_weather <- file.path(out_ext, "Sample_Meteorological_Data.txt")
path_heatpulse <- file.path(out_ext, "Sample_HeatPulse_Data.txt")
path_truth <- file.path("data-raw", "synthetic_example_truth.csv")
path_vine_ext <- file.path(out_ext, "Sample_Vine_7mm.csv")
path_vine_fix <- file.path(out_fix, "sft_7mm_8pulses.csv")
path_fix_weather <- file.path(out_fix, "weather_bom_dayfirst.csv")
path_fix_dendro <- file.path(out_fix, "dendro_tomst_long.csv")
path_fix_sfm1 <- file.path(out_fix, "sfm1_device.csv")

weather_df <- make_weather()
write_bom_weather(weather_df, path_weather)

truth_df <- generate_heatpulse_data(weather_df, path_heatpulse, path_truth)

# Ship the heat pulse file gzipped (3.4 MB of text otherwise); read_heat_pulse()
# reads compressed files.
path_heatpulse_gz <- paste0(path_heatpulse, ".gz")
local({
  bytes <- readBin(path_heatpulse, "raw", n = file.info(path_heatpulse)$size)
  con <- gzfile(path_heatpulse_gz, "wb", compression = 9)
  on.exit(close(con))
  writeBin(bytes, con)
})
unlink(path_heatpulse)
path_heatpulse <- path_heatpulse_gz
generate_vine_7mm(c(path_vine_ext, path_vine_fix))

generate_fixture_weather(path_fix_weather)
generate_fixture_dendro(path_fix_dendro)
generate_fixture_sfm1(path_fix_sfm1)

written_files <- c(
  path_weather,
  path_heatpulse,
  path_truth,
  path_vine_ext,
  path_vine_fix,
  path_fix_weather,
  path_fix_dendro,
  path_fix_sfm1
)

sizes <- file.info(written_files)$size
cat("Generated synthetic files:\n")
for (i in seq_along(written_files)) {
  cat(sprintf("  %-52s %10.0f bytes\n", written_files[i], sizes[i]))
}

# ------------------------------------------------------------------------------
# The lazy-loaded data() objects
# ------------------------------------------------------------------------------

pkgload::load_all(".", quiet = TRUE)

example_heat_pulse <- read_heat_pulse_data(path_heatpulse, validate_data = TRUE,
                                           show_progress = FALSE)
example_heat_pulse$metadata$file_path <- "inst/extdata/Sample_HeatPulse_Data.txt.gz"
example_heat_pulse$metadata$file_name <- "Sample_HeatPulse_Data.txt.gz"
example_heat_pulse$metadata$import_time <- NULL
example_heat_pulse$metadata$r_version <- NULL

example_weather <- suppressMessages(read_weather_data(path_weather, confirm = FALSE,
                                                      timezone = "Australia/Perth"))
attr(example_weather, "source_file") <- "inst/extdata/Sample_Meteorological_Data.txt"
attr(example_weather, "import_time") <- NULL

save(example_heat_pulse, file = "data/example_heat_pulse.rda", compress = "xz")
save(example_weather, file = "data/example_weather.rda", compress = "xz")
cat("  data/example_heat_pulse.rda, data/example_weather.rda\n")
