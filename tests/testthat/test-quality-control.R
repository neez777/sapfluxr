golden_velocity <- function() {
  suppressWarnings(calc_velocity(golden_sapflow(),
                                 methods = c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu")))
}

test_that("flag_quality() flags the same rows as legacy", {
  legacy <- golden_stage("qc_flags")
  x <- flag_quality(golden_velocity())
  m <- match_legacy_rows(velocity(x), legacy)

  legacy_outlier <- m$legacy$quality_flag == "DATA_OUTLIER"
  new_outlier <- grepl("outlier|rapid_change", m$new$flag_reason)
  expect_true(all(m$new$quality_flag[new_outlier] == "SUSPECT"))
  # Everything flagged was flagged by 0.9.3 as well.
  expect_false(any(new_outlier & !legacy_outlier))
  expect_identical(m$new$quality_flag[!legacy_outlier] == "OK",
                   m$legacy$quality_flag[!legacy_outlier] == "OK")

  # 0.9.3 compared each reading with the one before it, even when that one
  # had just been flagged, so it also flagged the reading after a spike. Only
  # those readings are now left unflagged.
  v <- velocity(x)
  v <- v[order(v$method, v$sensor_position, v$datetime), ]
  same_series <- c(FALSE, v$method[-1] == v$method[-nrow(v)] &
                     v$sensor_position[-1] == v$sensor_position[-nrow(v)])
  after_flag <- same_series & c(FALSE, grepl("outlier|rapid_change", v$flag_reason[-nrow(v)]))
  key <- function(d) paste(d$datetime, d$method, d$sensor_position)
  dropped <- m$new[legacy_outlier & !new_outlier, ]
  expect_gt(nrow(dropped), 0)
  expect_true(all(key(dropped) %in% key(v[after_flag, ])))
  expect_identical(steps(x)$step, c("sapflow", "calc_velocity", "flag_quality"))
})

test_that("flag_quality() catches illogical, negative and cross-sensor values", {
  vh <- make_velocity(n = 20, sensors = c("outer", "inner"))
  vh$vh_raw_cm_hr <- 2
  vh$vh_raw_cm_hr[3] <- 600
  vh$vh_raw_cm_hr[5] <- -0.5
  x <- flag_quality(sapflow(velocity = vh), outlier_window = 3)
  v <- velocity(x)
  # flagged extreme_velocity on import, then escalated
  expect_identical(v$flag_reason[v$pulse_id == 3 & v$sensor_position == "outer"],
                   "extreme_velocity;illogical_value")
  expect_identical(v$quality_flag[v$pulse_id == 3 & v$sensor_position == "outer"], "ERROR")
  expect_identical(v$flag_reason[v$pulse_id == 5 & v$sensor_position == "outer"],
                   "negative_velocity")

  y <- flag_quality(sapflow(velocity = vh), flag_negative = FALSE, hard_max = 1000)
  expect_false(any(grepl("negative|illogical", velocity(y)$flag_reason)))
})

test_that("fill_gaps() interpolates the same values as legacy", {
  legacy <- golden_stage("qc_interpolate")
  x <- fill_gaps(flag_quality(golden_velocity()))
  v <- velocity(x)
  m <- match_legacy_rows(v, legacy)

  interpolated <- m$legacy$quality_flag == "INTERPOLATED"
  filled <- !is.na(m$new$vh_filled_cm_hr)
  expect_true(all(filled[interpolated]))
  # Legacy also left single readings whose neighbours were a second more than
  # an hour apart; readings are now counted, so those are filled too.
  gaps <- x$tree$filled_gaps
  singles <- gaps[gaps$filled & gaps$n_readings == 1, ]
  extra <- m$new[filled & !interpolated, ]
  expect_true(all(m$legacy$quality_flag[filled & !interpolated] == "LARGE_GAP"))
  expect_true(all(paste(extra$datetime, extra$method, extra$sensor_position) %in%
                    paste(singles$start, singles$method, singles$sensor_position)))
  expect_true(all(gaps$n_readings[gaps$filled] == 1))
  expect_equal(m$new$vh_filled_cm_hr[interpolated], m$legacy$Vh_cm_hr[interpolated],
               tolerance = 1e-10)
  expect_equal(m$new$vh_cm_hr[interpolated], m$legacy$Vh_cm_hr[interpolated],
               tolerance = 1e-10)
  expect_true(all(m$new$quality_flag[interpolated] == "WARNING"))
  expect_true(all(grepl("interpolated", m$new$flag_reason[interpolated])))

  # Readings 0.9.3 flagged only for following a spike are no longer flagged,
  # so they are not part of a gap.
  large <- m$legacy$quality_flag == "LARGE_GAP" & !filled &
    grepl("outlier|rapid_change", m$new$flag_reason)
  expect_true(any(large))
  expect_true(all(grepl("gap_too_long", m$new$flag_reason[large])))

  # The original values are untouched.
  expect_equal(v$vh_raw_cm_hr, velocity(golden_velocity())$vh_raw_cm_hr)
})

test_that("interpolation replaces an outlier's level but keeps its reason", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:19 * 1800,
    pulse_id = 1:20, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(rep(2, 10), 40, rep(2, 9))
  )
  x <- fill_gaps(flag_quality(sapflow(velocity = vh)))
  v <- velocity(x)
  expect_equal(v$vh_cm_hr[11], 2)
  expect_identical(v$quality_flag[11], "WARNING")
  expect_identical(v$flag_reason[11], "outlier;interpolated")
  expect_equal(v$vh_raw_cm_hr[11], 40)
})

velocity_every <- function(values, seconds) {
  data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + (seq_along(values) - 1) * seconds,
    pulse_id = seq_along(values), method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = values
  )
}
hourly_velocity <- function(values) velocity_every(values, 3600)

test_that("one reading is filled, whatever the interval", {
  values <- c(rep(2, 10), NA, rep(4, 5), NA, NA, rep(2, 6))
  for (seconds in c(600, 1800, 3600, 7200)) {
    x <- sapflow(velocity = velocity_every(values, seconds))
    preview <- fill_gaps(x, dry_run = TRUE)
    expect_equal(preview$n_readings, c(1, 2))
    expect_identical(preview$filled, c(TRUE, FALSE))
    expect_identical(preview$outcome, c("filled", "too_long"))

    v <- velocity(fill_gaps(x))
    expect_equal(v$vh_cm_hr[11], 3)
    expect_identical(v$flag_reason[11], "interpolated")
    expect_true(all(is.na(v$vh_cm_hr[17:18])))
    expect_true(all(grepl("gap_too_long", v$flag_reason[17:18])))
  }
  v <- velocity(fill_gaps(x, max_gap_readings = 2))
  expect_equal(v$vh_cm_hr[17:18], c(10 / 3, 8 / 3))
  expect_error(fill_gaps(x, max_gap_readings = 0), "max_gap_readings")
})

test_that("a reading is filled only between two OK readings", {
  vh <- hourly_velocity(c(rep(2, 10), NA, -1, rep(2, 8)))
  x <- flag_quality(sapflow(velocity = vh), check_position = FALSE)
  expect_identical(velocity(x)$flag_reason[12], "negative_velocity")

  # The negative reading is kept, so it cannot anchor the gap before it.
  preview <- fill_gaps(x, dry_run = TRUE)
  expect_identical(preview$outcome, "flagged_neighbour")
  v <- velocity(fill_gaps(x))
  expect_true(is.na(v$vh_cm_hr[11]))
  expect_identical(v$flag_reason[11], "flagged_neighbour")
  expect_identical(v$quality_flag[11], "WARNING")

  # Replacing the negative reading too makes a gap of two.
  preview <- fill_gaps(x, reasons = c("missing_value", "negative_velocity"), dry_run = TRUE)
  expect_identical(preview$outcome, "too_long")
})

test_that("readings are counted by time, not rows", {
  # A stray pulse 30 s after a reading, then one missing reading: a gap of one.
  vh <- hourly_velocity(c(rep(2, 10), NA, NA, rep(4, 8)))
  vh$datetime[11] <- vh$datetime[10] + 30
  vh$datetime[12:20] <- vh$datetime[12:20] - 3600
  v <- velocity(fill_gaps(sapflow(velocity = vh)))
  expect_equal(v$vh_cm_hr[11:12], c(2 + 2 * 30 / 7200, 3))

  # A timestamp absent from the table counts as a missing reading.
  vh <- hourly_velocity(c(rep(2, 10), NA, NA, rep(4, 8)))[-12, ]
  preview <- fill_gaps(sapflow(velocity = vh), dry_run = TRUE)
  expect_equal(preview$n_readings, 2)
  expect_false(preview$filled)
})

test_that("one suspect hourly reading is filled", {
  vh <- hourly_velocity(c(rep(2, 10), 40, rep(2, 9)))
  v <- velocity(fill_gaps(flag_quality(sapflow(velocity = vh), check_position = FALSE)))
  expect_equal(v$vh_cm_hr[11], 2)
  expect_match(v$flag_reason[11], "interpolated")
})

test_that("the reading after a spike is compared with the reading before it", {
  d <- hourly_velocity(c(10, 10.5, 11, 40, 11.5, 12, 12.5))
  v <- velocity(flag_quality(sapflow(velocity = d), max_change = 4,
                             flag_negative = FALSE, check_position = FALSE))
  expect_identical(v$flag_reason[4], "rapid_change")
  expect_identical(v$quality_flag[c(5, 6)], c("OK", "OK"))
  # One reading to fill, at the default gap length.
  expect_equal(velocity(fill_gaps(flag_quality(sapflow(velocity = d), max_change = 4,
                                               flag_negative = FALSE,
                                               check_position = FALSE)))$vh_cm_hr[4], 11.25)

  # A step to a new level flags only the reading where it happened.
  d <- hourly_velocity(c(20, 20, 20, 5, 5.5, 5, 6, 5.5))
  v <- velocity(flag_quality(sapflow(velocity = d), max_change = 4,
                             flag_negative = FALSE, check_position = FALSE))
  expect_identical(which(v$quality_flag != "OK"), 4L)

  # A spike followed by a real drop: the drop is still too fast.
  d <- hourly_velocity(c(12, 12.4, 50.9, 3.9, 4.3, 4.5))
  v <- velocity(flag_quality(sapflow(velocity = d), max_change = 4,
                             flag_negative = FALSE, check_position = FALSE))
  expect_identical(which(v$quality_flag != "OK"), c(3L, 4L))
})

test_that("empty readings are filled only when missing_value is chosen", {
  vh <- hourly_velocity(c(rep(2, 10), NA, rep(4, 9)))
  vh$vh_raw_cm_hr[5] <- 40
  x <- flag_quality(sapflow(velocity = vh), check_position = FALSE)

  # Row 5 is flagged rapid_change; row 6 is compared with row 4, so it passes.
  v <- velocity(fill_gaps(x, reasons = c("outlier", "rapid_change"), max_gap_readings = 2))
  expect_true(is.na(v$vh_cm_hr[11]))
  expect_false(grepl("interpolated|gap_too_long|flagged_neighbour", v$flag_reason[11]))
  expect_equal(v$vh_cm_hr[5], 2)
  expect_identical(nrow(fill_gaps(x, reasons = "outlier", dry_run = TRUE)), 0L)

  # missing_pulse, the name used before 1.0.0's release, means the same.
  v <- velocity(fill_gaps(x, reasons = "missing_pulse"))
  expect_equal(v$vh_cm_hr[11], 3)
  expect_equal(v$vh_cm_hr[5], 40)
})

test_that("the preview says a gap at the end of a series stays empty", {
  vh <- hourly_velocity(c(rep(2, 10), NA))
  preview <- fill_gaps(sapflow(velocity = vh), dry_run = TRUE)
  expect_identical(preview$filled, FALSE)
  expect_identical(preview$outcome, "series_end")
})

test_that("fill_gaps() previews without changing anything", {
  x <- flag_quality(golden_velocity())
  preview <- fill_gaps(x, dry_run = TRUE)
  expect_s3_class(preview, "tbl_df")
  expect_true(all(c("start", "end", "n_readings", "filled", "outcome") %in% names(preview)))
  expect_identical(steps(x)$step, c("sapflow", "calc_velocity", "flag_quality"))
  expect_identical(nrow(fill_gaps(sapflow(velocity = hourly_velocity(rep(2, 5))),
                                  dry_run = TRUE)), 0L)
})

test_that("rerunning flag_quality() undoes gap filling", {
  x <- fill_gaps(flag_quality(golden_velocity()))
  expect_warning(y <- flag_quality(x, max_change = 6), "fill_gaps")
  expect_false("vh_filled_cm_hr" %in% names(velocity(y)))
  expect_false(any(grepl("interpolated", velocity(y)$flag_reason)))
  expect_true(any(grepl("flag_quality\\([^)]*max_change = 6[,)]", one_line(write_script(y)))))
})

test_that("a step across a removed reading is judged per reading, so the gap fills", {
  vh <- c(2, 2.5, 3, 3.5, 4, 4.5, 5, 5.5, 6, 6.5, 40, 12.5, 13, 13.5, 14, 14.5,
          15, 15.5, 16, 16.5, 17)
  d <- data.frame(
    datetime = as.POSIXct("2024-12-16 00:00", tz = "UTC") + (seq_along(vh) - 1) * 1800,
    pulse_id = seq_along(vh), method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = vh
  )
  x <- flag_quality(sapflow(velocity = d), outlier_window = 5, outlier_threshold = 2,
                    max_change = 4, flag_negative = FALSE, check_position = FALSE)
  v <- velocity(x)
  expect_identical(v$flag_reason[11], "outlier")
  # 6.5 to 12.5 over two readings is 3 per reading: not a rapid change.
  expect_identical(v$quality_flag[12], "OK")
  y <- fill_gaps(x)
  expect_equal(velocity(y)$vh_cm_hr[11], 9.5)

  # Without the gap, the same 6 cm/hr step is a rapid change.
  d$vh_raw_cm_hr[11] <- 6.5
  z <- velocity(flag_quality(sapflow(velocity = d), max_change = 4, flag_negative = FALSE,
                             check_position = FALSE))
  expect_identical(z$flag_reason[12], "rapid_change")
})

test_that("rolling outliers match the rule applied one reading at a time", {
  # The rule: mean and SD of the 2 * window + 1 readings around each reading
  # with a full window, missing ones left out; flagged beyond threshold SDs.
  by_reading <- function(v, window, threshold) {
    n <- length(v)
    hits <- integer(0)
    if (n < 2 * window + 1) return(hits)
    for (i in (window + 1):(n - window)) {
      if (is.na(v[i])) next
      w <- v[(i - window):(i + window)]
      w <- w[!is.na(w)]
      if (length(w) < 2) next
      s <- sd(w)
      if (s > 0 && abs(v[i] - mean(w)) / s > threshold) hits <- c(hits, i)
    }
    hits
  }
  set.seed(11)
  v <- rnorm(3000)
  v[sample(3000, 300)] <- NA
  v[sample(3000, 40)] <- 25
  for (w in c(2, 5)) {
    expect_identical(rolling_outliers(v, w, 2.5), by_reading(v, w, 2.5))
  }
})

test_that("rolling outliers skip edges, gaps, flat windows and short series", {
  spike <- c(rep(1, 5), 9, rep(1, 5))
  spike[1:4] <- c(1.1, 0.9, 1.05, 0.95)
  expect_identical(rolling_outliers(spike, 5, 2), 6L)
  # The first and last `window` readings have no full window.
  expect_identical(rolling_outliers(c(50, rep(1, 10)), 5, 2), integer(0))
  # A missing reading is never flagged; nor is anything in a flat window.
  expect_identical(rolling_outliers(c(rep(1, 5), NA, rep(1, 5)), 5, 2), integer(0))
  expect_identical(rolling_outliers(rep(3, 20), 5, 2), integer(0))
  # A window with one reading left has no SD.
  expect_identical(rolling_outliers(c(NA, NA, 5, NA, NA), 2, 1), integer(0))
  expect_identical(rolling_outliers(1:10, 5, 3), integer(0))
  # A fractional window is truncated, as the C++ kernel did.
  expect_identical(rolling_outliers(spike, 5.7, 2), 6L)
})
