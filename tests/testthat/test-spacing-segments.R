# Segment offsets: percentile, typed offsets and the segment table.

# Nine days of half-hourly readings, one sensor offset by -0.5 cm/hr, with a
# zero-flow break on day 4 and day 7 (three segments). The second segment has
# one low outlier.
segment_example <- function() {
  times <- as.POSIXct("2024-10-01 00:00", tz = "UTC") + (0:431) * 1800
  hour <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60
  vh <- -0.5 + 6 * pmax(0, sin(pi * (hour - 6) / 12)) + 0.01 * sin(seq_along(times))
  vh[which(times == as.POSIXct("2024-10-05 03:00", tz = "UTC"))] <- -3
  d <- data.frame(datetime = rep(times, 2), pulse_id = rep(seq_along(times), 2),
                  method = "HRM", sensor_position = rep(c("outer", "inner"), each = length(times)),
                  vh_raw_cm_hr = c(vh, vh + 0.2))
  x <- sapflow(velocity = d, probe = "symmetrical", wood = "eucalyptus",
              site = list(tz = "UTC"))
  find_zero_flow(x, approach = "manual", dates = as.Date(c("2024-10-04", "2024-10-07")))
}

test_that("the default keeps each segment's lowest reading and lists the segments", {
  x <- segment_example()
  y <- correct_spacing(x, model = "segment", math = "linear")
  seg <- y$tree$spacing$segments
  expect_identical(nrow(seg), 6L)
  expect_identical(seg$segment, rep(1:3, 2))
  expect_identical(seg$sensor_position, rep(c("outer", "inner"), each = 3))
  expect_true(all(seg$percentile == 0))
  expect_equal(seg$offset, round(seg$minimum, 1))
  # The outlier sets the outer sensor's second segment.
  expect_equal(seg$offset[seg$sensor_position == "outer"], c(-0.5, -3, -0.5))
  expect_identical(sum(seg$n_readings[seg$sensor_position == "outer"]), 432L)
})

test_that("a low percentile sets the outlier aside", {
  x <- segment_example()
  y <- correct_spacing(x, model = "segment", math = "linear", segment_percentile = 5)
  seg <- y$tree$spacing$segments
  expect_equal(seg$offset[seg$sensor_position == "outer"], c(-0.5, -0.5, -0.5))
  expect_equal(seg$offset[seg$sensor_position == "inner"], c(-0.3, -0.3, -0.3))
  # One percentile per segment.
  z <- correct_spacing(x, model = "segment", math = "linear",
                       segment_percentile = c(0, 5, 0))
  expect_equal(z$tree$spacing$segments$offset[1:3], c(-0.5, -0.5, -0.5))
  expect_true(any(grepl("segment_percentile = c(0, 5, 0)", write_script(z), fixed = TRUE)))
})

test_that("a typed offset replaces the calculated one for its segment only", {
  x <- segment_example()
  y <- correct_spacing(x, model = "segment", math = "linear",
                       segment_offsets = list(outer = c(NA, -0.45, NA)))
  seg <- y$tree$spacing$segments
  out <- seg[seg$sensor_position == "outer", ]
  expect_equal(out$calculated, c(-0.5, -3, -0.5))
  expect_equal(out$manual, c(NA, -0.45, NA))
  expect_equal(out$offset, c(-0.5, -0.45, -0.5))
  expect_equal(seg$offset[seg$sensor_position == "inner"], seg$calculated[seg$sensor_position == "inner"])
  v <- velocity(y)
  in_seg2 <- v$sensor_position == "outer" & v$datetime > as.POSIXct("2024-10-04", tz = "UTC") &
    v$datetime <= as.POSIXct("2024-10-07", tz = "UTC")
  expect_equal(unique(v$zero_offset_cm_hr[in_seg2]), -0.45)
  expect_equal(v$vh_spacing_cm_hr[in_seg2], v$vh_raw_cm_hr[in_seg2] + 0.45)

  # Burgess offsets are rounded to its 0.1 cm/hr table.
  b <- correct_spacing(x, model = "segment", math = "burgess",
                       segment_offsets = list(outer = c(NA, -0.44, NA)))
  expect_equal(b$tree$spacing$segments$offset[2], -0.4)
})

test_that("segment settings are checked", {
  x <- segment_example()
  expect_error(correct_spacing(x, segment_percentile = c(1, 2)), "one per segment \\(3\\)")
  expect_error(correct_spacing(x, segment_percentile = -1), "from 0")
  expect_error(correct_spacing(x, segment_offsets = list(outer = c(NA, 1))),
               "one value per segment \\(3\\)")
  expect_error(correct_spacing(x, segment_offsets = list(middle = c(NA, 1, NA))),
               "named by sensor")
  expect_warning(correct_spacing(x, model = "gradient", math = "linear", segment_percentile = 5),
                 "only used by the segment model")
})

test_that("the percentile setting comes from the configuration", {
  x <- segment_example()
  x$config$spacing$segment_percentile <- 5
  y <- correct_spacing(x, model = "segment", math = "linear")
  expect_equal(y$tree$spacing$segments$offset[2], -0.5)
})
