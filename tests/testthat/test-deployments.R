# Deployments: one record read from a file, split afterwards at long gaps, a
# change of logger, or break points, whatever kind of data the reader gave.

# The example raw traces with the second half moved 10 days later, so the
# record has a 240.5 h gap between 2024-11-05 23:30 and 2024-11-16 00:00.
gapped_pulses <- function(shift_days = 10) {
  hp <- sapfluxr::example_heat_pulse
  cut <- as.POSIXct("2024-11-06", tz = "UTC")
  shift <- shift_days * 86400
  late <- hp$diagnostics$datetime >= cut
  hp$diagnostics$datetime[late] <- hp$diagnostics$datetime[late] + shift
  late_m <- hp$measurements$datetime >= cut
  hp$measurements$datetime[late_m] <- hp$measurements$datetime[late_m] + shift
  hp
}

# Hourly velocities in two blocks with `gap_h` hours between the blocks.
gapped_velocity <- function(gap_h = 200, n = 24) {
  t1 <- as.POSIXct("2024-03-01 00:00", tz = "UTC") + 3600 * (seq_len(n) - 1)
  t2 <- max(t1) + 3600 * gap_h + 3600 * (seq_len(n) - 1)
  t <- c(t1, t2)
  data.frame(datetime = rep(t, each = 2), pulse_id = rep(seq_along(t), each = 2),
             method = "HRM", sensor_position = c("outer", "inner"),
             vh_raw_cm_hr = 5)
}

test_that("raw heat pulse traces are split at a long gap", {
  hp <- gapped_pulses()
  d <- find_deployments(hp)
  expect_s3_class(d, "data.frame")
  expect_identical(d$deployment_id, c("deployment_20241101", "deployment_20241116"))
  expect_true(all(is.na(d$logger_serial)))
  expect_equal(d$n_pulses, c(240L, 239L))
  expect_equal(d$interval_min, c(30, 30))
  expect_equal(d$start, as.POSIXct(c("2024-11-01 00:00", "2024-11-16 00:00"), tz = "UTC"))
  expect_true(is.na(d$gap_before_hours[1]))
  expect_equal(d$gap_before_hours[2], 240.5)
  expect_equal(d$completeness_pct[1], 100)
  expect_lt(d$completeness_pct[2], 100)

  late <- select_deployment(hp, "deployment_20241116")
  expect_s3_class(late, "heat_pulse_data")
  expect_true(all(late$diagnostics$datetime >= d$start[2]))
  expect_true(all(late$measurements$pulse_id %in% late$diagnostics$pulse_id))
  expect_equal(late$metadata$n_pulses, nrow(late$diagnostics))
  expect_identical(late$metadata$deployment_id, "deployment_20241116")
  # The gap check describes the deployment, not the whole file.
  expect_equal(late$gap_detection$summary$n_actual, 239)
  expect_equal(late$gap_detection$summary$n_expected, 240)

  early <- select_deployment(hp, "deployment_20241101")
  expect_equal(nrow(early$diagnostics), 240)
  expect_null(early$gap_detection$gap_report)
})

test_that("placeholder pulses in the gap between deployments are dropped", {
  hp <- gapped_pulses()
  extra <- hp$diagnostics[1, ]
  extra$pulse_id <- 9999L
  extra$datetime <- as.POSIXct("2024-11-08 12:00", tz = "UTC")
  extra$is_missing_pulse <- TRUE
  hp$diagnostics <- rbind(hp$diagnostics, extra)

  d <- find_deployments(hp)
  expect_equal(nrow(d), 2)
  kept <- c(select_deployment(hp, d$deployment_id[1])$diagnostics$pulse_id,
            select_deployment(hp, d$deployment_id[2])$diagnostics$pulse_id)
  expect_false(9999L %in% kept)
})

test_that("a change of logger starts a new deployment without a gap", {
  hp <- sapfluxr::example_heat_pulse
  cut <- as.POSIXct("2024-11-06", tz = "UTC")
  hp$diagnostics$logger_serial <- ifelse(hp$diagnostics$datetime < cut, "SFM0A001", "SFM0A002")
  d <- find_deployments(hp)
  expect_identical(d$deployment_id, c("SFM0A001_20241101", "SFM0A002_20241106"))
  expect_identical(d$logger_serial, c("SFM0A001", "SFM0A002"))
  expect_true(is.na(d$gap_before_hours[1]))
  b <- select_deployment(hp, "SFM0A002_20241106")
  expect_identical(unique(b$diagnostics$logger_serial), "SFM0A002")
  expect_identical(b$metadata$device$serial, "SFM0A002")
})

test_that("the gap threshold comes from the settings and can be changed", {
  v <- gapped_velocity(gap_h = 30)
  expect_identical(config_defaults()$deployments$gap_hours, 168L)
  expect_equal(nrow(find_deployments(v)), 1)
  expect_equal(nrow(find_deployments(v, gap_hours = 24)), 2)
  expect_identical(find_deployments(v, gap_hours = 24)$deployment_id,
                   c("deployment_20240301", "deployment_20240303"))
  expect_error(find_deployments(v, gap_hours = -1), "gap_hours")
})

test_that("break points split a deployment where the record has no gap", {
  v <- gapped_velocity(gap_h = 1)
  d <- find_deployments(v, breaks = "2024-03-01 12:00")
  expect_equal(nrow(d), 2)
  expect_equal(d$n_pulses, c(12L, 36L))
  s <- select_deployment(v, d$deployment_id[2], breaks = "2024-03-01 12:00")
  expect_equal(nrow(s), 72)
  expect_true(all(s$datetime >= as.POSIXct("2024-03-01 12:00", tz = "UTC")))
})

test_that("SFM1 files are read whole and split by the shared step", {
  fx <- make_sfm1_fixture(k2 = 0.0030)
  v <- suppressWarnings(read_velocity(fx$path))
  expect_s3_class(v, "tbl_df")
  expect_true("logger_serial" %in% names(v))
  expect_equal(nrow(v), 2 * sum(fx$n_pulses))

  d <- find_deployments(v)
  expect_identical(d$deployment_id,
                   c("SFM1TEST1_20230717", "SFM1TEST1_20231127", "SFM1TEST1_20240312"))
  expect_identical(d$logger_serial, rep("SFM1TEST1", 3))
  expect_equal(d$n_pulses, as.vector(fx$n_pulses))
  expect_equal(d$interval_min, c(60, 60, 60))

  # Each deployment keeps the settings of the header section it started in.
  c3 <- select_deployment(v, "SFM1TEST1_20240312")
  expect_equal(nrow(c3), 2 * 48)
  expect_false("logger_serial" %in% names(c3))
  dev <- attr(c3, "sapfluxr_device")
  expect_equal(dev$k, 0.0030)
  expect_identical(dev$serial_number, "SFM1TEST1")
  expect_identical(dev$comment, "TESTSP.190102")
  expect_identical(dev$unit, "SFM1TEST1_20240312")
  expect_null(dev$sections)
  expect_equal(attr(select_deployment(v, "SFM1TEST1_20230717"), "sapfluxr_device")$k, 0.0025)

  x <- sapflow(velocity = c3, site = list(tz = "UTC"))
  expect_equal(x$tree$device$k, 0.0030)
  expect_false("logger_serial" %in% names(velocity(x)))

  expect_error(select_deployment(v, "nope"), "not found")
})

test_that("the chosen deployment is written into the reader's call", {
  fx <- make_sfm1_fixture()
  v <- read_velocity(fx$path)
  b <- select_deployment(v, "SFM1TEST1_20231127")
  call <- attr(b, "sapfluxr_call")
  expect_identical(as.character(call[[1]]), "select_deployment")
  expect_equal(eval(call), b)
  lines <- input_call_lines(call)
  expect_length(lines, 2)
  expect_match(lines[2], "select_deployment(\"SFM1TEST1_20231127\")", fixed = TRUE)

  b2 <- select_deployment(v, find_deployments(v, gap_hours = 4000)$deployment_id,
                          gap_hours = 4000)
  expect_match(input_call_lines(attr(b2, "sapfluxr_call"))[2], "gap_hours = 4000",
               fixed = TRUE)

  # Data that did not come from a reader are subset without a call.
  plain <- select_deployment(gapped_velocity(), "deployment_20240310")
  expect_null(attr(plain, "sapfluxr_call"))
  expect_equal(nrow(plain), 48)
})

test_that("deployments need one table or one heat pulse record", {
  v <- gapped_velocity()
  expect_error(find_deployments(list(a = v, b = v)), "one unit")
  expect_error(find_deployments(1:3), "heat pulse data or a velocity table")
  expect_error(find_deployments(v[0, ]), "no pulses")
})
