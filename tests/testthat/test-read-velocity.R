# read_velocity(): velocities calculated by a logger.
#
# Fixtures: sfm1_device.csv (synthetic SFM1 export, data-raw/synthetic_examples.R)
# and edaphic_synthetic.dat with its truth table (fully synthetic Implexx TOA5
# with known velocities, data-raw/synthetic_toa5.R).

import_fixture <- function(name) test_path("fixtures", "import", name)
perth_site <- list(latitude = -31.95, longitude = 115.86, tz = "Etc/GMT-8")

write_csv_lines <- function(lines) {
  f <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(lines, f)
  f
}

# --- ICT SFM1 ----------------------------------------------------------------

test_that("an SFM1 export becomes HRM velocities with the logger settings", {
  v <- read_velocity(import_fixture("sfm1_device.csv"), tz = "Australia/Perth")

  expect_s3_class(v, "tbl_df")
  expect_equal(nrow(v), 120)
  expect_equal(unique(v$method), "HRM")
  expect_equal(v$sensor_position[1:2], c("outer", "inner"))
  expect_equal(v$pulse_id, rep(1:60, each = 2))
  expect_true(all(v$quality_flag == "OK"))
  expect_equal(attr(v$datetime, "tzone"), "Australia/Perth")

  device <- attr(v, "sapfluxr_device")
  expect_equal(device$source, "ict_sfm1")
  expect_equal(device$serial_number, "SFM1TEST")
  expect_equal(device$k, 0.0025)
  expect_equal(device$probe_spacing, 0.5)
  expect_equal(device$wound_coefficient, 1.7283)

  # the logger's velocity agrees with its own ratio: Vh = (k / x) ln(ratio) 3600
  from_ratio <- (0.0025 / 0.5) * log(v$temp_ratio) * 3600
  expect_lt(max(abs(from_ratio - v$vh_raw_cm_hr)), 0.05)

  expect_equal(eval(attr(v, "sapfluxr_call")), v)
})

test_that("SFM1 velocities can be recalculated with a new k after import", {
  v <- read_velocity(import_fixture("sfm1_device.csv"))
  x <- sapflow(velocity = v, site = perth_site)
  expect_equal(x$tree$device$serial_number, "SFM1TEST")

  y <- calc_velocity(x, k = 0.003)
  ok <- v$quality_flag == "OK"
  expect_equal(velocity(y)$vh_raw_cm_hr[ok],
               (0.003 / 0.5) * log(v$temp_ratio[ok]) * 3600)
})

test_that("k is not used to change SFM1 velocities at import", {
  expect_warning(read_velocity(import_fixture("sfm1_device.csv"), k = 0.003),
                 "calc_velocity")
})

# --- Implexx / Edaphic TOA5 ---------------------------------------------------

test_that("a TOA5 file with two probes returns one table per probe", {
  e <- read_velocity(import_fixture("edaphic_synthetic.dat"))

  expect_type(e, "list")
  expect_named(e, c("a", "b"))
  a <- e$a
  expect_setequal(unique(a$method), c("HRM", "Tmax_Coh", "Tmax_Klu"))
  expect_equal(nrow(a), 288 * 3 * 2)
  expect_equal(a$datetime[1], as.POSIXct("2026-01-10 00:15:00", tz = "UTC"))
  # the sensor's own corrected outputs are never read
  expect_false(any(grepl("sfd|sapflow", names(attr(a, "column_mapping")),
                         ignore.case = TRUE)))

  device <- attr(a, "sapfluxr_device")
  expect_equal(device[c("source", "unit", "k", "probe_spacing", "heat_pulse_duration",
                        "ratio_type", "probe")],
               list(source = "implexx_toa5", unit = "a", k = 0.0025, probe_spacing = 0.8,
                    heat_pulse_duration = 3, ratio_type = "log", probe = "implexx_ix_sf30"))
  expect_equal(device$station_name, "Synthetic")
})

test_that("TOA5 velocities recover the known truth", {
  e <- read_velocity(import_fixture("edaphic_synthetic.dat"))
  truth <- utils::read.csv(import_fixture("edaphic_synthetic_truth.csv"))
  key <- function(d, probe) paste(probe, format(d$datetime, "%Y-%m-%d %H:%M:%S"),
                                  d$sensor_position)
  truth_key <- paste(truth$probe, truth$datetime, truth$sensor_position)

  for (id in c("a", "b")) {
    v <- e[[id]]
    v$truth <- truth$vh_true[match(key(v, id), truth_key)]
    hrm <- v[v$method == "HRM", ]
    klu <- v[v$method == "Tmax_Klu" & v$truth > 5, ]
    expect_lt(stats::median(abs(hrm$vh_raw_cm_hr - hrm$truth), na.rm = TRUE), 0.1)
    expect_lt(stats::median(abs(klu$vh_raw_cm_hr - klu$truth), na.rm = TRUE), 0.5)
  }

  # the logged alpha is a log ratio; the stored ratio is linear
  a <- e$a[e$a$method == "HRM", ]
  expect_equal(a$vh_raw_cm_hr, (0.0025 / 0.8) * log(a$temp_ratio) * 3600)
})

test_that("missing TOA5 readings and impossible peak times are flagged", {
  e <- read_velocity(import_fixture("edaphic_synthetic.dat"))
  b50 <- e$b[e$b$pulse_id == 50 & e$b$method == "HRM" & e$b$sensor_position == "outer", ]
  expect_equal(b50$quality_flag, "ERROR")
  expect_equal(b50$flag_reason, "logger_no_value")

  a60 <- e$a[e$a$pulse_id == 60 & e$a$method == "Tmax_Klu" & e$a$sensor_position == "inner", ]
  expect_equal(a60$flag_reason, "logger_no_value")

  # Cohen's solution has no answer once the peak is later than x^2 / 4k
  coh <- e$a[e$a$method == "Tmax_Coh", ]
  late <- coh$tm_down_sec > 0.8^2 / (4 * 0.0025)
  expect_true(all(coh$flag_reason[which(late)] == "tmax_no_solution"))
  expect_true(all(is.na(coh$vh_raw_cm_hr[which(late)])))
})

test_that("select picks probes and is written into each table's call", {
  f <- import_fixture("edaphic_synthetic.dat")
  b <- read_velocity(f, select = "b")
  expect_s3_class(b, "tbl_df")
  expect_equal(attr(b, "sapfluxr_device")$unit, "b")

  e <- read_velocity(f)
  expect_equal(attr(e$a, "sapfluxr_call")$select, "a")
  expect_equal(eval(attr(e$b, "sapfluxr_call")), e$b)

  expect_error(read_velocity(f, select = "z"), "Available units: a, b")
  expect_warning(both <- read_velocity(f, select = c("a", "z")), "not found")
  expect_s3_class(both, "tbl_df")
})

test_that("TOA5 velocities start a pipeline with the Implexx probe preset", {
  a <- read_velocity(import_fixture("edaphic_synthetic.dat"), select = "a")
  x <- sapflow(velocity = a, site = perth_site, tree_id = "probe_a")

  expect_equal(x$capabilities$methods, c("HRM", "Tmax_Coh", "Tmax_Klu"))
  expect_equal(x$tree$probe$required_parameters$x, 0.8)
  script <- paste(write_script(x), collapse = "\n")
  expect_match(script, "read_velocity(", fixed = TRUE)
  expect_match(script, "select = \"a\"", fixed = TRUE)
})

# --- Generic files -------------------------------------------------------------

test_that("a wide generic file gives outer and inner rows", {
  f <- write_csv_lines(c("time,vh_outer,vh_inner",
                         "2026-01-15 08:00:00,4.2,3.1",
                         "2026-01-15 08:30:00,6.5,",
                         "2026-01-15 09:00:00,9.1,6.7"))
  v <- read_velocity(f)

  expect_equal(nrow(v), 6)
  expect_equal(v$vh_raw_cm_hr, c(4.2, 3.1, 6.5, NA, 9.1, 6.7))
  expect_equal(v$sensor_position, rep(c("outer", "inner"), 3))
  expect_equal(v$quality_flag[4], "ERROR")
  expect_equal(v$flag_reason[4], "no_value")
  expect_equal(attr(v, "sapfluxr_device")$source, "generic_velocity")
})

test_that("a long generic file keeps methods and sensors from its columns", {
  f <- write_csv_lines(c("datetime;method;sensor;vh",
                         "15/01/2026 08:00;HRM;Outer;4.2",
                         "15/01/2026 08:00;Tmax_Klu;outer;5.0",
                         "15/01/2026 08:30;HRM;inner;3.1"))
  v <- read_velocity(f)
  expect_equal(v$method, c("HRM", "Tmax_Klu", "HRM"))
  expect_equal(v$sensor_position, c("outer", "outer", "inner"))
  expect_equal(v$pulse_id, c(1L, 1L, 2L))

  g <- write_csv_lines(c("datetime,sensor,vh", "2026-01-15 08:00:00,middle,4.2"))
  expect_error(read_velocity(g), "Unrecognised `sensor_position`")
  h <- write_csv_lines(c("datetime,method,vh", "2026-01-15 08:00:00,HRMXa,4.2"))
  expect_error(read_velocity(h), "HRMXa and HRMXb are not supported")
})

test_that("ratio-only files need k and probe spacing, linear or log", {
  f <- write_csv_lines(c("time,ratio_outer,ratio_inner",
                         "2026-01-15 08:00:00,1.35,1.20",
                         "2026-01-15 08:30:00,1.42,1.25"))
  expect_error(read_velocity(f), "give `k`")

  v <- read_velocity(f, k = 0.0025, probe_spacing = 0.5)
  expect_equal(v$vh_raw_cm_hr, (0.0025 / 0.5) * log(c(1.35, 1.20, 1.42, 1.25)) * 3600)
  expect_equal(v$temp_ratio, c(1.35, 1.20, 1.42, 1.25))

  g <- write_csv_lines(c("time,alpha_outer", "2026-01-15 08:00:00,0.3"))
  w <- read_velocity(g, ratio_type = "log", k = 0.0025, probe_spacing = 0.6)
  expect_equal(w$temp_ratio, exp(0.3))
  expect_equal(w$vh_raw_cm_hr, (0.0025 / 0.6) * 0.3 * 3600)
})

test_that("a tree column splits a generic file into one table per tree", {
  f <- write_csv_lines(c("tree,time,vh_outer",
                         "T2,2026-01-15 08:00:00,4.0", "T1,2026-01-15 08:00:00,3.0",
                         "T2,2026-01-15 08:30:00,5.0"))
  v <- read_velocity(f)
  expect_named(v, c("T2", "T1"))
  expect_equal(v$T2$vh_raw_cm_hr, c(4, 5))
  expect_equal(v$T2$pulse_id, 1:2)
  expect_equal(eval(attr(v$T1, "sapfluxr_call")), v$T1)
})

test_that("col_map overrides detection and bad arguments are refused", {
  f <- write_csv_lines(c("stamp,a,b", "2026-01-15 08:00:00,4.2,3.1"))
  v <- read_velocity(f, col_map = c(datetime = "stamp", vh_outer = "a", vh_inner = "b"))
  expect_equal(v$vh_raw_cm_hr, c(4.2, 3.1))
  expect_error(read_velocity(f), "Could not identify a datetime column")
  expect_error(read_velocity(f, col_map = c(datetime = "stamp", vh_outer = "zz")),
               "not found in file")
  expect_error(read_velocity(f, ratio_type = "ln"), "ratio_type")
  expect_error(read_velocity(f, k = -1), "positive")
})

test_that("extreme imported velocities are flagged when the object is built", {
  f <- write_csv_lines(c("time,vh_outer",
                         "2026-01-15 08:00:00,4.2", "2026-01-15 08:30:00,24405"))
  x <- sapflow(velocity = read_velocity(f), site = perth_site)
  v <- velocity(x)
  expect_equal(v$quality_flag, c("OK", "WARNING"))
  expect_equal(v$flag_reason[2], "extreme_velocity")
})

# --- Grant's full test files (local only) -------------------------------------

test_that("read_velocity handles the full local test files", {
  d <- Sys.getenv("SAPFLUXR_TEST_DATA", "E:/R/project/test_data")
  skip_if_not(dir.exists(d), "Full test data not available")
  skip_on_cran()

  gaps <- read_velocity(file.path(d, "ict_hrm_device_gaps.csv"))
  expect_type(gaps, "list")
  expect_gt(length(gaps), 1)

  e <- read_velocity(file.path(d, "edaphic_preprocessed.dat"))
  expect_named(e, letters[1:5])
  expect_true(all(vapply(e, function(v) any(v$method == "HRM" & v$quality_flag == "OK"),
                         logical(1))))
})
