golden_wounded <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      base <- golden_legacy_flagged()
      first_day <- as.Date(min(base$velocity$datetime), tz = "Australia/Perth")
      x <- find_zero_flow(base, approach = "manual", dates = first_day)
      x <- correct_spacing(x, model = "segment", math = "burgess")
      cache <<- correct_wound(x)
    }
    cache
  }
})

legacy_breakpoint <- function() golden_stage("calibration_segmented")$breakpoint

rows_of <- function(v, method, sensor) {
  v[v$method == method & v$sensor_position == sensor & !is.na(v$pulse_id) &
      v$pulse_id > 0, , drop = FALSE]
}

test_that("the outer breakpoint and calibration reproduce legacy", {
  x <- suppressWarnings(calibrate_methods(golden_wounded(), secondary = "MHR",
                                          window = legacy_window))
  fits <- x$calibration$fits
  outer <- fits[fits$sensor_position == "outer", ]
  legacy <- golden_stage("calibration_outer")

  # The segmented fit iterates, which magnifies last-bit differences in the
  # velocities (row means add in a different order from mean()).
  expect_equal(outer$breakpoint, legacy_breakpoint(), tolerance = 1e-9)
  expect_identical(outer$breakpoint_source, "segmented")
  expect_equal(c(outer$intercept, outer$slope), unname(legacy$coefficients[1:2]),
               tolerance = 1e-10)
  expect_identical(outer$fit_type, legacy$fit_type)
  expect_identical(outer$n_points, as.integer(legacy$n_points))

  legacy_v <- golden_stage("calibration_transform_outer")
  m <- match_legacy_rows(rows_of(velocity(x), "MHR", "outer"),
                         rows_of(legacy_v, "MHR", "outer"))
  expect_equal(m$new$vh_cal_cm_hr, m$legacy$Vs_cm_hr, tolerance = 1e-10)
  expect_equal(m$new$vh_cm_hr, m$legacy$Vs_cm_hr, tolerance = 1e-10)
})

test_that("a manual breakpoint reproduces the legacy inner calibration", {
  # Legacy calibrated inner at the OUTER breakpoint; reproduce with a manual
  # value. The inner sensor is in heartwood, so the flow check is turned off.
  bp <- legacy_breakpoint()
  x <- calibrate_methods(golden_wounded(), secondary = "MHR",
                         breakpoint = c(outer_MHR = bp, inner_MHR = bp),
                         check_flow = FALSE, window = legacy_window)
  fits <- x$calibration$fits
  inner <- fits[fits$sensor_position == "inner", ]
  legacy <- golden_stage("calibration_inner")

  expect_identical(inner$breakpoint_source, "manual")
  expect_equal(c(inner$intercept, inner$slope), unname(legacy$coefficients[1:2]),
               tolerance = 1e-10)

  legacy_v <- golden_stage("calibration_transform_inner")
  m <- match_legacy_rows(rows_of(velocity(x), "MHR", "inner"),
                         rows_of(legacy_v, "MHR", "inner"))
  expect_equal(m$new$vh_cal_cm_hr, m$legacy$Vs_cm_hr, tolerance = 1e-10)

  # HRM rows are not calibrated.
  v <- velocity(x)
  expect_true(all(is.na(v$vh_cal_cm_hr[v$method == "HRM"])))
  expect_true(any(grepl("breakpoint = c\\(outer_MHR = ", one_line(write_script(x)))))
})

test_that("sDMA picks HRM below Pe 1 and the calibrated secondary above", {
  bp <- legacy_breakpoint()
  x <- calibrate_methods(golden_wounded(), secondary = "MHR", breakpoint = bp,
                         window = legacy_window)
  x <- apply_sdma(x)
  v <- velocity(x)
  hrm <- v[v$method == "HRM", ]
  mhr <- v[v$method == "MHR", ]
  sec <- mhr$vh_cm_hr[match(paste(hrm$pulse_id, hrm$sensor_position),
                            paste(mhr$pulse_id, mhr$sensor_position))]

  use_hrm <- is.na(hrm$peclet) | hrm$peclet < 1
  expected <- ifelse(use_hrm | is.na(sec), hrm$vh_wound_cm_hr, sec)
  expect_equal(hrm$vh_sdma_cm_hr, expected)
  expect_equal(hrm$vh_cm_hr, ifelse(is.na(expected), hrm$vh_wound_cm_hr, expected))
  expect_identical(hrm$sdma_source, ifelse(use_hrm | is.na(sec), "HRM", "MHR"))
  expect_true(all(is.na(mhr$vh_sdma_cm_hr)))
  expect_identical(x$tree$sdma$n_secondary, sum(hrm$sdma_source == "MHR"))

  # Where legacy (Pe after wound correction) made the same choice, the values agree.
  legacy <- golden_stage("sdma")
  legacy <- legacy[legacy$method == "sDMA:MHR", ]
  legacy$method <- "HRM"  # legacy appended sDMA rows; the result now sits on HRM rows
  m <- match_legacy_rows(hrm[hrm$pulse_id > 0, ], legacy)
  expect_false(anyNA(m$index))
  same <- m$new$sdma_source == m$legacy$selected_method
  expect_gt(sum(same), 0)
  expect_equal(m$new$vh_sdma_cm_hr[same], m$legacy$Vh_sdma[same], tolerance = 1e-10)
  # Pe is now taken before wound correction, so fewer pulses switch than in legacy.
  expect_lte(sum(m$new$sdma_source == "MHR"), sum(m$legacy$selected_method == "MHR"))

  # Plotted, sDMA is a method of its own and HRM keeps its own velocity.
  d <- plot_data(x, "velocity", methods = c("HRM", "sDMA"), sensors = "outer")
  expect_setequal(unique(d$method), c("HRM", "sDMA"))
  h <- hrm[hrm$sensor_position == "outer", ]
  expect_equal(d$value[d$method == "HRM"], h$vh_wound_cm_hr)
  expect_equal(d$value[d$method == "sDMA"], h$vh_sdma_cm_hr[!is.na(h$vh_sdma_cm_hr)])
  # The sDMA column shows only the sDMA rows; other stages have none.
  d <- plot_data(x, "velocity", column = "vh_sdma_cm_hr", sensors = "outer")
  expect_true(all(is.na(d$value[d$method != "sDMA"])))
  expect_true(all(is.na(plot_data(x, "velocity", column = "vh_raw_cm_hr",
                                  methods = "sDMA")$value)))
  # The velocity table itself is unchanged.
  expect_false("sDMA" %in% velocity(x)$method)
})

test_that("sDMA checks its inputs", {
  bp <- legacy_breakpoint()
  x <- golden_wounded()
  expect_error(apply_sdma(x), "calibrate_methods")

  both <- suppressWarnings(calibrate_methods(
    x, secondary = c("MHR", "Tmax_Klu"), breakpoint = bp, window = legacy_window))
  # Tmax fails on every pulse of this example, so only MHR is calibrated.
  expect_false(any(both$calibration$fits$calibrated[both$calibration$fits$method == "Tmax_Klu"]))
  expect_true(all(grepl("not_calibrated",
                        velocity(both)$flag_reason[velocity(both)$method == "Tmax_Klu"])))
  expect_s3_class(apply_sdma(both), "sapflow")
  expect_error(apply_sdma(both, secondary = "Tmax_Klu"), "calibrated method")
  expect_error(apply_sdma(calibrate_methods(x, secondary = "MHR", breakpoint = bp,
                                            window = legacy_window),
                          threshold = -1), "positive")
})

test_that("data holding only HRM skip calibration and sDMA", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:9 * 1800,
    pulse_id = 1:10, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = seq(0.5, 5, length.out = 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", tree = "generic",
               site = list(tz = "UTC"))
  x <- correct_wound(x, wound_diameter = 0.2)

  expect_error(calibrate_methods(x), "at least two velocity methods")
  expect_error(apply_sdma(x), "calibrate_methods")
  # The current velocity is already the wound-corrected HRM, ready for flux.
  expect_equal(velocity(x)$vh_cm_hr, velocity(x)$vh_wound_cm_hr)
  expect_false(any(grepl("calibrate_methods|apply_sdma", write_script(x))))
})

test_that("rerunning wound correction undoes calibration and sDMA", {
  x <- apply_sdma(calibrate_methods(golden_wounded(), secondary = "MHR",
                                    breakpoint = legacy_breakpoint(),
                                    window = legacy_window))
  expect_warning(y <- correct_wound(x), "removed the results of: calibrate_methods, apply_sdma.", fixed = TRUE)
  expect_null(y$calibration)
  expect_false(any(c("vh_cal_cm_hr", "vh_sdma_cm_hr", "sdma_source") %in% names(velocity(y))))
})

test_that("the enhanced regression calibrates quietly and feeds sDMA", {
  out <- capture.output(
    x <- suppressWarnings(calibrate_methods(golden_wounded(), secondary = "MHR",
                                            regression = "enhanced",
                                            window = legacy_window))
  )
  expect_length(out, 0)
  expect_identical(x$calibration$regression, "enhanced")
  expect_true(any(!is.na(velocity(x)$vh_cal_cm_hr)))
  comp <- x$calibration$comparisons[[1]]
  expect_s3_class(comp, "segmented_comparison")
  expect_true(comp$recommended_model %in% c("linear", "quadratic") ||
                is.null(comp$recommended_model))

  y <- apply_sdma(x, threshold = 0.5)
  expect_true(all(c("vh_sdma_cm_hr", "sdma_source") %in% names(velocity(y))))
  expect_identical(y$history[[length(y$history)]]$args$threshold, 0.5)
  expect_error(apply_sdma(x, threshold = -1), "positive")
})

test_that("calibration and comparison results print", {
  x <- suppressWarnings(calibrate_methods(golden_wounded(), secondary = "MHR",
                                          window = legacy_window))
  expect_output(print(x$calibration$fits[[1]]))
  expect_output(print(x$calibration$comparisons[[1]]))
})
