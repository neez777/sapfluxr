golden_spacing_segment <- function() {
  base <- golden_flagged()
  first_day <- as.Date(min(base$velocity$datetime), tz = "Australia/Perth")
  x <- find_zero_flow(base, approach = "manual", dates = first_day)
  correct_spacing(x, model = "segment", math = "burgess")
}

test_that("correct_wound() reproduces legacy wound correction", {
  legacy <- golden_stage("wound")
  x <- correct_wound(golden_spacing_segment())
  v <- velocity(x)
  hrm <- v[v$method == "HRM" & v$pulse_id > 0, ]
  m <- match_legacy_rows(hrm, legacy[legacy$method == "HRM", ])

  expect_equal(m$new$vh_wound_cm_hr, m$legacy$Vh_cm_hr_wc, tolerance = 1e-10)
  expect_equal(m$new$wound_b, m$legacy$wound_correction_factor, tolerance = 1e-10)
  expect_equal(m$new$wound_diameter_cm, m$legacy$wound_diameter_cm, tolerance = 1e-10)
  expect_equal(m$new$vh_cm_hr, m$legacy$Vs_cm_hr, tolerance = 1e-10)

  # Only HRM is corrected; other methods keep their values.
  expect_true(all(is.na(v$vh_wound_cm_hr[v$method != "HRM"])))
  expect_equal(v$vh_cm_hr[v$method == "MHR"], v$vh_raw_cm_hr[v$method == "MHR"])
  expect_identical(steps(x)$step[5:6], c("correct_spacing", "correct_wound"))
})

test_that("Peclet is calculated from the velocity just before wound correction", {
  x <- correct_wound(golden_spacing_segment())
  v <- velocity(x)
  vp <- x$tree$velocity_parameters
  hrm <- v$method == "HRM"

  expected <- v$vh_spacing_cm_hr[hrm] / 3600 * vp$probe_spacing / vp$k
  expect_equal(v$peclet[hrm], expected, tolerance = 1e-12)

  # Every method's row carries its pulse and sensor's HRM Peclet number.
  key <- paste(v$pulse_id, v$sensor_position)
  hrm_pe <- v$peclet[hrm][match(key, key[hrm])]
  expect_equal(v$peclet, hrm_pe)
})

test_that("wound settings come from the argument, the wood or an error", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
    pulse_id = 1:4, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(0.5, 2, 6, 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))

  y <- correct_wound(x, wound_diameter = 0.2)
  b <- sapfluxr:::wound_coefficients_5mm$B_linear[
    sapfluxr:::wound_coefficients_5mm$wound_diameter_cm == 0.2]
  expect_equal(velocity(y)$vh_wound_cm_hr, vh$vh_raw_cm_hr * b)
  expect_equal(velocity(y)$wound_diameter_cm, rep(0.2, 4))

  poly <- correct_wound(x, wound_diameter = 0.2, math = "polynomial")
  t5 <- sapfluxr:::wound_coefficients_5mm
  r <- t5$wound_diameter_cm == 0.2
  v <- vh$vh_raw_cm_hr
  # Burgess et al. (2001) Eq. 6: powers on Vh only.
  expect_equal(velocity(poly)$vh_wound_cm_hr,
               t5$b[r] * v + t5$c[r] * v^2 + t5$d[r] * v^3)
  # The linear B approximates Eq. 6: the two cross near 18 cm/hr for a
  # 0.20 cm wound, and agree within 3% at 10 and 20 cm/hr.
  z <- sapflow(velocity = transform(vh, vh_raw_cm_hr = c(10, 20, 10, 20)),
               probe = "symmetrical", wood = "eucalyptus", site = list(tz = "UTC"))
  ratio <- velocity(correct_wound(z, wound_diameter = 0.2, math = "polynomial"))$vh_wound_cm_hr /
    velocity(correct_wound(z, wound_diameter = 0.2))$vh_wound_cm_hr
  expect_true(all(abs(ratio - 1) < 0.03))
  expect_true(ratio[1] < 1 && ratio[2] > 1)

  six <- correct_wound(x, wound_diameter = 0.2, coefficients = "6mm")
  expect_false(isTRUE(all.equal(velocity(six)$vh_wound_cm_hr,
                                velocity(y)$vh_wound_cm_hr)))

  expect_error(correct_wound(x, wound_diameter = -1), "positive number")
  expect_error(correct_wound(x, wound_diameter = 0.2, coefficients = "9.25mm"),
               "one of \"5mm\", \"6mm\", \"7.5mm\"")
  expect_identical(y$tree$wound$coefficients_source, "Burgess et al. (2001)")

  wide <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
                  site = list(tz = "UTC"))
  wide$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 1.2)
  expect_error(correct_wound(wide, wound_diameter = 0.2), "12 mm needle spacing")

  no_wood <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  expect_error(correct_wound(no_wood, wound_diameter = 0.2), "Thermal diffusivity")
})

test_that("rerunning spacing correction undoes wound correction and Peclet", {
  x <- correct_wound(golden_spacing_segment())
  expect_warning(y <- correct_spacing(x, model = "segment", math = "linear"),
                 "removed the results of: correct_wound.", fixed = TRUE)
  expect_false(any(c("vh_wound_cm_hr", "peclet", "wound_b") %in% names(velocity(y))))
  expect_true(any(grepl("correct_wound\\(math = \"linear\"\\)", write_script(x))))
})
