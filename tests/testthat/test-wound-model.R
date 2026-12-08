coarse_wound_settings <- function() {
  sapfluxr:::wound_model_settings(list(dx_cm = 0.02, dy_cm = 0.02, dt_s = 0.5))
}

test_that("the wound model gives the true velocity with no wound or needles", {
  st <- coarse_wound_settings()
  vh <- sapfluxr:::simulate_wound_vh(c(0, 10, 40), wound_cm = 0, spacing_cm = 0.5,
                                     needle_diameter_cm = 0, settings = st)
  expect_equal(vh, c(0, 10, 40), tolerance = 2e-3)
  # Reverse flow is measured as reverse flow.
  back <- sapfluxr:::simulate_wound_vh(-10, wound_cm = 0, spacing_cm = 0.5,
                                       needle_diameter_cm = 0, settings = st)
  expect_equal(back, -10, tolerance = 2e-3)
})

test_that("a wider wound makes the probes under-read more", {
  st <- coarse_wound_settings()
  vh <- vapply(c(0.17, 0.24, 0.30), function(w) {
    sapfluxr:::simulate_wound_vh(20, wound_cm = w, spacing_cm = 0.5, settings = st)
  }, numeric(1))
  expect_true(all(vh < 20))
  expect_true(all(diff(vh) < 0))
})

test_that("fit_wound_coefficients() recovers known coefficients", {
  vh <- c(1, 5, 10, 20, 30, 40)
  vc <- 1.8 * vh - 0.002 * vh^2 + 0.0003 * vh^3
  fit <- sapfluxr:::fit_wound_coefficients(vh, vc)
  expect_equal(c(fit$b, fit$c, fit$d), c(1.8, -0.002, 0.0003), tolerance = 1e-8)
  expect_gt(fit$r_squared, 0.99)
})

test_that("coefficient tables cover the published and modelled spacings", {
  tables <- sapfluxr:::wound_coefficient_tables()
  expect_true(all(c("5mm", "6mm", "7mm", "7.5mm", "8mm") %in% names(tables)))
  expect_identical(attr(tables[["5mm"]], "source"), "Burgess et al. (2001)")
  for (nm in c("7mm", "7.5mm", "8mm")) {
    t <- tables[[nm]]
    expect_identical(attr(t, "source"), "sapfluxr wound model")
    expect_named(t, c("wound_diameter_cm", "b", "c", "d", "B_linear", "r_squared"))
    expect_true(all(diff(t$B_linear) > 0))
  }
  expect_equal(attr(tables[["8mm"]], "needle_diameter_mm"), 1.8)
  expect_identical(sapfluxr:::wound_table_name(0.75), "7.5mm")
  expect_identical(sapfluxr:::wound_table_name(0.5), "5mm")
})

test_that("correct_wound() picks a modelled table from the needle spacing", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
    pulse_id = 1:4, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(0.5, 2, 6, 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 0.75)
  y <- correct_wound(x, wound_diameter = 0.2)
  t75 <- sapfluxr:::wound_coefficient_tables()[["7.5mm"]]
  b <- t75$B_linear[abs(t75$wound_diameter_cm - 0.2) < 1e-9]
  expect_equal(velocity(y)$vh_wound_cm_hr, vh$vh_raw_cm_hr * b)
  expect_identical(y$tree$wound$coefficients, "7.5mm")
  expect_identical(y$tree$wound$coefficients_source, "sapfluxr wound model")
})
