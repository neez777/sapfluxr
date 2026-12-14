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

test_that("the modelled grid covers 6.5-10 mm spacing and 1.0-2.0 mm needles", {
  expect_named(sapfluxr:::wound_coefficient_tables(), c("5mm", "6mm"))
  g <- sapfluxr:::wound_coefficient_grid()
  expect_equal(sort(unique(g$spacing_mm)), seq(6.5, 10, by = 0.5))
  expect_equal(sort(unique(g$needle_diameter_mm)), seq(1, 2, by = 0.1))
  expect_gt(min(g$r_squared), 0.999)
  expect_identical(nrow(g), 2288L)
  rises <- tapply(g$B_linear, list(g$spacing_mm, g$needle_diameter_mm),
                  function(b) all(diff(b) > 0))
  expect_true(all(rises))
  # Wounds run from the needle diameter (the drilled hole) to 0.40 cm.
  first <- tapply(g$wound_diameter_cm, g[c("spacing_mm", "needle_diameter_mm")], min)
  needle <- matrix(as.numeric(colnames(first)), nrow(first), ncol(first), byrow = TRUE)
  expect_equal(unname(first), needle / 10, ignore_attr = TRUE)
  expect_true(all(tapply(g$wound_diameter_cm, g[c("spacing_mm", "needle_diameter_mm")], max)
                  == 0.40))
  expect_identical(sapfluxr:::wound_coefficient_choices(),
                   c("5mm", "6mm", paste0(seq(6.5, 10, by = 0.5), "mm")))
})

grid_row <- function(spacing_mm, needle_mm, wound_cm) {
  g <- sapfluxr:::wound_coefficient_grid()
  g[abs(g$spacing_mm - spacing_mm) < 1e-6 & abs(g$needle_diameter_mm - needle_mm) < 1e-6 &
      abs(g$wound_diameter_cm - wound_cm) < 1e-9, ]
}

test_that("modelled coefficients match the grid and interpolate bilinearly", {
  at_point <- sapfluxr:::wound_coefficients_for(0.24, 0.75, 1.3)
  row <- grid_row(7.5, 1.3, 0.24)
  expect_equal(c(at_point$b, at_point$c, at_point$d, at_point$B),
               c(row$b, row$c, row$d, row$B_linear))
  expect_identical(at_point$info$source, "sapfluxr wound model")
  expect_identical(at_point$info$coefficients, "7.5mm")

  # Halfway between spacings and needle diameters: the mean of the corners.
  mid <- sapfluxr:::wound_coefficients_for(0.24, 0.725, 1.35)
  corners <- c(grid_row(7, 1.3, 0.24)$B_linear, grid_row(7, 1.4, 0.24)$B_linear,
               grid_row(7.5, 1.3, 0.24)$B_linear, grid_row(7.5, 1.4, 0.24)$B_linear)
  expect_equal(mid$B, mean(corners))
  expect_equal(mid$info$spacing_mm, 7.25)

  # Between wound widths too.
  between <- sapfluxr:::wound_coefficients_for(0.245, 0.75, 1.3)
  expect_equal(between$B, mean(c(grid_row(7.5, 1.3, 0.24)$B_linear,
                                 grid_row(7.5, 1.3, 0.25)$B_linear)))
})

test_that("modelled coefficients warn outside the needle and wound ranges", {
  expect_warning(
    big <- sapfluxr:::wound_coefficients_for(0.30, 0.8, 2.5),
    "outside the modelled 1.0 to 2.0 mm"
  )
  expect_equal(big$B, grid_row(8, 2, 0.30)$B_linear)
  expect_equal(big$info$needle_diameter_mm, 2)
  expect_warning(sapfluxr:::wound_coefficients_for(0.12, 0.8, 1.3), "below table minimum")
  expect_no_warning(at_hole <- sapfluxr:::wound_coefficients_for(0.13, 0.8, 1.3))
  expect_equal(at_hole$B, grid_row(8, 1.3, 0.13)$B_linear)
  expect_warning(sapfluxr:::wound_coefficients_for(0.45, 0.8, 1.3), "above table maximum")
})

test_that("spacings without coefficients stop with the choices", {
  expect_error(sapfluxr:::wound_coefficients_for(0.2, 0.55, 1.3),
               "No wound coefficients for 5.5 mm")
  expect_error(sapfluxr:::wound_coefficients_for(0.2, 1.2, 1.3),
               "No wound coefficients for 12 mm")
  expect_error(sapfluxr:::wound_coefficients_for(0.2, 0.75, 1.3, coefficients = "7.25mm"),
               "must be NULL, a table from model_wound_coefficients")
  published <- sapfluxr:::wound_coefficients_for(0.2, 0.75, 1.3, coefficients = "5mm")
  expect_equal(published$B, 1.9216)
  expect_identical(published$info$source, "Burgess et al. (2001)")
})

test_that("correct_wound() uses the modelled grid at the probe's spacing and needle", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
    pulse_id = 1:4, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(0.5, 2, 6, 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 0.75)

  # The symmetrical probe has 1.27 mm needles: 70% of the way from 1.2 to 1.3.
  y <- correct_wound(x, wound_diameter = 0.2)
  b <- 0.3 * grid_row(7.5, 1.2, 0.2)$B_linear + 0.7 * grid_row(7.5, 1.3, 0.2)$B_linear
  expect_equal(velocity(y)$vh_wound_cm_hr, vh$vh_raw_cm_hr * b)
  expect_identical(y$tree$wound$coefficients, "7.5mm")
  expect_identical(y$tree$wound$coefficients_source, "sapfluxr wound model")
  expect_equal(y$tree$wound$needle_diameter_mm, 1.27)
  expect_equal(y$tree$wound$spacing_mm, 7.5)

  # needle_diameter overrides the probe; coefficients picks the spacing.
  z <- correct_wound(x, wound_diameter = 0.24, coefficients = "8mm", needle_diameter = 1.8)
  expect_equal(velocity(z)$vh_wound_cm_hr, vh$vh_raw_cm_hr * grid_row(8, 1.8, 0.24)$B_linear)
  expect_equal(z$tree$wound$needle_diameter_mm, 1.8)
  expect_true(any(grepl("needle_diameter = 1.8", write_script(z), fixed = TRUE)))

  expect_error(correct_wound(x, wound_diameter = 0.2, needle_diameter = -1),
               "single positive number")
})

coarse_model <- list(dx_cm = 0.04, dy_cm = 0.04, dt_s = 0.4,
                     fit_vc_cm_hr = c(5, 15, 25, 40))

test_that("model_wound_coefficients() makes a table for any symmetrical probe", {
  expect_message(
    tbl <- model_wound_coefficients(7.5, needle_diameter = 1.3, wound_diameters = c(0.24, 0.2),
                                    model_settings = coarse_model),
    "8 runs \\(2 wound widths x 4 velocities\\)"
  )
  expect_named(tbl, c("wound_diameter_cm", "b", "c", "d", "B_linear", "r_squared"))
  expect_equal(tbl$wound_diameter_cm, c(0.2, 0.24))
  expect_lt(tbl$B_linear[1], tbl$B_linear[2])
  expect_identical(attr(tbl, "source"), "sapfluxr wound model")
  expect_equal(attr(tbl, "spacing_mm"), 7.5)
  expect_equal(attr(tbl, "needle_diameter_mm"), 1.3)
  # A coarse grid and four velocities still land close to the shipped grid.
  expect_equal(tbl$B_linear[2], grid_row(7.5, 1.3, 0.24)$B_linear, tolerance = 0.03)

  default_wounds <- suppressMessages(
    model_wound_coefficients(9, needle_diameter = 3.8, model_settings = coarse_model)
  )
  expect_equal(default_wounds$wound_diameter_cm, c(0.38, 0.39, 0.40))
})

test_that("model_wound_coefficients() checks its inputs", {
  expect_error(model_wound_coefficients(5, needle_diameter = 5), "needles overlap")
  expect_error(model_wound_coefficients(5, window = c(1, 100)), "`window`")
  expect_error(model_wound_coefficients(5, wound_diameters = 0.1),
               "at least as wide as the needles")
  expect_error(model_wound_coefficients(5, model_settings = list(grid = 1)),
               "Unknown `model_settings`: grid")
  expect_error(model_wound_coefficients(5, model_settings = list(fit_vc_cm_hr = c(5, 10))),
               "at least four")
  expect_error(model_wound_coefficients(5, cores = 0), "`cores`")
  expect_error(model_wound_coefficients(-5), "`spacing`")
})

test_that("correct_wound() takes the user's own coefficients for other probes", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
    pulse_id = 1:4, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(0.5, 2, 6, 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 1.2)
  expect_error(correct_wound(x, wound_diameter = 0.3),
               "model_wound_coefficients\\(spacing = 12, needle_diameter = 1.27\\)")

  own <- data.frame(wound_diameter_cm = c(0.35, 0.25, 0.30), b = c(2.3, 1.9, 2.1),
                    c = 0, d = 0, B_linear = c(2.4, 2.0, 2.2), r_squared = 1)
  attr(own, "source") <- "sapfluxr wound model"
  attr(own, "spacing_mm") <- 12
  y <- correct_wound(x, wound_diameter = 0.275, coefficients = own)
  expect_equal(velocity(y)$vh_wound_cm_hr, vh$vh_raw_cm_hr * 2.1)
  expect_identical(y$tree$wound$coefficients, "table")
  expect_identical(y$tree$wound$coefficients_source, "sapfluxr wound model")
  expect_true(any(grepl("coefficients = tibble::tibble(wound_diameter_cm = c(0.35, 0.25, 0.3)",
                        write_script(y), fixed = TRUE)))

  attr(own, "spacing_mm") <- 10
  expect_warning(correct_wound(x, wound_diameter = 0.3, coefficients = own),
                 "modelled for 10 mm needle spacing, but the probe spacing is 12 mm")
  expect_error(correct_wound(x, wound_diameter = 0.3, coefficients = own[c("b", "c")]),
               "has no wound_diameter_cm, d, B_linear")
  expect_error(correct_wound(x, wound_diameter = 0.3, coefficients = own[1, ]),
               "at least two rows")
})
