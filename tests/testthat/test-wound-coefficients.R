grid_row <- function(spacing_mm, needle_mm, wound_cm) {
  g <- sapfluxr:::wound_coefficient_grid()
  g[abs(g$spacing_mm - spacing_mm) < 1e-6 & abs(g$needle_diameter_mm - needle_mm) < 1e-6 &
      abs(g$wound_diameter_cm - wound_cm) < 1e-9, ]
}

# A sapflow object with four HRM readings and the given needle spacing (cm).
probe_at <- function(spacing_cm) {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
    pulse_id = 1:4, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(0.5, 2, 6, 10)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", tree = "generic",
               site = list(tz = "UTC"))
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = spacing_cm)
  x
}
raw <- c(0.5, 2, 6, 10)

# A coefficient file as sapfluxrwound writes it, for two probes.
coefficient_file <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  tbl <- rbind(
    data.frame(spacing_mm = 12, needle_diameter_mm = 1.3, wound_diameter_cm = c(0.25, 0.30, 0.35),
               B_linear = c(2.0, 2.2, 2.4)),
    data.frame(spacing_mm = 7, needle_diameter_mm = 1.3, wound_diameter_cm = c(0.20, 0.30),
               B_linear = c(1.7, 2.1))
  )
  tbl <- cbind(tbl, pulse_s = 2, b = tbl$B_linear - 0.1, c = 0, d = 0, r_squared = 1,
               source = "sapfluxrwound 0.1.0")
  writeLines("# Wound correction coefficients for heat ratio method sap flow probes", path)
  suppressWarnings(utils::write.table(tbl, path, append = TRUE, sep = ",", row.names = FALSE))
  path
}

test_that("the modelled grid covers 7.5 and 8 mm spacing and 1.0-2.0 mm needles", {
  expect_named(sapfluxr:::wound_coefficient_tables(), c("5mm", "6mm"))
  g <- sapfluxr:::wound_coefficient_grid()
  expect_equal(sort(unique(g$spacing_mm)), c(7.5, 8))
  expect_equal(sort(unique(g$needle_diameter_mm)), seq(1, 2, by = 0.1))
  expect_gt(min(g$r_squared), 0.999)
  expect_identical(nrow(g), 572L)
  expect_match(g$source, "^sapfluxrwound [0-9.]+$")
  geometry <- g[c("spacing_mm", "needle_diameter_mm")]
  expect_true(all(tapply(g$B_linear, geometry, function(b) all(diff(b) > 0))))
  # Wounds run from the needle diameter (the drilled hole) to 0.40 cm.
  first <- tapply(g$wound_diameter_cm, geometry, min)
  needle <- matrix(as.numeric(colnames(first)), nrow(first), ncol(first), byrow = TRUE)
  expect_equal(unname(first), needle / 10, ignore_attr = TRUE)
  expect_true(all(tapply(g$wound_diameter_cm, geometry, max) == 0.40))
  expect_identical(sapfluxr:::wound_coefficient_choices(), c("5mm", "6mm", "7.5mm", "8mm"))
})

test_that("modelled coefficients match the grid and interpolate bilinearly", {
  at_point <- sapfluxr:::wound_coefficients_for(0.24, 0.75, 1.3)
  row <- grid_row(7.5, 1.3, 0.24)
  expect_equal(c(at_point$b, at_point$c, at_point$d, at_point$B),
               c(row$b, row$c, row$d, row$B_linear))
  expect_match(at_point$info$source, "^sapfluxrwound")
  expect_identical(at_point$info$coefficients, "7.5mm")

  # Halfway between spacings and needle diameters: the mean of the corners.
  mid <- sapfluxr:::wound_coefficients_for(0.24, 0.775, 1.35)
  corners <- c(grid_row(7.5, 1.3, 0.24)$B_linear, grid_row(7.5, 1.4, 0.24)$B_linear,
               grid_row(8, 1.3, 0.24)$B_linear, grid_row(8, 1.4, 0.24)$B_linear)
  expect_equal(mid$B, mean(corners))
  expect_equal(mid$info$spacing_mm, 7.75)

  # Between wound widths too.
  between <- sapfluxr:::wound_coefficients_for(0.245, 0.75, 1.3)
  expect_equal(between$B, mean(c(grid_row(7.5, 1.3, 0.24)$B_linear,
                                 grid_row(7.5, 1.3, 0.25)$B_linear)))
})

test_that("needles and wounds outside the coefficients warn", {
  expect_warning(
    big <- sapfluxr:::wound_coefficients_for(0.30, 0.8, 2.5),
    "for 1.0 to 2.0 mm needles.*spacing = 8, needle_diameter = 2.5"
  )
  expect_equal(big$B, grid_row(8, 2, 0.30)$B_linear)
  expect_equal(big$info$needle_diameter_mm, 2)
  expect_warning(sapfluxr:::wound_coefficients_for(0.12, 0.8, 1.3), "below table minimum")
  expect_no_warning(at_hole <- sapfluxr:::wound_coefficients_for(0.13, 0.8, 1.3))
  expect_equal(at_hole$B, grid_row(8, 1.3, 0.13)$B_linear)
  expect_warning(sapfluxr:::wound_coefficients_for(0.45, 0.8, 1.3), "above table maximum")

  # The published tables are for 1.3 mm needles; 1.27 mm is close enough.
  expect_no_warning(sapfluxr:::wound_coefficients_for(0.2, 0.5, 1.27))
  expect_warning(thick <- sapfluxr:::wound_coefficients_for(0.2, 0.5, 1.8),
                 "for 1.3 mm needles, and these are 1.8 mm")
  expect_equal(thick$B, 1.9216)
  # Asked for by name, a table is used as it is.
  expect_no_warning(sapfluxr:::wound_coefficients_for(0.2, 0.5, 1.8, coefficients = "5mm"))
})

test_that("wound_coverage() says what a probe would use", {
  expect_identical(wound_coverage(5)$status, "covered")
  expect_null(wound_coverage(5)$code)
  expect_identical(wound_coverage(6.04, 1.27)$status, "covered")
  expect_identical(wound_coverage(7.75, 1.8)$status, "covered")
  expect_identical(wound_coverage(5, 2)$status, "nearest needle")
  expect_identical(wound_coverage(8, 0.8)$status, "nearest needle")

  vine <- wound_coverage(7)
  expect_identical(vine$status, "not covered")
  expect_match(vine$message, "7 mm needle spacing: sapfluxr has them for 5, 6 and 7.5 to 8 mm")
  expect_match(vine$code[2], "wound_coefficients(spacing = 7, needle_diameter = 1.3)",
               fixed = TRUE)
  expect_silent(lapply(vine$code, function(line) parse(text = line)))
  for (mm in c(5.5, 7.3, 8.2, 10, 12)) {
    expect_identical(wound_coverage(mm)$status, "not covered")
  }
  # A sapflow object is checked at the spacing and needles its correction uses.
  expect_identical(wound_coverage(probe_at(0.5))$status, "covered")
  expect_match(wound_coverage(probe_at(0.7))$code[2], "spacing = 7, needle_diameter = 1.27")
  expect_error(wound_coverage(sapflow(velocity = make_velocity())), "Probe spacing is unknown")
  expect_error(wound_coverage(-1), "`spacing`")
  expect_error(wound_coverage(5, "thick"), "`needle_diameter`")
})

test_that("spacings without coefficients stop with the choices", {
  expect_error(sapfluxr:::wound_coefficients_for(0.2, 0.7, 1.3),
               "7 mm needle spacing.*\"7.5mm\", \"8mm\".*spacing = 7, needle_diameter = 1.3")
  expect_error(sapfluxr:::wound_coefficients_for(0.2, 0.75, 1.3, coefficients = "10mm"),
               "one of \"5mm\", \"6mm\", \"7.5mm\", \"8mm\", the path")
  published <- sapfluxr:::wound_coefficients_for(0.2, 0.75, 1.3, coefficients = "5mm")
  expect_equal(published$B, 1.9216)
  expect_identical(published$info$source, "Burgess et al. (2001)")
})

test_that("correct_wound() uses the modelled grid at the probe's spacing and needle", {
  x <- probe_at(0.75)
  # The symmetrical probe has 1.27 mm needles: 70% of the way from 1.2 to 1.3.
  y <- correct_wound(x, wound_diameter = 0.2)
  b <- 0.3 * grid_row(7.5, 1.2, 0.2)$B_linear + 0.7 * grid_row(7.5, 1.3, 0.2)$B_linear
  expect_equal(velocity(y)$vh_wound_cm_hr, raw * b)
  expect_identical(y$tree$wound$coefficients, "7.5mm")
  expect_match(y$tree$wound$coefficients_source, "^sapfluxrwound")
  expect_equal(y$tree$wound$needle_diameter_mm, 1.27)
  expect_equal(y$tree$wound$spacing_mm, 7.5)

  # needle_diameter overrides the probe; coefficients picks the spacing.
  z <- correct_wound(x, wound_diameter = 0.24, coefficients = "8mm", needle_diameter = 1.8)
  expect_equal(velocity(z)$vh_wound_cm_hr, raw * grid_row(8, 1.8, 0.24)$B_linear)
  expect_equal(z$tree$wound$needle_diameter_mm, 1.8)
  expect_true(any(grepl("needle_diameter = 1.8", write_script(z), fixed = TRUE)))

  expect_error(correct_wound(x, wound_diameter = 0.2, needle_diameter = -1),
               "single positive number")
})

test_that("correct_wound() reads a coefficient file and picks the probe's rows", {
  path <- coefficient_file()
  expect_no_warning(y <- correct_wound(probe_at(1.2), wound_diameter = 0.275,
                                       coefficients = path))
  expect_equal(velocity(y)$vh_wound_cm_hr, raw * 2.1)
  expect_identical(y$tree$wound$coefficients, basename(path))
  expect_identical(y$tree$wound$coefficients_source, "sapfluxrwound 0.1.0")
  expect_equal(y$tree$wound$spacing_mm, 12)
  expect_equal(y$tree$wound$needle_diameter_mm, 1.3)

  seven <- correct_wound(probe_at(0.7), wound_diameter = 0.25, coefficients = path)
  expect_equal(velocity(seven)$vh_wound_cm_hr, raw * 1.9)

  # The wrong file for the probe warns.
  expect_warning(correct_wound(probe_at(0.9), wound_diameter = 0.25, coefficients = path),
                 "is for 7 mm needle spacing, but the probe spacing is 9 mm")
  expect_warning(correct_wound(probe_at(0.7), wound_diameter = 0.25, coefficients = path,
                               needle_diameter = 2),
                 "is for 1.3 mm needles, but the probe's are 2 mm")
})

test_that("coefficients for a different thermal diffusivity give a warning", {
  # As sapfluxrwound writes them: 12 mm at 0.0025, 7 mm at 0.0020 cm^2/s.
  tbl <- read_wound_coefficients(coefficient_file())
  tbl$diffusivity_cm2_s <- ifelse(tbl$spacing_mm == 12, 0.0025, 0.0020)
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(tbl, path, row.names = FALSE)
  correct <- function(x, coefficients = path) {
    correct_wound(x, wound_diameter = 0.25, coefficients = coefficients)
  }
  with_k <- function(x, k) {
    x$tree$velocity_parameters$k <- k
    x
  }

  # Velocities calculated with 0.0025. Only this probe's rows count, and the
  # warning doesn't change the result.
  expect_warning(y <- correct(probe_at(0.7)), paste0(
    "diffusivity of 0.002 cm\\^2/s, but the velocities were calculated with 0.0025, ",
    "so the correction will be too large.*",
    "wound_coefficients\\(spacing = 7, needle_diameter = 1.27, diffusivity = 0.0025\\)"
  ))
  expect_equal(velocity(y)$vh_wound_cm_hr, raw * 1.9)
  expect_no_warning(correct(probe_at(1.2)))
  expect_warning(correct(probe_at(0.7), tbl), "The `coefficients` table is for wood")

  # Up to 5% apart is close enough, unless the setting says otherwise.
  expect_no_warning(correct(with_k(probe_at(0.7), 0.0020)))
  expect_no_warning(correct(with_k(probe_at(0.7), 0.0020 / 1.049)))
  expect_warning(correct(with_k(probe_at(0.7), 0.0020 / 1.051)), "calculated with 0.0019,")
  strict <- with_k(probe_at(0.7), 0.0020 / 1.049)
  strict$config$wound_coefficients$diffusivity_tolerance_percent <- 1
  expect_warning(correct(strict), "calculated with 0.00191,")

  # sapfluxr's own coefficients never warn.
  expect_no_warning(correct(with_k(probe_at(0.5), 0.0020), NULL))
  expect_no_warning(correct(with_k(probe_at(0.75), 0.0020), "8mm"))
})

test_that("imported velocities are checked against the logger's thermal diffusivity", {
  own <- data.frame(wound_diameter_cm = c(0.2, 0.3), b = 1.9, c = 0, d = 0, B_linear = 2,
                    diffusivity_cm2_s = 0.0030)
  v <- make_velocity(n = 6)
  v$temp_ratio <- exp(v$vh_raw_cm_hr * 0.5 / (0.0030 * 3600))
  start <- function(logger_k) {
    attr(v, "sapfluxr_device") <- list(k = logger_k, probe_spacing = 0.5)
    sapflow(velocity = v, probe = "symmetrical", site = list(tz = "UTC"),
            tree = load_tree("generic", overrides = list(thermal_diffusivity_cm2_s = 0.0020)))
  }
  correct <- function(x) correct_wound(x, wound_diameter = 0.2, coefficients = own)

  # The logger used 0.0030, as the coefficients do; the tree's is another matter.
  seen <- testthat::capture_warnings(correct(start(0.0030)))
  expect_length(seen, 1L)
  expect_match(seen, "logger's thermal diffusivity")
  # Recalculated with the tree's, they no longer match.
  expect_warning(correct(calc_velocity(start(0.0030))),
                 "diffusivity of 0.003 cm\\^2/s, but the velocities were calculated with 0.002, .*too small")
  # An unknown one is not guessed.
  expect_no_warning(correct(start(NULL)))
  expect_no_warning(correct(start(NA_real_)))
})

test_that("the commands for a missing file ask for the velocities' diffusivity", {
  x <- probe_at(0.7)
  x$tree$velocity_parameters$k <- 0.00204
  code <- wound_coverage(x)$code
  expect_match(code[2], "needle_diameter = 1.27, diffusivity = 0.00204)", fixed = TRUE)
  expect_match(code[3], '"wound_7mm_needle_1.27mm_k0.00204.csv"', fixed = TRUE)
  expect_error(correct_wound(x, wound_diameter = 0.2), "diffusivity = 0.00204")
  expect_no_match(wound_coverage(7)$code, "diffusivity")
  expect_match(wound_coverage(7)$code[3], '"wound_7mm_needle_1.3mm.csv"', fixed = TRUE)

  # Before the velocities are calculated, the tree's value is the one they'll get.
  pulses <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", tree = "generic",
                    site = list(tz = "UTC"))
  expect_equal(sapfluxr:::velocity_diffusivity(pulses),
               pulses$tree$settings$derived$thermal_diffusivity_cm2_s)
})

test_that("a script names the coefficient file by its full path", {
  path <- coefficient_file()
  withr::local_dir(dirname(path))
  y <- correct_wound(probe_at(1.2), wound_diameter = 0.275, coefficients = basename(path))
  full <- normalizePath(path, winslash = "/")
  expect_true(any(grepl(paste0('coefficients = "', full, '"'), write_script(y), fixed = TRUE)))
})

test_that("read_wound_coefficients() checks the file", {
  path <- coefficient_file()
  tbl <- read_wound_coefficients(path)
  expect_identical(nrow(tbl), 5L)
  expect_equal(unique(tbl$spacing_mm), c(12, 7))

  expect_error(read_wound_coefficients("no_such_file.csv"), "Can't find")
  expect_error(correct_wound(probe_at(1.2), wound_diameter = 0.3, coefficients = "missing.csv"),
               "Can't find")
  expect_error(read_wound_coefficients(NULL), "`file`")
  other <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), other)
  expect_error(read_wound_coefficients(other), "not a wound coefficient file.*spacing_mm")
  file.create(other)
  expect_error(read_wound_coefficients(other), "not a wound coefficient file")
  tbl$b[2] <- NA
  utils::write.csv(tbl, other, row.names = FALSE)
  expect_error(read_wound_coefficients(other), "missing or unreadable numbers in b")
})

test_that("correct_wound() takes a table of the user's own", {
  x <- probe_at(1.2)
  own <- data.frame(wound_diameter_cm = c(0.35, 0.25, 0.30), b = c(2.3, 1.9, 2.1),
                    c = 0, d = 0, B_linear = c(2.4, 2.0, 2.2), r_squared = 1)
  y <- correct_wound(x, wound_diameter = 0.275, coefficients = own)
  expect_equal(velocity(y)$vh_wound_cm_hr, raw * 2.1)
  expect_identical(y$tree$wound$coefficients, "table")
  expect_identical(y$tree$wound$coefficients_source, "user-supplied table")
  expect_true(any(grepl("coefficients = tibble::tibble(wound_diameter_cm = c(0.35, 0.25, 0.3)",
                        one_line(write_script(y)), fixed = TRUE)))

  own$spacing_mm <- 10
  own$needle_diameter_mm <- 1.3
  expect_warning(correct_wound(x, wound_diameter = 0.3, coefficients = own),
                 "for 10 mm needle spacing, but the probe spacing is 12 mm")
  expect_error(correct_wound(x, wound_diameter = 0.3, coefficients = own[c("b", "c")]),
               "has no wound_diameter_cm, d, B_linear")
  expect_error(suppressWarnings(correct_wound(x, wound_diameter = 0.3, coefficients = own[1, ])),
               "at least two rows")
})
