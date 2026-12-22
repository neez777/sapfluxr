# tests/testthat/test-wound-correction.R
# Tests for wound correction functionality

test_that("wound coefficient lookup tables are valid", {

 # Check 5mm table structure
 expect_true(exists("wound_coefficients_5mm", envir = asNamespace("sapfluxr")))

 coef_5mm <- sapfluxr:::wound_coefficients_5mm
 expect_s3_class(coef_5mm, "data.frame")
 expect_true(all(c("wound_diameter_cm", "b", "c", "d", "B_linear", "r_squared") %in% names(coef_5mm)))
 # The widths in Burgess et al. (2001) Table 1
 widths <- c(0.17, 0.18, 0.19, 0.20, 0.21, 0.22, 0.23, 0.24, 0.26, 0.28, 0.30)
 expect_equal(coef_5mm$wound_diameter_cm, widths)

 # Check values are reasonable
 expect_true(all(coef_5mm$wound_diameter_cm >= 0.15 & coef_5mm$wound_diameter_cm <= 0.35))
 expect_true(all(coef_5mm$B_linear >= 1.5 & coef_5mm$B_linear <= 3.0))
 expect_true(all(coef_5mm$r_squared >= 0.99))

 # Check 6mm table
 coef_6mm <- sapfluxr:::wound_coefficients_6mm
 expect_s3_class(coef_6mm, "data.frame")
 expect_equal(coef_6mm$wound_diameter_cm, widths)
 expect_equal(coef_6mm$b, c(1.6565, 1.7077, 1.7701, 1.8292, 1.8909, 1.9554, 2.0226, 2.0685, 2.1932, 2.3448, 2.4908))
})

test_that("get_wound_correction_coefficient returns correct values", {

 # Exact match from table (5mm, 0.20 cm wound) — function returns list(b, c, d, B)
 B <- sapfluxr:::get_wound_correction_coefficient(0.20, "5mm")
 expect_equal(B$B, 1.9216)

 # Exact match from 6mm table
 B_6mm <- sapfluxr:::get_wound_correction_coefficient(0.20, "6mm")
 expect_equal(B_6mm$B, 1.8905)

 # Interpolation between table values
 B_interp <- sapfluxr:::get_wound_correction_coefficient(0.195, "5mm")
 expect_true(B_interp$B > 1.8568 && B_interp$B < 1.9216)  # Between 0.19 and 0.20

 # 0.25 cm is not a published width: midway between 0.24 and 0.26
 expect_equal(sapfluxr:::get_wound_correction_coefficient(0.25, "5mm")$B, (2.1825 + 2.3176) / 2)

 # Edge cases - should warn and return boundary values
 expect_warning(
   B_low <- sapfluxr:::get_wound_correction_coefficient(0.10, "5mm"),
   "below table minimum"
 )
 expect_equal(B_low$B, min(sapfluxr:::wound_coefficients_5mm$B_linear))

 expect_warning(
   B_high <- sapfluxr:::get_wound_correction_coefficient(0.40, "5mm"),
   "above table maximum"
 )
 expect_equal(B_high$B, max(sapfluxr:::wound_coefficients_5mm$B_linear))
})

