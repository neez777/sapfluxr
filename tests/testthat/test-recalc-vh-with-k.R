# recalc_vh_with_k(): a new diffusivity must reach every velocity column that
# downstream steps read, and must not be applied after corrections.

fx_k <- make_sfm1_fixture()
base_vh <- function() {
  x <- suppressMessages(read_vh_summary(fx_k$path))
  select_deployment(x, "SFM1TEST1_20240312")
}

test_that("recalc_vh_with_k updates raw, current and best-estimate velocity together", {
  x <- base_vh()
  y <- suppressMessages(recalc_vh_with_k(x, k_new = 0.0030))

  expected <- (0.0030 / 0.5) * log(x$temp_ratio) * 3600
  expect_equal(y$Vh_cm_hr_raw, expected)
  expect_equal(y$Vh_cm_hr, expected)
  expect_equal(y$Vs_cm_hr, expected)
  expect_equal(attr(y, "diffusivity"), 0.0030)
  expect_equal(attr(y, "original_k"), 0.0025)
})

test_that("recalc_vh_with_k keeps the class and the import attributes", {
  x <- base_vh()
  y <- suppressMessages(recalc_vh_with_k(x, k_new = 0.0030))
  expect_s3_class(y, "vh_results")
  expect_identical(attr(y, "data_source"), "logger_summary")
  expect_equal(nrow(attr(y, "source_records")), nrow(attr(x, "source_records")))
  expect_identical(attr(y, "current_vh_column"), "Vh_cm_hr_raw")
})

test_that("rows without a usable ratio are left untouched", {
  x <- suppressMessages(read_vh_summary(fx_k$path))
  y <- suppressMessages(recalc_vh_with_k(x, k_new = 0.0030))

  no_ratio <- is.na(x$temp_ratio)
  expect_true(any(no_ratio))
  expect_true(all(is.na(y$Vh_cm_hr_raw[no_ratio])))
  expect_identical(y$quality_flag, x$quality_flag)
})

test_that("recalc_vh_with_k refuses to run after corrections have been applied", {
  x <- base_vh()
  attr(x, "corrections_applied") <- "spacing"
  expect_error(recalc_vh_with_k(x, k_new = 0.0030), "before")
})

test_that("recalc_vh_with_k warns about methods it cannot recalculate", {
  x <- base_vh()
  x$method[1] <- "Tmax_Coh"
  y <- NULL
  suppressMessages(expect_warning(y <- recalc_vh_with_k(x, k_new = 0.0030), "Tmax_Coh"))
  expect_equal(y$Vh_cm_hr[1], x$Vh_cm_hr[1])
})

test_that("recalc_vh_with_k still validates its inputs", {
  x <- base_vh()
  expect_error(recalc_vh_with_k(as.data.frame(x)[, 1:3], k_new = 0.003), "vh_results")
  expect_error(recalc_vh_with_k(x, k_new = -1), "positive")
  x$temp_ratio <- NULL
  expect_error(recalc_vh_with_k(x, k_new = 0.003), "temp_ratio")
})
