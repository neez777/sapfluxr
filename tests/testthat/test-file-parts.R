# Names of split files, and an ICT text record split into two parts.

test_that("part names are recognised with a separator before 'part'", {
  info <- parse_file_parts(c("a/SFM1B70P_part1.bin", "b/tree-Part12.txt.gz",
                             "c/data.csv", "d/counterpart1.txt", "e/x part 3.csv"))
  expect_identical(info$stem, c("SFM1B70P", "tree", NA, NA, "x"))
  expect_identical(info$part, c(1L, 12L, NA, NA, 3L))
  expect_identical(info$ext, c(".bin", ".txt.gz", NA, NA, ".csv"))
  expect_identical(format_part_numbers(c(2L, 3L, 5L)), "2, 3 and 5")
  expect_identical(format_part_numbers(c(3L, 5L)), "3 and 5")
})

test_that("an ICT record split in two reads back as the whole file", {
  src <- system.file("extdata", "Sample_HeatPulse_Data.txt.gz", package = "sapfluxr")
  txt <- paste(readLines(src, warn = FALSE), collapse = "\n")
  starts <- gregexpr('{"date"', txt, fixed = TRUE)[[1]]
  dir <- withr::local_tempdir()
  # Pulse 29 is in neither part.
  writeLines(substr(txt, 1, starts[29] - 1), file.path(dir, "tree_part1.txt"))
  writeLines(paste0("[", substr(txt, starts[30], nchar(txt))), file.path(dir, "tree_part2.txt"))

  full <- read_heat_pulse(src)
  both <- read_heat_pulse(find_file_parts(file.path(dir, "tree_part1.txt")))
  d <- both$diagnostics
  expect_equal(nrow(d), nrow(full$diagnostics))
  expect_equal(d$datetime[-29], full$diagnostics$datetime[-29])
  # The pulse missing at the join gets a placeholder, as within one file.
  expect_true(d$is_missing_pulse[29])
  expect_true(is.na(d$source_file[29]))
  expect_equal(sum(d$is_missing_pulse), sum(full$diagnostics$is_missing_pulse) + 1)

  kept <- full$measurements[full$measurements$pulse_id != 29, ]
  expect_equal(both$measurements$do, kept$do)
  expect_equal(both$measurements$pulse_id, kept$pulse_id)
  expect_identical(attr(both$measurements$datetime, "tzone"), "UTC")
  expect_equal(both$metadata$n_missing_pulses, sum(d$is_missing_pulse))
})
