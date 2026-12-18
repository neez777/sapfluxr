# SFM binary raw-temperature files (.bin, revisions R1-0 to R1-6).
#
# The files here are synthetic: write_synthetic_sfm_bin() encodes known
# temperatures with the same tokens, header layout and XOR scrambling as the
# logger, so the reader must give them back exactly. No field data is used,
# except in the last test, which runs only where Grant's local file exists.

sfm_scramble_text <- function(s, len, k0) {
  bytes <- c(as.integer(charToRaw(s)), integer(len))[seq_len(len)]
  as.raw(bitwXor(bytes, (k0 + seq_len(len) - 1L) %% 256L))
}

sfm_f32 <- function(x) writeBin(as.numeric(x), raw(), size = 4, endian = "little")

# One block. `temps` has columns do, di, uo, ui; the file stores each record
# as di, do, ui, uo.
sfm_block <- function(revision, start, temps, rate = 2, description = "Synthetic tree",
                      serial = "SFM00000", extras = NULL, description2 = "Second",
                      serial2 = "SFM00001", salt_seed = 1) {
  old <- revision == "R1-0123"
  n_extra <- c("R1-0123" = 0L, "R1-4" = 0L, "R1-5" = 2L, "R1-6" = 5L)[[revision]]
  if (is.null(extras)) extras <- seq_len(n_extra) + 0.5
  count <- nrow(temps)
  lt <- as.POSIXlt(start, tz = "UTC")

  head <- if (old) {
    c(as.raw(c(0xFF, 0xEF, 0xCD, 0xAB)), as.raw(count))
  } else {
    c(as.raw(c(0xFF, 0xAA, 0xFE, 0xCD)),
      as.raw(c("R1-4" = 14L, "R1-5" = 15L, "R1-6" = 16L)[[revision]]),
      as.raw(c(count %/% 256L, count %% 256L)))
  }
  year <- lt$year + 1900L
  head <- c(head, as.raw(c(year %/% 256L, year %% 256L, lt$mon + 1L, lt$mday,
                           lt$hour, lt$min, as.integer(lt$sec))))
  if (n_extra > 0L) head <- c(head, sfm_f32(extras))
  if (!old) head <- c(head, sfm_f32(rate))
  head <- c(head, sfm_scramble_text(description, 28L, 0xAA),
            sfm_scramble_text(serial, 8L, 0xC6))
  if (revision == "R1-6") {
    head <- c(head, sfm_scramble_text(description2, 28L, 0xCE),
              sfm_scramble_text(serial2, 8L, 0xEA))
  }

  key <- as.integer(charToRaw("ikfYQCYg8IDGrcUq"))
  set.seed(salt_seed)
  salts <- sample(0:255, count, replace = TRUE)
  recs <- lapply(seq_len(count), function(i) {
    plain <- as.integer(sfm_f32(c(temps$di[i], temps$do[i], temps$ui[i], temps$uo[i])))
    c(as.raw(salts[i]), as.raw(bitwXor(bitwXor(plain, key), salts[i])))
  })
  c(head, unlist(recs), as.raw(c(0xAB, 0xCD, 0xEF, 0xFF)))
}

# Float32-exact temperatures, different on every channel so a swapped
# channel cannot pass.
sfm_temps <- function(n, offset = 0) {
  i <- seq_len(n) - 1
  data.frame(do = 20 + offset + i / 8, di = 21 + offset + i / 16,
             uo = 19 + offset + i / 32, ui = 18 + offset + i / 64)
}

write_sfm_file <- function(blocks, fileext = ".bin") {
  f <- withr::local_tempfile(fileext = fileext, .local_envir = parent.frame())
  writeBin(unlist(blocks), f)
  f
}

t0 <- as.POSIXct("2026-08-02 12:00:07", tz = "UTC")

test_that("an R1-0 to R1-3 file decodes to the temperatures written", {
  temps <- sfm_temps(12)
  f <- write_sfm_file(list(sfm_block("R1-0123", t0, temps, description = "Old  logger ",
                                     serial = "SFM0A001")))
  raw <- read_sfm_bin(f)

  expect_identical(raw$revision, "R1-0123")
  expect_identical(raw$skipped_blocks, 0L)
  v <- raw$values
  expect_equal(v[, c("do", "di", "uo", "ui")], temps, ignore_attr = TRUE)
  # old revisions record once a second
  expect_equal(as.numeric(v$datetime - t0, units = "secs"), 0:11)
  expect_identical(raw$blocks$serial, "SFM0A001")
  expect_identical(raw$blocks$description, "Old logger")
  expect_equal(raw$blocks$sample_rate_hz, 1)
  expect_false(any(grepl("^header_value", names(raw$blocks))))
})

test_that("R1-4, R1-5 and R1-6 headers decode", {
  temps <- sfm_temps(6)
  for (rev in c("R1-4", "R1-5", "R1-6")) {
    f <- write_sfm_file(list(sfm_block(rev, t0, temps, rate = 4, serial = "SFM0B999",
                                       description2 = "Probe two", serial2 = "SFM0C111")))
    raw <- read_sfm_bin(f)
    expect_identical(raw$revision, rev)
    expect_equal(raw$values[, c("do", "di", "uo", "ui")], temps, ignore_attr = TRUE)
    expect_equal(as.numeric(raw$values$datetime - t0, units = "secs"), (0:5) / 4)
    expect_identical(raw$blocks$serial, "SFM0B999")
    n_extra <- c("R1-4" = 0L, "R1-5" = 2L, "R1-6" = 5L)[[rev]]
    hv <- unlist(raw$blocks[grepl("^header_value_", names(raw$blocks))])
    expect_equal(as.numeric(hv), seq_len(n_extra) + 0.5)
    if (rev == "R1-6") {
      expect_identical(raw$blocks$description2, "Probe two")
      expect_identical(raw$blocks$serial2, "SFM0C111")
    } else {
      expect_true(is.na(raw$blocks$serial2))
    }
  }
})

test_that("read_heat_pulse reads a multi-block .bin as one pulse per block", {
  starts <- t0 + c(0, 1800, 3600)
  blocks <- lapply(1:3, function(i) {
    sfm_block("R1-5", starts[i], sfm_temps(10, offset = i), salt_seed = i)
  })
  f <- write_sfm_file(blocks)

  expect_identical(detect_format(f), "sfm_bin")
  hp <- read_heat_pulse(f)
  expect_s3_class(hp, "heat_pulse_data")
  expect_identical(hp$metadata$format, "sfm_bin")

  m <- hp$measurements
  expect_named(m, c("pulse_id", "datetime", "do", "di", "uo", "ui"))
  expect_equal(as.vector(table(m$pulse_id)), c(10, 10, 10))
  expected <- do.call(rbind, lapply(1:3, function(i) sfm_temps(10, offset = i)))
  expect_equal(m[, c("do", "di", "uo", "ui")], expected, ignore_attr = TRUE)
  expect_equal(m$datetime[1:3], t0 + c(0, 0.5, 1))
  expect_equal(hp$diagnostics$datetime, starts)
  # R1-5 header values are the battery and external supply voltages.
  expect_equal(hp$diagnostics$batt_volt, rep(1.5, 3))
  expect_equal(hp$diagnostics$external_volt, rep(2.5, 3))
  expect_equal(attr(m$datetime, "tzone"), "UTC")

  dev <- hp$metadata$device
  expect_identical(dev$serial, "SFM00000")
  expect_identical(dev$description, "Synthetic tree")
  expect_identical(dev$file_revision, "R1-5")
  expect_equal(dev$sample_rate_hz, 2)
  expect_equal(nrow(dev$blocks), 3)
  expect_equal(dev$blocks$offset[1], 0)

  # wall-clock time relabelled, not shifted
  perth <- read_heat_pulse(f, tz = "Australia/Perth")
  expect_identical(format(perth$measurements$datetime[1], "%H:%M:%S %Z"), "12:00:07 AWST")
  expect_identical(as.character(attr(hp, "sapfluxr_call")[[1]]), "read_heat_pulse")
})

test_that("a damaged block is skipped and the rest are read", {
  blocks <- lapply(1:3, function(i) {
    sfm_block("R1-4", t0 + (i - 1) * 1800, sfm_temps(8, offset = i))
  })
  # wrong record count in block 2, so its size no longer fits
  blocks[[2]][7] <- as.raw(9L)
  f <- write_sfm_file(blocks)

  raw <- read_sfm_bin(f)
  expect_identical(raw$skipped_blocks, 1L)
  expect_equal(raw$blocks$start, t0 + c(0, 3600))
  expect_equal(raw$values$do[9], sfm_temps(8, offset = 3)$do[1])
  expect_warning(read_sfm_bin_format(f, show_progress = FALSE), "1 damaged block")
})

test_that("unreadable .bin files give clear errors", {
  bad_rev <- sfm_block("R1-5", t0, sfm_temps(3))
  bad_rev[5] <- as.raw(20L)
  expect_error(read_sfm_bin(write_sfm_file(list(bad_rev))), "revision byte")

  truncated <- sfm_block("R1-5", t0, sfm_temps(3))
  expect_error(read_sfm_bin(write_sfm_file(list(truncated[1:60]))), "first data block")

  f <- withr::local_tempfile(fileext = ".bin")
  writeBin(as.raw(1:20), f)
  expect_error(read_sfm_bin(f), "unknown start token")
  expect_false(is_sfm_bin(as.raw(1:3)))
})

test_that("a gzip-compressed .bin reads the same as the plain file", {
  blocks <- lapply(1:2, function(i) sfm_block("R1-6", t0 + (i - 1) * 1800, sfm_temps(5)))
  plain <- write_sfm_file(blocks)
  gz <- withr::local_tempfile(fileext = ".bin.gz")
  con <- gzfile(gz, "wb")
  writeBin(unlist(blocks), con)
  close(con)

  expect_identical(read_heat_pulse(gz)$measurements, read_heat_pulse(plain)$measurements)
})

test_that("a real .bin matches Sap Flow Tool's CSV export of it (local only)", {
  bin <- Sys.getenv("SAPFLUXR_SFM_BIN", "E:/engineer/SFM0B419_part1.bin")
  csv <- sub("\\.bin$", ".csv", bin)
  skip_on_cran()
  skip_if_not(file.exists(bin) && file.exists(csv), "Local SFM .bin and CSV not available")

  hp_bin <- read_heat_pulse(bin)
  # Supply voltages in the header: a lithium cell and a 12 V external supply.
  d <- hp_bin$diagnostics[!is.na(hp_bin$diagnostics$batt_volt), ]
  expect_true(all(d$batt_volt > 3 & d$batt_volt < 4.5))
  expect_true(all(d$external_volt > 10 & d$external_volt < 16))
  from_bin <- hp_bin$measurements
  from_csv <- read_heat_pulse(csv)$measurements
  from_bin <- from_bin[!is.na(from_bin$do), ]
  from_csv <- from_csv[!is.na(from_csv$do), ]
  key <- function(t) format(t, "%Y%m%d%H%M%OS1")
  k <- match(key(from_csv$datetime), key(from_bin$datetime))

  expect_false(anyNA(k))
  expect_equal(nrow(from_bin), nrow(from_csv))
  expect_equal(from_bin$pulse_id[k], from_csv$pulse_id)
  for (ch in c("do", "di", "uo", "ui")) {
    expect_lt(max(abs(from_bin[[ch]][k] - from_csv[[ch]])), 1e-6)
  }
})

test_that("a .bin file joining two loggers' downloads splits into deployments", {
  starts <- t0 + c(0, 1800, 3600, 3 * 86400, 3 * 86400 + 1800)
  serials <- c("SFM0A001", "SFM0A001", "SFM0A001", "SFM0A002", "SFM0A002")
  blocks <- lapply(seq_along(starts), function(i) {
    sfm_block("R1-5", starts[i], sfm_temps(10, offset = i), serial = serials[i],
              salt_seed = i)
  })
  hp <- read_heat_pulse(write_sfm_file(blocks))
  expect_identical(hp$diagnostics$logger_serial, serials)

  d <- find_deployments(hp)
  expect_identical(d$deployment_id, c("SFM0A001_20260802", "SFM0A002_20260805"))
  expect_equal(d$n_pulses, c(3L, 2L))

  b <- select_deployment(hp, "SFM0A002_20260805")
  expect_equal(sort(unique(b$measurements$pulse_id)), 4:5)
  expect_identical(b$metadata$device$serial, "SFM0A002")
  expect_equal(b$metadata$device$blocks$block, 4:5)
  expect_identical(as.character(attr(b, "sapfluxr_call")[[1]]), "select_deployment")
})

test_that("R1-6 header values become diagnostics and the pulse duration", {
  # battery V, external V, pulse duration s, battery deg C, external mA
  extras <- function(i) c(4.1, 12.5 + i, 3.35, 18 + i, 40 * i)
  blocks <- lapply(1:3, function(i) {
    sfm_block("R1-6", t0 + (i - 1) * 1800, sfm_temps(5), extras = extras(i))
  })
  hp <- read_heat_pulse(write_sfm_file(blocks))
  d <- hp$diagnostics
  expect_equal(d$batt_volt, rep(4.1, 3))
  expect_equal(d$external_volt, 12.5 + 1:3)
  expect_equal(d$heat_pulse_duration_s, rep(3.35, 3))
  expect_equal(d$battery_temp_c, 18 + 1:3)
  expect_equal(d$external_current_ma, 40 * 1:3)
  expect_identical(hp$metadata$device$heat_pulse_duration, 3.35)

  # R1-5 files do not record it.
  r15 <- read_heat_pulse(write_sfm_file(list(sfm_block("R1-5", t0, sfm_temps(5)))))
  expect_null(r15$metadata$device$heat_pulse_duration)
  expect_false("heat_pulse_duration_s" %in% names(r15$diagnostics))

  # A duration that changes within a file: the median, with a warning.
  mixed <- lapply(1:3, function(i) {
    sfm_block("R1-6", t0 + (i - 1) * 1800, sfm_temps(5),
              extras = c(4.1, 12, c(3, 3.35, 3.35)[i], 18, 0))
  })
  expect_warning(hm <- read_heat_pulse(write_sfm_file(mixed)), "varies")
  expect_equal(hm$metadata$device$heat_pulse_duration, 3.35)
})

test_that("sapflow() takes the pulse duration from the logger file over a preset", {
  blocks <- lapply(1:2, function(i) {
    sfm_block("R1-6", t0 + (i - 1) * 1800, sfm_temps(5), extras = c(4.1, 12, 3.35, 18, 0))
  })
  hp <- read_heat_pulse(write_sfm_file(blocks))

  expect_message(x <- sapflow(pulses = hp, probe = "symmetrical", site = list(tz = "UTC")),
                 "3.35 s, from the logger file")
  expect_equal(x$tree$probe$heat_pulse_duration, 3.35)
  expect_equal(x$tree$device$heat_pulse_duration, 3.35)
  expect_equal(velocity_parameters(x, k = 0.0025)$heat_pulse_duration, 3.35)

  # A probe settings file is the user's choice: kept, with a note.
  yml <- system.file("configurations", "probe_symmetrical.yaml", package = "sapfluxr")
  expect_message(y <- sapflow(pulses = hp, probe = yml, site = list(tz = "UTC")),
                 "which is used")
  expect_equal(y$tree$probe$heat_pulse_duration, 2)

  # A probe object built by the user is not modified.
  own <- load_probe_config("symmetrical", custom_params = list(heat_pulse_duration = 3))
  z <- suppressMessages(sapflow(pulses = hp, probe = own, site = list(tz = "UTC")))
  expect_equal(z$tree$probe$heat_pulse_duration, 3)
  expect_equal(own$heat_pulse_duration, 3)
})

test_that("a block with a damaged sample rate takes the file's rate", {
  blocks <- lapply(1:3, function(i) {
    sfm_block("R1-4", t0 + (i - 1) * 1800, sfm_temps(6), rate = if (i == 2) NaN else 4,
              salt_seed = i)
  })
  f <- write_sfm_file(blocks)
  expect_warning(raw <- read_sfm_bin(f), "1 block\\(s\\).*usual rate of 4 Hz")
  expect_equal(raw$blocks$sample_rate_hz, c(4, 4, 4))
  second <- raw$values$datetime[raw$values$block == 2]
  expect_equal(as.numeric(second - (t0 + 1800), units = "secs"), (0:5) / 4)
})

# Three parts of one record, written to their own folder.
write_sfm_parts <- function(n_parts = 3, per_part = 2, serials = "SFM0A001", overlap = FALSE,
                            dir = withr::local_tempdir(.local_envir = parent.frame())) {
  serials <- rep_len(serials, n_parts)
  for (p in seq_len(n_parts)) {
    idx <- (p - 1) * per_part + seq_len(per_part)
    if (overlap && p > 1) idx <- c(min(idx) - 1, idx)
    blocks <- lapply(idx, function(i) {
      sfm_block("R1-5", t0 + (i - 1) * 1800, sfm_temps(4, offset = i), serial = serials[p],
                salt_seed = i)
    })
    writeBin(unlist(blocks), file.path(dir, sprintf("SFM0A001_part%d.bin", p)))
  }
  dir
}

test_that("find_file_parts() lists a split file's parts in order", {
  dir <- write_sfm_parts(3)
  file.create(file.path(dir, c("other_part1.bin", "SFM0A001_part1.csv", "notes.txt")))
  parts <- find_file_parts(file.path(dir, "SFM0A001_part2.bin"))
  expect_identical(basename(parts), sprintf("SFM0A001_part%d.bin", 1:3))

  plain <- file.path(dir, "notes.txt")
  expect_identical(find_file_parts(plain), plain)

  file.remove(file.path(dir, "SFM0A001_part2.bin"))
  expect_warning(parts <- find_file_parts(file.path(dir, "SFM0A001_part3.bin")),
                 "Part\\(s\\) 2 of 'SFM0A001.bin' not found")
  expect_length(parts, 2)
  expect_error(find_file_parts(file.path(dir, "nothing_part1.bin")), "File not found")
})

test_that("the parts of a split .bin read as one record", {
  dir <- write_sfm_parts(3)
  parts <- find_file_parts(file.path(dir, "SFM0A001_part1.bin"))
  expect_message(one <- read_heat_pulse(parts[2]), "part 2 of a split file; 3 parts")
  expect_equal(nrow(one$diagnostics), 2)

  # Given in any order, the pulses come out in time order, numbered through.
  hp <- read_heat_pulse(rev(parts))
  d <- hp$diagnostics
  expect_equal(d$pulse_id, 1:6)
  expect_equal(d$datetime, t0 + (0:5) * 1800)
  expect_identical(d$source_file, rep(sprintf("SFM0A001_part%d.bin", 1:3), each = 2))
  m <- hp$measurements
  expect_equal(as.vector(table(m$pulse_id)), rep(4, 6))
  expect_equal(m$do[m$pulse_id == 4], sfm_temps(4, offset = 4)$do)

  expect_identical(hp$metadata$file_name, basename(rev(parts)))
  expect_equal(hp$metadata$n_pulses, 6)
  expect_equal(hp$metadata$files$n_pulses, c(2, 2, 2))
  expect_equal(hp$metadata$device$blocks$block, 1:6)
  expect_identical(hp$metadata$device$serial, "SFM0A001")

  # The recorded call reads all the files again.
  call <- attr(hp, "sapfluxr_call")
  expect_identical(eval(call$file), rev(parts))
})

test_that("joined parts keep one copy of a repeated pulse", {
  dir <- write_sfm_parts(2, per_part = 3, overlap = TRUE)
  parts <- find_file_parts(file.path(dir, "SFM0A001_part1.bin"))
  expect_message(hp <- read_heat_pulse(parts), "Dropped 1 pulse")
  expect_equal(hp$diagnostics$datetime, t0 + (0:5) * 1800)
  expect_equal(hp$diagnostics$source_file[3], "SFM0A001_part1.bin")
  expect_equal(nrow(hp$measurements), 6 * 4)
})

test_that("parts from different loggers or with gaps in numbering are reported", {
  dir <- write_sfm_parts(2, serials = c("SFM0A001", "SFM0A999"))
  parts <- find_file_parts(file.path(dir, "SFM0A001_part1.bin"))
  expect_error(read_heat_pulse(parts), "different loggers \\(SFM0A001, SFM0A999\\)")

  dir <- write_sfm_parts(3)
  parts <- file.path(dir, sprintf("SFM0A001_part%d.bin", c(1, 3)))
  expect_warning(hp <- read_heat_pulse(parts), "Part\\(s\\) 2 of 'SFM0A001.bin' not found")
  expect_equal(nrow(hp$diagnostics), 4)
  expect_error(read_heat_pulse(c(parts[1], NA)), "non-empty character vector")
})

test_that("the split Coolibah record reads as one (local only)", {
  dir <- Sys.getenv("SAPFLUXR_SPLIT_BIN_DIR",
                    "C:/Users/neez/OneDrive/Documents/Uni/VLS550/Files from Tim/Coolibah data")
  first <- file.path(dir, "SFM1B70P_part1.bin")
  skip_on_cran()
  skip_if_not(file.exists(first), "Local split .bin files not available")

  parts <- find_file_parts(first)
  expect_length(parts, 5)
  hp <- suppressWarnings(read_heat_pulse(parts))
  d <- hp$diagnostics
  expect_equal(nrow(d), 4380)
  expect_false(is.unsorted(d$datetime))
  expect_equal(hp$metadata$files$n_pulses, c(922, 921, 921, 922, 694))
  # Apart from the first pulse, every pulse follows the last by 30 minutes
  # (to within the second or so the logger clock wavers).
  expect_true(all(round(as.numeric(diff(d$datetime[-1]), units = "mins")) == 30))
  # No pulse runs into the next one (a damaged rate would stretch it).
  last_time <- tapply(as.numeric(hp$measurements$datetime), hp$measurements$pulse_id, max)
  expect_true(all(last_time[-length(last_time)] < as.numeric(d$datetime[-1])))
})
