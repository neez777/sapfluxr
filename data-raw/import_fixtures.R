# Build the small import test fixtures in tests/testthat/fixtures/import/ from
# Grant's test files (E:/R/project/test_data, not in the repository).
#
# Sharing (Grant, 2026-12-01):
#   - weather.csv, all_dendro_2024_2025.csv, ict_hrm_device*.csv: slices may be
#     shipped with some numbers changed: dates shifted, ids renamed, values
#     perturbed. Header layout is kept byte for byte.
#   - ict_raw_7mm.csv (Tim Bleby's grapevine): a real slice may be shipped.
#   - edaphic_preprocessed.dat: must not be shared; its fixture is fully
#     synthetic (data-raw/synthetic_toa5.R).
#
# Run from the package root: Rscript data-raw/import_fixtures.R

src <- "E:/R/project/test_data"
out <- "tests/testthat/fixtures/import"
dir.create(out, showWarnings = FALSE, recursive = TRUE)
set.seed(20261201)
shift_days <- 731  # move every date two years forward

# Weather: three days, values perturbed, dates shifted; BOM, trailing-space
# headers and the d/mm/yyyy H:MM format kept.
w <- readLines(file.path(src, "weather.csv"), encoding = "UTF-8", warn = FALSE)
body <- w[2:433]                      # 2/08/2024 13:40 onwards, 3 days at 10 min
parts <- strsplit(body, ",", fixed = TRUE)
stamp <- as.POSIXct(vapply(parts, `[`, "", 1), format = "%d/%m/%Y %H:%M", tz = "UTC") +
  shift_days * 86400
stamp_txt <- paste0(as.integer(format(stamp, "%d")), format(stamp, "/%m/%Y "),
                    as.integer(format(stamp, "%H")), format(stamp, ":%M"))
num <- function(i, sd, digits) {
  v <- as.numeric(vapply(parts, `[`, "", i)) + stats::rnorm(length(parts), sd = sd)
  formatC(v, format = "f", digits = digits)
}
rh <- pmin(100, as.numeric(num(3, 1, 2)))
# readLines() drops the byte-order mark, so write it back explicitly.
con <- file(file.path(out, "weather_bom_dayfirst.csv"), "wb")
writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
writeLines(c(sub("^﻿", "", w[1]),
             paste(stamp_txt, num(2, 0.3, 2), formatC(rh, format = "f", digits = 2),
                   num(4, 0.02, 2), sep = ",")),
           con, useBytes = TRUE)
close(con)

# Dendrometer (TOMST combined export): three days of two trees, renamed,
# dates shifted, readings offset and scaled.
d <- utils::read.csv(file.path(src, "all_dendro_2024_2025.csv"), stringsAsFactors = FALSE)
d <- d[d$Tree %in% c("e2", "b1"), ]
d <- d[as.Date(d$date) >= as.Date("2024-08-01") & as.Date(d$date) < as.Date("2024-08-04"), ]
d$Tree <- c(e2 = "tree_a", b1 = "tree_b")[d$Tree]
d$V7 <- round(d$V7 * 1.07 + 40 + stats::rnorm(nrow(d), sd = 0.5))
d$V4 <- round(d$V4 + stats::rnorm(nrow(d), sd = 0.1), 4)
shift_text <- function(x, fmt) format(as.POSIXct(x, format = fmt, tz = "UTC") +
                                        shift_days * 86400, fmt)
d$V2 <- shift_text(d$V2, "%Y.%m.%d %H:%M")
d$date <- shift_text(d$date, "%Y-%m-%d %H:%M:%S")
utils::write.csv(d, file.path(out, "dendro_tomst_long.csv"), row.names = FALSE)

# Sap Flow Tool raw traces, 7 mm grapevine: eight pulses, shipped as is.
sft <- readLines(file.path(src, "ict_raw_7mm.csv"), warn = FALSE)
writeLines(sft[1:(3 + 434 * 8)], file.path(out, "sft_7mm_8pulses.csv"))

# SFM1 device export: the first deployment's header and 60 hours of records,
# serials replaced, dates shifted, velocities scaled. Layout kept. The heat
# pulse ratios are raised to the same power so that Vh = (k/x) ln(ratio) still
# holds, and the downstream rise and maximum follow the new ratio.
s <- readLines(file.path(src, "ict_hrm_device.csv"), encoding = "latin1", warn = FALSE)
data_start <- grep("^Date", s)[1]
keep <- c(seq_len(data_start), data_start + seq_len(60))
s <- s[keep]
s <- sub("SFM1MB06", "SFM1TEST", s, fixed = TRUE)
s <- sub("020014F4", "0000TEST", s, fixed = TRUE)
s <- sub("CECSCH.190531", "TESTFIXTURE", s, fixed = TRUE)
rows <- (data_start + 1):length(s)
fields <- strsplit(s[rows], ",", fixed = TRUE)
scale <- 1.12
s[rows] <- vapply(fields, function(f) {
  dt <- as.POSIXct(paste(f[1], f[2]), format = "%d/%m/%Y %H:%M:%S", tz = "UTC") +
    shift_days * 86400
  f[1] <- format(dt, "%d/%m/%Y"); f[2] <- format(dt, "%H:%M:%S")
  for (i in 3:8) f[i] <- formatC(as.numeric(f[i]) * scale, format = "f", digits = 3)
  # Columns: 9-12 max Td, max Tu, rise Td, rise Tu, 13 ratio (outer); 14-18 inner.
  for (j in c(9, 14)) {
    ratio <- as.numeric(f[j + 4])^scale
    rise_td <- as.numeric(f[j + 3]) * ratio
    f[j] <- formatC(as.numeric(f[j]) + rise_td - as.numeric(f[j + 2]), format = "f", digits = 3)
    f[j + 2] <- formatC(rise_td, format = "f", digits = 3)
    f[j + 4] <- formatC(ratio, format = "f", digits = 3)
  }
  paste(f, collapse = ",")
}, "")
writeLines(s, file.path(out, "sfm1_device.csv"), useBytes = TRUE)

cat("Wrote:", paste(list.files(out), collapse = ", "), "\n")
print(file.size(list.files(out, full.names = TRUE)))
