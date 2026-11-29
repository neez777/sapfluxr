# Synthetic TOMST-style logger files (no contributor data).
#
# Reproduces the layout of a combined dendrometer export: a quoted header with a
# series column then V1..V10, UTC logger time in V2 as "YYYY.MM.DD HH:MM", -200
# in the unused temperature slots, and a local "date" column in which midnight
# values lose their time of day (a write.csv quirk).

make_tomst_combined <- function(path = tempfile(fileext = ".csv"), days = 4,
                                series = c("t1", "t2"),
                                start = "2024-07-11 07:30:00", value_base = 1000) {
  utc <- seq(as.POSIXct(start, tz = "UTC"), by = "15 min", length.out = days * 96)
  hour_local <- as.numeric(format(utc + 8 * 3600, "%H")) +
    as.numeric(format(utc + 8 * 3600, "%M")) / 60
  rows <- lapply(seq_along(series), function(i) {
    local <- utc + 8 * 3600
    local_txt <- format(local, "%Y-%m-%d %H:%M:%S")
    midnight <- format(local, "%H:%M:%S") == "00:00:00"
    local_txt[midnight] <- format(local[midnight], "%Y-%m-%d")
    data.frame(
      Tree = series[i], V1 = seq_along(utc) - 1L,
      V2 = format(utc, "%Y.%m.%d %H:%M"), V3 = 4L,
      V4 = round(20 + 6 * cos(2 * pi * (hour_local - 14) / 24), 4),
      V5 = -200L, V6 = -200L,
      V7 = round(value_base * i - 40 * cos(2 * pi * (hour_local - 3) / 24) +
                   seq_along(utc) * 0.05),
      V8 = 206L, V9 = 0L, V10 = NA, date = local_txt
    )
  })
  utils::write.csv(do.call(rbind, rows), path, row.names = FALSE)
  path
}

make_tomst_raw <- function(path = tempfile(fileext = ".csv"), n = 192) {
  utc <- seq(as.POSIXct("2024-07-11 07:30:00", tz = "UTC"), by = "15 min", length.out = n)
  lines <- sprintf("%d;%s;4;%s;-200;-200;%d;206;0", seq_len(n) - 1L,
                   format(utc, "%Y.%m.%d %H:%M"),
                   sub(".", ",", format(round(20 + 5 * sin(seq_len(n) / 10), 2), nsmall = 2), fixed = TRUE),
                   1500L + seq_len(n))
  writeLines(lines, path)
  path
}
