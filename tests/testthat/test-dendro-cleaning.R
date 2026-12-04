# Dendrometer cleaning: jumps, unusable days and tree water deficit.
# Design: knowledge_docs/function_reasoning/20261204_dendro_cleaning_reasoning.md

# A 15-minute dendrometer record in whole sensor steps: the stem is largest
# at 05:00 and smallest at 17:00, with a daily swing of about 2 * amplitude.
synthetic_dendro <- function(days = 12, amplitude = 20, start = "2024-11-01",
                             series = "d1") {
  t <- as.POSIXct(paste(start, "00:00"), tz = "UTC") + seq(0, days * 86400 - 900, by = 900)
  hour <- as.numeric(format(t, "%H", tz = "UTC")) + as.numeric(format(t, "%M", tz = "UTC")) / 60
  value <- round(1000 + amplitude * cos((hour - 5) / 24 * 2 * pi))
  data.frame(datetime = t, series = series, variable = "dendrometer",
             value = value, unit = "um", stringsAsFactors = FALSE)
}

test_that("a jump is removed from every later reading and the raw values are kept", {
  s <- synthetic_dendro()
  at <- which(s$datetime == as.POSIXct("2024-11-07 10:00", tz = "UTC"))
  s$value[at:nrow(s)] <- s$value[at:nrow(s)] + 60
  # A one-reading spike that comes straight back is not a jump.
  spike <- which(s$datetime == as.POSIXct("2024-11-04 13:00", tz = "UTC"))
  s$value[spike] <- s$value[spike] + 50

  out <- clean_dendro(s)
  expect_identical(out$value, s$value)
  expect_true(all(c("value_clean", "twd", "jump", "jump_removed", "resolution",
                    "quality_flag", "flag_reason") %in% names(out)))
  expect_equal(unique(out$resolution), 1)

  j <- dendro_jumps(out)
  expect_identical(nrow(j), 1L)
  # The whole change at that reading is removed, so the jump includes the
  # stem's own movement over one interval (here about one step).
  expect_lte(abs(j$size - 60), 2)
  expect_equal(j$datetime, s$datetime[at])
  expect_true(j$removed)
  expect_equal(out$value_clean[-(at:nrow(s))], s$value[-(at:nrow(s))])
  expect_equal(out$value_clean[at:nrow(s)], s$value[at:nrow(s)] - j$size)
  # The spike is left as it was.
  expect_equal(out$value_clean[spike], s$value[spike])

  # Tree water deficit: zero at each new largest size, never negative.
  ok <- !is.na(out$twd)
  expect_true(all(out$twd[ok] >= 0))
  expect_equal(out$twd[which.max(out$value_clean)], 0)
})

test_that("a jump the user keeps is reported but not removed", {
  s <- synthetic_dendro()
  at <- which(s$datetime == as.POSIXct("2024-11-07 10:00", tz = "UTC"))
  s$value[at:nrow(s)] <- s$value[at:nrow(s)] - 45

  kept <- clean_dendro(s, keep_jumps = "2024-11-07 10:00:00")
  expect_equal(kept$value_clean, kept$value)
  j <- dendro_jumps(kept)
  expect_identical(nrow(j), 1L)
  expect_false(j$removed)
  expect_lte(abs(j$size + 45), 2)
  expect_equal(sum(kept$jump != 0), 1)
  expect_false(any(kept$jump_removed))

  # A smaller jump than min_jump_steps is not a jump.
  expect_identical(nrow(dendro_jumps(clean_dendro(s, min_jump_steps = 50))), 0L)
})

test_that("days when the sensor was not responding or settling in are flagged", {
  s <- synthetic_dendro(days = 18)
  day <- as.Date(s$datetime, tz = "UTC")
  first <- min(day)
  # Eight flat days, then three days ramping 30 steps a day, then cycling.
  flat <- day < first + 8
  s$value[flat] <- 990
  ramp <- day >= first + 8 & day < first + 11
  s$value[ramp] <- round(990 + 30 * as.numeric(s$datetime[ramp] - s$datetime[which(ramp)[1]],
                                               units = "days"))

  out <- clean_dendro(s)
  by_day <- tapply(out$flag_reason, day, function(r) unique(r)[1])
  expect_true(all(by_day[1:8] == "not responding"))
  expect_true(all(by_day[9:11] == "settling in"))
  expect_true(all(is.na(by_day[12:18])))
  expect_true(all(out$quality_flag[day < first + 11] == "SUSPECT"))
  expect_true(all(out$quality_flag[day >= first + 11] == "OK"))
  expect_true(all(is.na(out$twd[day < first + 11])))
  expect_false(anyNA(out$twd[day >= first + 11]))
})

test_that("a quiet spell and wet-weather swelling in a working record are not flagged", {
  s <- synthetic_dendro(days = 20)
  day <- as.Date(s$datetime, tz = "UTC")
  first <- min(day)
  # Five days barely moving (cool, wet weather), then days that swell 15
  # steps and shrink back the next day, as after rain.
  quiet <- day >= first + 6 & day < first + 11
  s$value[quiet] <- 1000 + (as.numeric(format(s$datetime[quiet], "%H", tz = "UTC")) %/% 12)
  for (k in 0:3) {
    d <- day == first + 11 + k
    frac <- seq(0, 1, length.out = sum(d))
    s$value[d] <- round(1000 + 5 * cos(frac * 2 * pi) + if (k %% 2 == 0) 15 * frac else 15 * (1 - frac))
  }
  out <- clean_dendro(s)
  expect_true(all(out$quality_flag == "OK"))

  # A week of flat days is still a sensor that is not responding.
  stuck <- day >= first + 6 & day < first + 14
  s2 <- synthetic_dendro(days = 20)
  s2$value[stuck] <- 1000
  out2 <- clean_dendro(s2)
  expect_true(all(out2$flag_reason[stuck] == "not responding"))
})

test_that("other series pass through and only dendrometers are required", {
  s <- synthetic_dendro(days = 6)
  soil <- s
  soil$variable <- "soil_moisture"
  soil$series <- "p1"
  soil$value <- 0.2
  out <- clean_dendro(rbind(s, soil))
  is_soil <- out$variable == "soil_moisture"
  expect_equal(out$value_clean[is_soil], out$value[is_soil])
  expect_true(all(out$quality_flag[is_soil] == "OK"))
  expect_true(all(is.na(out$twd[is_soil])))
  expect_error(clean_dendro(soil), "dendrometer")
})

test_that("cleaning is recorded on the import chain", {
  d <- read_series(test_path("fixtures", "import", "dendro_tomst_long.csv"), series = "tree_a")
  out <- clean_dendro(d, jump_k = 6)
  call <- attr(out, "sapfluxr_call")
  expect_identical(as.character(call[[1]]), "clean_dendro")
  expect_identical(as.character(call[[2]][[1]]), "read_series")
  expect_equal(call$jump_k, 6)
  expect_null(call$flat_days)
})

test_that("TOMST dendrometer counts are read as micrometres", {
  raw <- read_series(test_path("fixtures", "import", "dendro_tomst_long.csv"), scale = 1)
  um <- read_series(test_path("fixtures", "import", "dendro_tomst_long.csv"))
  expect_true(all(um$unit == "um"))
  expect_equal(um$value, raw$value * 8890 / 32721)
  expect_null(attr(um, "sapfluxr_call")$scale)
  expect_equal(attr(raw, "sapfluxr_call")$scale, 1)
  expect_error(read_series(test_path("fixtures", "import", "dendro_tomst_long.csv"), scale = -1), "positive")
})

# Velocity with flow by day and none overnight, on the dendrometer's days.
dendro_velocity <- function(days, start = "2024-11-01") {
  t <- as.POSIXct(paste(start, "00:00"), tz = "UTC") + seq(0, days * 86400 - 1800, by = 1800)
  i <- seq_along(t)
  data.frame(datetime = t, pulse_id = i, method = "HRM", sensor_position = "outer",
             vh_raw_cm_hr = 6 * pmax(0, sin(((i - 1) %% 48 - 12) / 48 * 2 * pi)) - 0.3)
}

test_that("flagged nights are judged by the other sources", {
  s <- synthetic_dendro(days = 10)
  day <- as.Date(s$datetime, tz = "UTC")
  s$value[day < min(day) + 4] <- 990
  cleaned <- clean_dendro(s)
  flagged <- unique(day[cleaned$quality_flag == "SUSPECT"])
  expect_true(length(flagged) >= 4)

  x <- sapflow(velocity = dendro_velocity(10), series = cleaned, probe = "symmetrical",
               site = list(tz = "UTC"))
  run <- find_zero_flow(x, sources = c("velocity", "dendro"),
                        min_segment_days = 1)$zero_flow$runs[[1]]
  d <- run$daily
  on_flagged <- d$date %in% flagged
  expect_true(all(!d$dendro_judged[on_flagged]))
  expect_true(all(d$dendro_judged[!on_flagged]))
  # Decided by the velocity alone.
  expect_identical(d$pass_all[on_flagged], d$velocity_pass[on_flagged] %in% TRUE)

  expect_error(find_zero_flow(x, sources = c("velocity", "dendro"), series = "d1"),
               "named by source")

  # With the dendrometer alone, a flagged night is never a candidate.
  only <- suppressWarnings(find_zero_flow(x, sources = "dendro", min_segment_days = 1))
  d1 <- only$zero_flow$runs[[1]]$daily
  expect_false(any(d1$pass_all[d1$date %in% flagged]))
})

test_that("a plateau within the sensor's step passes the dendrometer test", {
  # A small stem: a swing of about 8 steps, and the predawn reading ticks by
  # one step within the hour, which is more than 5% of the swing.
  s <- synthetic_dendro(days = 8, amplitude = 4)
  hour <- as.numeric(format(s$datetime, "%H", tz = "UTC"))
  tick <- hour == 4 & as.numeric(format(s$datetime, "%M", tz = "UTC")) >= 30
  s$value[tick] <- s$value[tick] + 1
  cleaned <- clean_dendro(s)
  vh <- dendro_velocity(8)

  x <- sapflow(velocity = vh, series = cleaned, probe = "symmetrical", site = list(tz = "UTC"))
  d <- find_zero_flow(x, sources = "dendro", min_segment_days = 1)$zero_flow$runs[[1]]$daily
  judged <- d$dendro_judged
  expect_true(any(d$dendro_rate_rel[judged] > 0.05))
  expect_true(all(d$dendro_rate[judged] <= 1 + 1e-9))
  expect_true(all(d$dendro_pass[judged]))

  strict <- sapflow(velocity = vh, series = cleaned, probe = "symmetrical",
                    site = list(tz = "UTC"),
                    config = list(zero_flow = list(dendro_noise_steps = 0)))
  d0 <- suppressWarnings(find_zero_flow(strict, sources = "dendro",
                                        min_segment_days = 1))$zero_flow$runs[[1]]$daily
  expect_false(all(d0$dendro_pass[d0$dendro_judged]))
})

test_that("tree water deficit restarts after a long gap", {
  s <- synthetic_dendro(days = 16)
  day <- as.Date(s$datetime, tz = "UTC")
  first <- min(day)
  # Five days missing, and the band reads 300 steps lower afterwards.
  s <- s[!(day >= first + 6 & day < first + 11), ]
  after <- as.Date(s$datetime, tz = "UTC") >= first + 11
  s$value[after] <- s$value[after] - 300
  out <- clean_dendro(s)
  expect_identical(nrow(dendro_jumps(out)), 0L)
  ok <- !is.na(out$twd)
  expect_true(any(ok & after))
  # Without a restart the deficit after the gap would be about 300.
  expect_lt(max(out$twd[ok & after]), 60)
})
