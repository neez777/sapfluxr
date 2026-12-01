# Build a fully synthetic Edaphic/Implexx TOA5 file with known velocities:
# tests/testthat/fixtures/import/edaphic_synthetic.dat, plus the truth in
# edaphic_synthetic_truth.csv.
#
# The real Edaphic data must not be shared (Grant's supervisor), so nothing
# here comes from it except the layout: four header lines (logger, names,
# units, aggregation), then one row per 15 min with, for each probe, the
# sensor's own outputs (TotalSapFlow, SFD), Alpha = ln(dTd/dTu), Beta and the
# downstream Tmax (s), followed by weather and soil columns.
#
# Truth: a diurnal heat pulse velocity for two probes over three days. Alpha
# is the forward HRM, alpha = Vh * x / (k * 3600); Tmax is the time that gives
# Vh under Kluitenberg and Ham (2004). The second night is calm and wet, so
# multi-stable zero-flow detection has a zero-flow night to find.
#
# Run from the package root: Rscript data-raw/synthetic_toa5.R

pkgload::load_all(quiet = TRUE)
set.seed(20261202)

out <- "tests/testthat/fixtures/import"
k <- 0.0025          # cm2/s, sensor default
x <- 0.8             # cm
t0 <- 3              # s

stamps <- as.POSIXct("2026-01-10 00:15:00", tz = "UTC") + (0:(3 * 96 - 1)) * 900
hour <- as.numeric(format(stamps, "%H")) + as.numeric(format(stamps, "%M")) / 60
day <- as.integer(as.Date(stamps) - as.Date("2026-01-10")) + 1L
day[hour == 0] <- day[hour == 0] - 1L   # midnight belongs to the day it ends
day <- pmin(pmax(day, 1L), 3L)
light <- pmax(0, sin(pi * (hour - 6) / 13))
calm_night <- (day == 2 & hour >= 20) | (day == 3 & hour < 6)

truth_vh <- function(peak, night) {
  v <- night + peak * light^1.5
  v[calm_night] <- 0.05 * night
  v
}
probes <- list(
  a = list(outer = truth_vh(22, 1.5), inner = truth_vh(15, 1.0)),
  b = list(outer = truth_vh(12, 0.8), inner = truth_vh(8, 0.6))
)

# Time to peak that gives Vh under Kluitenberg and Ham, solved numerically.
tm_for <- function(v) {
  vapply(v, function(vi) {
    f <- function(tm) tmax_klu_velocity(tm, k, x, t0) - vi
    upper <- x^2 / (4 * k) + t0       # beyond the zero-flow peak time
    lower <- t0 + 1e-3
    if (!is.finite(f(lower)) || f(lower) < 0) return(NA_real_)
    stats::uniroot(function(tm) {
      r <- f(tm)
      if (is.na(r)) -vi else r
    }, c(lower, upper), tol = 1e-8)$root
  }, numeric(1))
}

fmt <- function(v, digits) ifelse(is.na(v), "\"NAN\"", formatC(v, format = "f", digits = digits))
cols <- list()
truth <- list()
for (id in names(probes)) {
  for (s in c("outer", "inner")) {
    v <- probes[[id]][[s]]
    alpha <- v * x / (k * 3600) + stats::rnorm(length(v), sd = 0.004)
    tm <- tm_for(v) + stats::rnorm(length(v), sd = 0.05)
    beta <- 1.25 * alpha + stats::rnorm(length(v), sd = 0.004)
    S <- if (s == "outer") "Outer" else "Inner"
    cols[[paste0("SFD_", S, "_", id)]] <- fmt(v * 0.9 + 0.3, 2)
    cols[[paste0("Alpha_", S, "_", id)]] <- alpha
    cols[[paste0("Beta_", S, "_", id)]] <- beta
    cols[[paste0("Tmax_", S, "_", id)]] <- tm
    truth[[length(truth) + 1]] <- data.frame(datetime = format(stamps, "%Y-%m-%d %H:%M:%S"),
                                             probe = id, sensor_position = s, vh_true = v)
  }
}
# One missing reading each for an alpha and a Tmax, as a logger writes "NAN".
cols[["Alpha_Outer_b"]][50] <- NA
cols[["Tmax_Inner_a"]][60] <- NA

solar <- round(1050 * light, 1)
rain <- ifelse(day == 2 & hour >= 18 & hour < 20, 2.4, 0)
wind <- ifelse(calm_night, 0.1, 1 + 2.5 * light) + abs(stats::rnorm(length(stamps), sd = 0.2))
air <- 14 + 13 * light + stats::rnorm(length(stamps), sd = 0.2)
air[calm_night] <- air[calm_night] - 2
rh <- pmin(0.99, 0.85 - 0.5 * light + stats::rnorm(length(stamps), sd = 0.01))
rh[calm_night] <- 0.97
es <- 0.6108 * exp(17.27 * air / (air + 237.3))
vpd <- es * (1 - rh)
soil <- 0.18 + 0.12 * (stamps >= as.POSIXct("2026-01-11 19:00:00", tz = "UTC")) -
  0.0002 * seq_along(stamps)

probe_block <- function(id) {
  list(
    fmt(cols[[paste0("SFD_Outer_", id)]] |> as.numeric() * 2.1, 3),
    cols[[paste0("SFD_Outer_", id)]], cols[[paste0("SFD_Inner_", id)]],
    fmt(cols[[paste0("Alpha_Outer_", id)]], 5), fmt(cols[[paste0("Alpha_Inner_", id)]], 5),
    fmt(cols[[paste0("Beta_Outer_", id)]], 5), fmt(cols[[paste0("Beta_Inner_", id)]], 5),
    fmt(cols[[paste0("Tmax_Outer_", id)]], 3), fmt(cols[[paste0("Tmax_Inner_", id)]], 3)
  )
}
probe_names <- function(id) {
  paste0(c("TotalSapFlow", "SFD_Outer", "SFD_Inner", "Alpha_Outer", "Alpha_Inner",
           "Beta_Outer", "Beta_Inner", "Tmax_Outer", "Tmax_Inner"), "_", id)
}
probe_units <- c("L/hr", "cm/hr", "cm/hr", "", "", "", "", "secs", "secs")

body <- c(
  list(paste0("\"", format(stamps, "%Y-%m-%d %H:%M:%S"), "\""), seq_along(stamps) - 1L,
       fmt(13.4 - 0.001 * seq_along(stamps), 2), fmt(air + 6, 2)),
  probe_block("a"), probe_block("b"),
  list(fmt(solar, 1), fmt(rain, 2), fmt(wind, 2), fmt(air, 2), fmt(rep(98.1, length(stamps)), 2),
       fmt(rh, 3), fmt(vpd, 3), fmt(air - 4, 2), fmt(soil, 3))
)
rows <- do.call(paste, c(body, sep = ","))

names_line <- c("TIMESTAMP", "RECORD", "Batt_volt", "Logger_Temp", probe_names("a"),
                probe_names("b"), "Solar", "Precipitation", "WindSpeed", "AirTemp",
                "AtmPressure", "RelHumidity", "VPD", "Soil_Temp", "Soil_Water")
units_line <- c("TS", "RN", "", "", probe_units, probe_units, "W/m²", "mm", "m/s",
                "°C", "kPa", "RH", "kPa", "Deg_C", "m^3/m^3")
q <- function(v) paste0("\"", v, "\"", collapse = ",")

con <- file(file.path(out, "edaphic_synthetic.dat"), "wb")
writeLines(enc2utf8(c(
  q(c("TOA5", "Synthetic", "CR350", "0000", "CR350.Std.01.00", "CPU:synthetic.CRB",
      "0000", "Main_Data")),
  q(names_line), q(units_line), q(c("", "", rep("Smp", length(names_line) - 2))), rows
)), con, sep = "\r\n", useBytes = TRUE)
close(con)

utils::write.csv(do.call(rbind, truth), file.path(out, "edaphic_synthetic_truth.csv"),
                 row.names = FALSE)
cat("Wrote edaphic_synthetic.dat (", length(rows), "rows ) and the truth table\n")
