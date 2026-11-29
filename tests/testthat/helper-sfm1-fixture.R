# Synthetic ICT SFM1 logger-summary fixture (#SFM_R1-4 / CFMT_2E2C)
#
# Reproduces the structure and the hazards found in real exports without any
# contributor data: Windows-1252 degree symbols, a leading blank line, several
# header + data sections, "USB" in numeric power fields, -22.220 floor clamps,
# a failed thermistor, per-sensor diagnostic messages, low-power skips, an
# off-schedule manual pulse and multi-month gaps between deployments.

sfm1_header <- function(serial = "SFM1TEST1", instrument = "SFM.99 ",
                        comment = "TESTSP.190101 ", k = 0.0025,
                        asym_mult = c(1, 1), asym_off = c(0, 0)) {
  c("",
    "#SFM_R1-4",
    "CFMT_2E2C",
    paste0("Serial Number:,", serial),
    "APP Serial #:,020014F4",
    "APP Ver:,R1-9-4",
    "COM Ver:,R2-6-8",
    paste0("Instrument Name:,", instrument),
    paste0("Comment:,", comment),
    sprintf("Base-line asymmetry multiplier (outer):,%.4f,(inner):,%.4f", asym_mult[1], asym_mult[2]),
    sprintf("Base-line asymmetry offset (outer):,%.4f,(inner):,%.4f", asym_off[1], asym_off[2]),
    sprintf("Thermal diffusivity:,%.4f,(cm^2 s^-1)", k),
    "Wounding coefficient:,1.7283",
    "Vs factor:,0.64",
    "Corrected sap flow sapwood area 1:,10.00 ,cm^2",
    "Corrected sap flow sapwood area 2:,10.00 ,cm^2",
    "Pulse Energy:,20 ,Joules",
    "#DATA_START_44796 ",
    paste0("Date ,Time ,Uncorrected Out (cm/hr),Uncorrected In (cm/hr),",
           "Corrected Out (cm/hr),Corrected In (cm/hr),",
           "Sap Flow Out (kg/hr),Sap Flow In (kg/hr),",
           "Max Td Out (°C),Max Tu Out (°C),Rise Td Out (°C),Rise Tu Out (°C),Ratio Out,",
           "Max Td In (°C),Max Tu In (°C),Rise Td In (°C),Rise Tu In (°C),Ratio In,",
           "Pulse Duration (s),Internal Battery Voltage (V),Internal Battery Temperature (°C),",
           "External Power Supply Present,External Power Supply Voltage (V),",
           "External Power Supply Current (mA),Diagnostic Message"))
}

# One logger-summary data row. Velocity follows the logger rule
# Vh = (k / 0.5) * ln(ratio) * 3600, floored at -22.22 (the logger clamp).
sfm1_row <- function(dt, r_out = 1.2, r_in = 1.1, t0_out = 25, t0_in = 25.5,
                     rise_u = 1, k = 0.0025,
                     max_td_out = NULL, max_td_in = NULL,
                     blank_out = FALSE, blank_in = FALSE, diag = "",
                     ext = c("not present ", "0.00", "0.00")) {
  vh <- function(r) pmax(round((k / 0.5) * log(r) * 3600, 3), -22.22)
  side <- function(r, t0, max_td, blank) {
    if (blank) return(list(unc = "", cor = "", sap = "", cells = rep("", 5)))
    rise_d <- r * rise_u
    if (is.null(max_td)) max_td <- t0 + rise_d
    u <- vh(r)
    list(unc = sprintf("%.3f", u),
         cor = sprintf("%.3f", max(round(u * 1.1122, 3), -22.22)),
         sap = sprintf("%.3f", round(u * 1.1122 / 100, 3)),
         cells = c(sprintf("%.3f", max_td), sprintf("%.3f", t0 + rise_u),
                   sprintf("%.3f", rise_d), sprintf("%.3f", rise_u), sprintf("%.3f", r)))
  }
  o <- side(r_out, t0_out, max_td_out, blank_out)
  i <- side(r_in, t0_in, max_td_in, blank_in)
  paste(c(format(dt, "%d/%m/%Y"), format(dt, "%H:%M:%S"),
          o$unc, i$unc, o$cor, i$cor, o$sap, i$sap,
          o$cells, i$cells,
          "2.680 ", "4.10", "24.40", ext, diag),
        collapse = ",")
}

# Build the full fixture file. Layout (see `spec` in the returned list):
#   A: section 1, 72 hourly pulses from 2023-07-17 13:00:01 + 1 manual pulse,
#      with one of every hazard
#   B: section 1, 72 hourly pulses from 2023-11-27 17:00:00, inner sensor dead
#   C: section 2, 48 hourly pulses from 2024-03-12 11:00:00, both sensors fine
make_sfm1_fixture <- function(path = tempfile(fileext = ".CSV"), k2 = 0.0025,
                              two_sections = TRUE, asym_mult = c(1, 1),
                              long_deployment = FALSE) {
  hourly <- function(start, n) start + 3600 * (seq_len(n) - 1)
  a_times <- hourly(as.POSIXct("2023-07-17 13:00:01", tz = "UTC"), 72)
  b_times <- hourly(as.POSIXct("2023-11-27 17:00:00", tz = "UTC"), 72)
  c_times <- hourly(as.POSIXct("2024-03-12 11:00:00", tz = "UTC"), 48)
  manual  <- as.POSIXct("2023-07-18 09:43:47", tz = "UTC")

  ratio_out <- function(i) 1.10 + 0.002 * i
  ratio_in  <- function(i) 1.05 + 0.001 * i

  a_rows <- character(0)
  for (i in seq_along(a_times)) {
    idx <- i - 1L  # 0-based event index
    args <- list(dt = a_times[i], r_out = ratio_out(idx), r_in = ratio_in(idx))
    if (idx == 4L)  args$ext <- c("present ", "USB ", "USB ")
    if (idx == 9L)  args$max_td_in <- 100          # failed inner downstream thermistor
    if (idx == 14L) { args$blank_in <- TRUE; args$diag <- "temp rise insufficient: inner. " }
    if (idx == 19L) { args$blank_in <- TRUE; args$blank_out <- TRUE; args$diag <- " skipped: low power. " }
    if (idx == 24L) { args$blank_out <- TRUE; args$diag <- "negative ratio: outer. " }
    if (idx == 29L) args$r_out <- 0.04             # logger clamps to -22.220
    if (idx == 34L) { args$r_out <- 0.04; args$max_td_out <- 79 }  # clamp plus failed thermistor
    a_rows <- c(a_rows, do.call(sfm1_row, args))
    if (a_times[i] < manual && i < length(a_times) && a_times[i + 1L] > manual) {
      a_rows <- c(a_rows, sfm1_row(manual, r_out = 1.3, r_in = 1.2))
    }
  }

  b_rows <- vapply(seq_along(b_times), function(i) {
    sfm1_row(b_times[i], r_out = ratio_out(i - 1L), blank_in = TRUE,
             diag = "temp rise insufficient: inner. ")
  }, character(1))

  c_rows <- vapply(seq_along(c_times), function(i) {
    sfm1_row(c_times[i], r_out = ratio_out(i - 1L), r_in = ratio_in(i - 1L), k = k2)
  }, character(1))

  # Optional D: 14 days of hourly pulses with a diurnal flow cycle, in section 2
  d_rows <- character(0)
  if (long_deployment) {
    d_times <- hourly(as.POSIXct("2024-06-01 00:00:00", tz = "UTC"), 14 * 24)
    hr <- as.integer(format(d_times, "%H"))
    day_flow <- pmax(0, sin((hr - 6) / 12 * pi))
    d_rows <- vapply(seq_along(d_times), function(i) {
      sfm1_row(d_times[i], r_out = 1.002 + 0.35 * day_flow[i],
               r_in = 1.001 + 0.20 * day_flow[i], k = k2)
    }, character(1))
  }

  lines <- c(sfm1_header(asym_mult = asym_mult), a_rows, b_rows)
  if (two_sections) {
    lines <- c(lines, sfm1_header(comment = "TESTSP.190102 ", k = k2), c_rows, d_rows)
  } else {
    lines <- c(lines, c_rows, d_rows)
  }

  txt <- paste0(paste(lines, collapse = "\r\n"), "\r\n")
  writeBin(charToRaw(iconv(txt, from = "UTF-8", to = "latin1")), path)

  list(path = path,
       n_pulses = c(A = length(a_times) + 1L, B = length(b_times), C = length(c_times),
                 if (long_deployment) c(D = length(d_times)) else NULL),
       k2 = k2)
}
