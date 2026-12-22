# Small velocity tables for testing the sapflow core.

make_velocity <- function(n = 4, methods = "HRM", sensors = c("outer", "inner"),
                          tz = "UTC") {
  grid <- expand.grid(pulse_id = seq_len(n), method = methods,
                      sensor_position = sensors, stringsAsFactors = FALSE)
  grid$datetime <- as.POSIXct("2024-10-03 00:00:00", tz = tz) +
    (grid$pulse_id - 1) * 1800
  grid$pulse_id <- as.integer(grid$pulse_id)
  grid$vh_raw_cm_hr <- round(seq(0.5, 5, length.out = nrow(grid)), 3)
  grid[c("datetime", "pulse_id", "method", "sensor_position", "vh_raw_cm_hr")]
}

make_sapflow <- function(...) {
  sapflow(velocity = make_velocity(...), tree_id = "test",
          site = list(latitude = -31.95, longitude = 115.86, tz = "UTC"))
}

# Pretend a step ran: add its history entry (and nothing else).
fake_step <- function(x, step, args = list()) {
  x <- sapfluxr:::record_step(x, step, args = args)
  x
}

# A script with its wrapped calls joined up, for matching whole calls.
one_line <- function(script) {
  text <- gsub("\n *", " ", paste(unclass(script), collapse = "\n"))
  gsub(" )", ")", gsub("( ", "(", text, fixed = TRUE), fixed = TRUE)
}
