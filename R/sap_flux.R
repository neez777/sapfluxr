# From velocity to water use: sap flux density, radial integration over the
# sapwood, and daily or hourly totals.
#
# Drafted by the Antigravity CLI from a spec, reviewed and tested against the
# legacy-0.9.3 golden fixtures. The maths is the legacy
# sap_flux_conversion_factor_at_temp(), calc_sapwood_areas() and
# calc_sap_flux(); aggregation multiplies each rate by the sampling interval
# as legacy aggregate_daily_flux() does.

#' Convert heat velocity to sap flux density
#'
#' Converts corrected heat pulse velocity (`vh_cm_hr`, cm hr^-1) into sap flux
#' density (`jv_cm3_cm2_hr`, cm^3 of water per cm^2 of sapwood per hour). Sap
#' flux density is the corrected heat velocity multiplied by a conversion factor
#' `Z` derived from the wood's dry density, moisture content and the specific
#' heat capacities of wood and sap (Barrett et al. 1995; Burgess et al. 2001).
#'
#' The conversion factor `Z` can be held constant (`"constant"`), evaluated at a
#' single specified wood temperature (`"static"`), or allowed to vary with each
#' pulse's pre-pulse temperature (`"dynamic"`) using the temperature-dependent
#' specific heat capacity of Becker & Edwards (1999). Every method present in
#' `x$velocity` is converted from its current velocity (`vh_cm_hr`). When
#' [apply_sdma()] has been run, its combined velocity becomes a method of its
#' own, `"sDMA"`, and the HRM rows are converted from the HRM velocity before
#' sDMA, so the two can be integrated and compared side by side.
#'
#' @param x A `sapflow` object containing heat velocities and tree settings with
#'   a complete wood sample.
#' @param temperature Character scalar specifying how temperature is handled
#'   when computing the conversion factor `Z`: `"constant"` (default, uses the
#'   factor calculated from the wood sample), `"static"` (evaluates `Z` at
#'   `temperature_c`), or `"dynamic"` (evaluates `Z` per pulse from
#'   `prepulse_temp_c`, in degrees C).
#' @param temperature_c Numeric scalar giving the wood temperature in degrees C
#'   when `temperature = "static"`; ignored otherwise. When `NULL` (the
#'   default), the tree settings' `temperature_c` is used.
#'
#' @return The updated `sapflow` object with `x$flux$density` (a tibble with
#'   `datetime`, `pulse_id`, `method`, `sensor_position`, `vh_cm_hr` in
#'   cm hr^-1, `jv_cm3_cm2_hr` in cm^3 cm^-2 hr^-1, and `quality_flag`) and
#'   `x$flux$conversion` (conversion metadata).
#'
#' @section Prerequisites:
#' Heat velocities in `x$velocity`, and tree settings with a wood sample: its
#' weights and volume, or its dry and fresh densities.
#'
#' @references
#' Barrett D.J., Hatton T.J., Ash J.E. & Ball M.C. (1995) Evaluation of the heat
#'   pulse velocity technique for measurement of sap flow in rainforest and
#'   eucalypt forest species of south-eastern Australia. *Plant, Cell &
#'   Environment* 18, 463-469. \doi{10.1111/j.1365-3040.1995.tb00381.x}
#'
#' Becker P. & Edwards W.R.N. (1999) Corrected heat capacity of wood for sap
#'   flow calculations. *Tree Physiology* 19, 767-768.
#'   \doi{10.1093/treephys/19.11.767}
#'
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' @seealso [integrate_flux()]
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
#'   pulse_id = 1:4,
#'   method = "HRM",
#'   sensor_position = "outer",
#'   vh_raw_cm_hr = c(0.5, 2, 6, 10)
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   tree = system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr"),
#'   site = list(tz = "UTC")
#' )
#' x <- calc_flux_density(x)
#' flux(x, "density")
#'
#' @export
calc_flux_density <- function(x,
                              temperature = c("constant", "static", "dynamic"),
                              temperature_c = NULL) {
  temperature <- match.arg(temperature)
  x <- begin_step(x, "calc_flux_density")
  settings <- x$tree$settings
  if (temperature == "static") {
    temperature_c <- temperature_c %||% settings$wood$temperature_c
  }
  args <- list(temperature = temperature, temperature_c = temperature_c)

  vel <- x$velocity
  if (is.null(vel) || !is.data.frame(vel)) {
    stop(
      "Heat velocity data are required before calculating sap flux density.",
      call. = FALSE
    )
  }
  vel <- flux_velocity_rows(vel)

  z <- settings$derived$sap_flux_conversion_factor
  if (is.null(z) || !is.finite(z)) {
    stop(
      "The sap flux conversion factor is not available: the tree settings need ",
      "a wood sample (its weights and volume, or its dry and fresh densities).",
      call. = FALSE
    )
  }
  rho_s <- config_value(x, "physical_constants.sap_density_kg_m3")

  if (temperature == "constant") {
    # z, as calculated from the wood sample.
  } else if (temperature == "static") {
    if (is.null(temperature_c) || !is.numeric(temperature_c) ||
        length(temperature_c) != 1L || !is.finite(temperature_c)) {
      stop(
        "'temperature_c' must be a single finite number when ",
        "temperature = \"static\", or be given in the tree settings.",
        call. = FALSE
      )
    }
    z <- sap_flux_conversion_factor_at_temp(settings$derived, rho_s, temperature_c,
                                            config_value(x, "becker_edwards"))
  } else {
    if (!"prepulse_temp_c" %in% names(vel)) {
      stop(
        "Dynamic temperature needs the pre-pulse temperature, ",
        "which imported velocities may not have.",
        call. = FALSE
      )
    }
    z <- if (nrow(vel) == 0L) {
      numeric(0)
    } else {
      sap_flux_conversion_factor_at_temp(settings$derived, rho_s, vel$prepulse_temp_c,
                                         config_value(x, "becker_edwards"))
    }
  }

  density <- tibble::tibble(
    datetime = vel$datetime,
    pulse_id = vel$pulse_id,
    method = vel$method,
    sensor_position = vel$sensor_position,
    vh_cm_hr = vel$vh_cm_hr,
    jv_cm3_cm2_hr = vel$vh_cm_hr * z,
    quality_flag = vel$quality_flag
  )

  z_range <- if (any(!is.na(z))) {
    range(z, na.rm = TRUE)
  } else {
    c(NA_real_, NA_real_)
  }

  x$flux <- list(
    density = density,
    conversion = list(
      temperature = temperature,
      temperature_c = temperature_c,
      z = if (temperature == "dynamic") NULL else as.numeric(z),
      z_range = z_range
    )
  )

  x <- record_step(x, "calc_flux_density", args = args)
  validate_sapflow(x)
}

#' Velocity rows to convert to sap flux density, with sDMA as its own method
#'
#' [apply_sdma()] writes its combined velocity on the HRM rows
#' (`vh_sdma_cm_hr`). Here those rows go back to the HRM velocity before sDMA,
#' and a copy labelled `"sDMA"` carries the combined velocity.
#'
#' @param vel Velocity table.
#' @return Velocity table, with extra `"sDMA"` rows when sDMA was applied.
#' @keywords internal
#' @noRd
flux_velocity_rows <- function(vel) {
  if (!"vh_sdma_cm_hr" %in% names(vel) || all(is.na(vel$vh_sdma_cm_hr))) return(vel)
  # Every primary-method row gets an sDMA copy, including pulses with no
  # velocity, so gaps stay gaps in both methods.
  is_sdma <- if ("sdma_source" %in% names(vel)) {
    !is.na(vel$sdma_source)
  } else {
    !is.na(vel$vh_sdma_cm_hr)
  }

  sdma <- vel[is_sdma, , drop = FALSE]
  sdma$method <- "sDMA"
  sdma$vh_cm_hr <- sdma$vh_sdma_cm_hr
  before <- vel
  before$vh_sdma_cm_hr <- NA_real_
  vel$vh_cm_hr[is_sdma] <- refresh_vh_current(before)$vh_cm_hr[is_sdma]
  rbind(vel, sdma)
}

#' Integrate sap flux density over the sapwood
#'
#' Computes whole-tree sap flow (cm^3 hr^-1 and L hr^-1) as the sum, over
#' concentric annuli of sapwood, of each annulus's cross-sectional area
#' multiplied by the sap flux density measured by the sensor that represents it
#' (Hatton et al. 1990). Annulus boundaries come from the probe's sensor depths
#' and the tree's bark and sapwood thickness.
#'
#' Sapwood beyond the deepest sensor's reach is estimated with `"linear_decay"`
#' (flux density falling linearly to zero at the sapwood-heartwood boundary;
#' Pausch et al. 2000) or `"constant_velocity"`. Use `sensors = "outer"` when
#' the inner sensor has failed or sits in heartwood. The result contains one row
#' per time step and velocity method.
#'
#' @param x A `sapflow` object with sap flux density from [calc_flux_density()].
#' @param method Character scalar specifying how unmeasured inner sapwood is
#'   estimated: `"linear_decay"` (default) or `"constant_velocity"`.
#' @param sensors Character vector of sensor positions to include: `"outer"`,
#'   `"inner"`, or both (default `c("outer", "inner")`).
#' @param geometry Optional named list of tree dimensions to use instead of
#'   those in the tree settings: `dbh_cm`, `bark_at_dbh_cm`, `bark_at_probe_cm`
#'   and `sapwood_thickness_cm`.
#' @param methods Velocity methods to integrate. Default `NULL`: every method
#'   with at least one sap flux density value, so a method that failed on every
#'   pulse (for example Tmax at slow flow) is left out rather than shown as zero
#'   water use.
#'
#' @return The updated `sapflow` object with `x$flux$tree` (a tibble with
#'   `datetime`, `method`, `pulse_id`, `q_outer_cm3_hr`, `q_inner_cm3_hr`,
#'   `q_unmeasured_cm3_hr`, `q_total_cm3_hr` in cm^3 hr^-1, `q_total_l_hr`
#'   in L hr^-1, and `flux_missing`, `TRUE` where a sensor had no flux density
#'   and was counted as zero flow) and `x$flux$areas` (the annulus areas and
#'   tree dimensions).
#'
#' @section Prerequisites:
#' [calc_flux_density()], probe settings, and the tree's dimensions, from the
#' tree settings or `geometry`.
#'
#' @references
#' Hatton T.J., Catchpole E.A. & Vertessy R.A. (1990) Integration of sapflow
#'   velocity to estimate plant water use. *Tree Physiology* 6, 201-209.
#'   \doi{10.1093/treephys/6.2.201}
#'
#' Pausch R.C., Grote E.E. & Dawson T.E. (2000) Estimating water use by sugar
#'   maple trees: considerations when using heat-pulse methods in trees with
#'   deep functional sapwood. *Tree Physiology* 20, 217-227.
#'   \doi{10.1093/treephys/20.4.217}
#'
#' @seealso [calc_flux_density()], [aggregate_flux()]
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
#'   pulse_id = 1:4,
#'   method = "HRM",
#'   sensor_position = "outer",
#'   vh_raw_cm_hr = c(0.5, 2, 6, 10)
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   tree = system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr"),
#'   site = list(tz = "UTC")
#' )
#' x <- calc_flux_density(x)
#' x <- integrate_flux(x)
#' flux(x, "tree")
#'
#' @export
integrate_flux <- function(x,
                           method = c("linear_decay", "constant_velocity"),
                           sensors = c("outer", "inner"),
                           geometry = NULL, methods = NULL) {
  method <- match.arg(method)
  sensors <- match.arg(sensors, c("outer", "inner"), several.ok = TRUE)
  sensors <- unique(sensors)
  x <- begin_step(x, "integrate_flux")
  args <- list(method = method, sensors = sensors, geometry = geometry,
               methods = methods)

  if (is.null(x$flux) || is.null(x$flux$density)) {
    stop(
      "Sap flux density is required; run calc_flux_density() first.",
      call. = FALSE
    )
  }
  if (is.null(x$tree$probe)) {
    stop(
      "Probe settings are required to integrate sap flux: supply `probe` to sapflow().",
      call. = FALSE
    )
  }

  geom <- resolve_tree_geometry(x$tree$settings$tree, geometry)

  areas <- calc_sapwood_areas(
    dbh = geom$dbh_cm,
    bark_thickness_dbh = geom$bark_at_dbh_cm,
    bark_thickness_probe = geom$bark_at_probe_cm,
    sapwood_thickness = geom$sapwood_thickness_cm,
    sensor_positions = sensors,
    probe = x$tree$probe
  )

  d <- x$flux$density
  with_values <- unique(d$method[is.finite(d$jv_cm3_cm2_hr)])
  if (is.null(methods)) {
    methods <- with_values
  } else if (!all(methods %in% unique(d$method))) {
    stop("Unknown method(s): ",
         paste(setdiff(methods, unique(d$method)), collapse = ", "), ".",
         call. = FALSE)
  }
  if (length(methods) == 0) {
    stop("No method has any sap flux density to integrate.", call. = FALSE)
  }
  d <- d[d$method %in% methods, , drop = FALSE]
  flux_data <- data.frame(
    datetime = d$datetime,
    method = d$method,
    pulse_id = d$pulse_id,
    sensor_position = d$sensor_position,
    Jv_cm3_cm2_hr = d$jv_cm3_cm2_hr
  )

  q <- calc_sap_flux(flux_data, areas, method)

  dt <- q$datetime
  tz <- x$tree$site$tz
  if (!is.null(tz) && nzchar(tz)) {
    attr(dt, "tzone") <- tz
  }

  tree <- tibble::tibble(
    datetime = dt,
    method = q$method,
    pulse_id = q$pulse_id,
    q_outer_cm3_hr = q$Q_outer_cm3_hr,
    q_inner_cm3_hr = q$Q_inner_cm3_hr,
    q_unmeasured_cm3_hr = q$Q_unmeasured_cm3_hr,
    q_total_cm3_hr = q$Q_total_cm3_hr,
    q_total_l_hr = q$Q_total_L_hr,
    flux_missing = q$jv_missing
  )

  x$flux$tree <- tree
  x$flux$areas <- areas
  x <- record_step(x, "integrate_flux", args = args)
  validate_sapflow(x)
}

#' Total sap flow by day or hour
#'
#' Multiplies each time step's whole-tree sap flow rate by the measurement
#' interval and sums over each day or hour per method, giving total sap flow in
#' litres (L). The share of expected measurements present (`completeness`) is
#' reported for each period so short or gappy periods can be judged or masked.
#' A measurement counts only when it has flux density: timestamps that
#' [integrate_flux()] counted as zero flow because flux density was missing
#' (`flux_missing` in the whole-tree table) lower the completeness. Fill short
#' gaps first with [fill_gaps()].
#'
#' @param x A `sapflow` object with whole-tree sap flow from [integrate_flux()].
#' @param periods Character vector of periods to total: `"daily"`, `"hourly"`,
#'   or both (default `c("daily", "hourly")`). Any previously computed period
#'   not requested is removed.
#' @param min_completeness Optional numeric scalar in `[0, 1]` giving the
#'   minimum measurement completeness required to keep flow totals (default
#'   `NULL`, no masking). Periods with `completeness < min_completeness` have
#'   their `q_*_l` columns set to `NA`.
#'
#' @return The updated `sapflow` object with `x$flux$daily` and/or
#'   `x$flux$hourly` tibbles containing `date` or `hour`, `method`,
#'   `q_total_l`, `q_outer_l`, `q_inner_l`, `q_unmeasured_l` (all in L),
#'   `n_measurements` (measurements with flux density), and `completeness`
#'   (`n_measurements` as a share of the measurements expected in the period).
#'
#' @section Prerequisites:
#' [integrate_flux()].
#'
#' @seealso [integrate_flux()], [flux()]
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
#'   pulse_id = 1:4,
#'   method = "HRM",
#'   sensor_position = "outer",
#'   vh_raw_cm_hr = c(0.5, 2, 6, 10)
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   tree = system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr"),
#'   site = list(tz = "UTC")
#' )
#' x <- calc_flux_density(x)
#' x <- integrate_flux(x)
#' x <- aggregate_flux(x)
#' flux(x, "daily")
#'
#' @export
aggregate_flux <- function(x,
                           periods = c("daily", "hourly"),
                           min_completeness = NULL) {
  periods <- match.arg(periods, several.ok = TRUE)
  periods <- unique(periods)
  x <- begin_step(x, "aggregate_flux")
  args <- list(periods = periods, min_completeness = min_completeness)

  if (!is.null(min_completeness)) {
    if (!is.numeric(min_completeness) || length(min_completeness) != 1L ||
        !is.finite(min_completeness) ||
        min_completeness < 0 || min_completeness > 1) {
      stop(
        "'min_completeness' must be NULL or a single number in [0, 1].",
        call. = FALSE
      )
    }
  }

  q <- x$flux$tree
  if (is.null(q) || !is.data.frame(q)) {
    stop(
      "Integrated tree sap flow is required; run integrate_flux() first.",
      call. = FALSE
    )
  }

  tz <- x$tree$site$tz
  if (is.null(tz) || !nzchar(tz)) {
    tz <- attr(q$datetime, "tzone")
    if (is.null(tz) || !nzchar(tz)) {
      tz <- "UTC"
    }
  }

  interval <- detect_interval(sort(unique(q$datetime)))
  if (is.null(interval) || length(interval) != 1L ||
      !is.numeric(interval) || !is.finite(interval) || interval <= 0) {
    stop(
      "Could not determine a positive finite sampling interval from ",
      "timestamps.",
      call. = FALSE
    )
  }

  if ("daily" %in% periods) {
    x$flux$daily <- aggregate_flux_period(
      q, "daily", interval, tz, min_completeness
    )
  } else {
    x$flux$daily <- NULL
  }

  if ("hourly" %in% periods) {
    x$flux$hourly <- aggregate_flux_period(
      q, "hourly", interval, tz, min_completeness
    )
  } else {
    x$flux$hourly <- NULL
  }

  x <- record_step(x, "aggregate_flux", args = args)
  validate_sapflow(x)
}

#' The tree's dimensions, from its settings and any given for this run
#'
#' @param tree The tree settings' `tree` section, or `NULL`.
#' @param geometry `NULL` or a named list of dimensions to use instead.
#' @return List with `dbh_cm`, `bark_at_dbh_cm`, `bark_at_probe_cm` and
#'   `sapwood_thickness_cm`.
#' @keywords internal
#' @noRd
resolve_tree_geometry <- function(tree, geometry) {
  required <- c("dbh_cm", "bark_at_dbh_cm", "bark_at_probe_cm", "sapwood_thickness_cm")
  geom <- as.list(tree)[intersect(required, names(tree))]

  if (!is.null(geometry)) {
    if (!is.list(geometry) ||
        (length(geometry) > 0L &&
         (is.null(names(geometry)) || any(!nzchar(names(geometry)))))) {
      stop("`geometry` must be a named list.", call. = FALSE)
    }
    unknown <- setdiff(names(geometry), required)
    if (length(unknown) > 0L) {
      stop("Unknown name in `geometry`: ",
           paste0("`", unknown, "`", vapply(unknown, did_you_mean, character(1),
                                            choices = required), collapse = ", "),
           ".", call. = FALSE)
    }
    geom[names(geometry)] <- geometry
  }

  is_missing <- vapply(required, function(nm) {
    val <- geom[[nm]]
    is.null(val) || length(val) != 1L || !is.numeric(val) || !is.finite(val)
  }, logical(1L))
  if (any(is_missing)) {
    stop("The tree's dimensions are needed: add ",
         paste(required[is_missing], collapse = ", "),
         " to the tree settings, or give them in `geometry`.", call. = FALSE)
  }
  geom[required]
}

#' Aggregate whole-tree sap flow over a daily or hourly period
#'
#' @keywords internal
#' @noRd
aggregate_flux_period <- function(q, period, interval, tz, min_completeness) {
  if (period == "daily") {
    bin <- as.Date(q$datetime, tz = tz)
    expected <- max(1, round(24 / interval))
  } else {
    bin <- as.POSIXct(
      format(q$datetime, "%Y-%m-%d %H:00:00", tz = tz),
      format = "%Y-%m-%d %H:%M:%S",
      tz = tz
    )
    expected <- max(1, round(1 / interval))
  }

  key <- paste(q$method, as.numeric(bin), sep = "\r")
  first_idx <- which(!duplicated(key))
  grp <- match(key, key[first_idx])
  n_groups <- length(first_idx)

  mat <- cbind(
    q_total = as.numeric(q$q_total_cm3_hr),
    q_outer = as.numeric(q$q_outer_cm3_hr),
    q_inner = as.numeric(q$q_inner_cm3_hr),
    q_unmeasured = as.numeric(q$q_unmeasured_cm3_hr)
  )

  litres <- rowsum(mat, group = grp, reorder = TRUE, na.rm = TRUE) /
    1000 * interval
  # Only readings with flux density count: integrate_flux() puts zero flow in
  # place of missing flux density, which must not look like a complete period.
  measured <- if ("flux_missing" %in% names(q)) !(q$flux_missing %in% TRUE) else TRUE
  measured <- rep_len(measured, nrow(q))
  n_measurements <- tabulate(grp[measured], nbins = n_groups)
  completeness <- n_measurements / expected

  if (!is.null(min_completeness)) {
    litres[completeness < min_completeness, ] <- NA_real_
  }

  g_method <- q$method[first_idx]
  g_bin <- bin[first_idx]
  ord <- order(g_method, g_bin)

  time_vals <- g_bin[ord]
  if (period == "hourly") {
    attr(time_vals, "tzone") <- tz
  }

  out <- tibble::tibble(
    period_time = time_vals,
    method = g_method[ord],
    q_total_l = unname(litres[ord, "q_total"]),
    q_outer_l = unname(litres[ord, "q_outer"]),
    q_inner_l = unname(litres[ord, "q_inner"]),
    q_unmeasured_l = unname(litres[ord, "q_unmeasured"]),
    n_measurements = n_measurements[ord],
    completeness = completeness[ord]
  )
  names(out)[1L] <- if (period == "daily") "date" else "hour"
  out
}
