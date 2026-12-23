# data-raw/golden/capture_legacy_fixtures.R
#
# Capture "golden" outputs from the legacy sapfluxr (tag legacy-0.9.3), stage by
# stage, so the rebuild can be checked number for number against it.
#
# The script always loads the code from the legacy tag (through a temporary git
# worktree), never from the working tree, so it gives the same answer however
# far the rebuild branch has moved on.
#
# Usage (from PowerShell; the Bash tool segfaults on R work):
#   Rscript data-raw/golden/capture_legacy_fixtures.R example
#   Rscript data-raw/golden/capture_legacy_fixtures.R SX01O204
#   Rscript data-raw/golden/capture_legacy_fixtures.R all
#
# Outputs:
#   example  -> tests/testthat/fixtures/golden/legacy_example.rds (build-ignored)
#   SX01O204 -> <SAPFLUXR_GOLDEN_DIR>/legacy_SX01O204.rds (private data, kept
#               outside the repository; default E:/R/project/golden_fixtures)
#
# Each .rds file is a list with `meta` (legacy commit, R session, inputs) and
# `stages`, a named list in pipeline order. Every stage holds the call that was
# run (`call`), its result (`output`, with R6 objects reduced to their fields),
# any error message (`error`), the warnings it raised and the time it took.
# Stages whose output feeds the next one are marked `chain = TRUE`.

# --- Settings ----------------------------------------------------------------

pkg_root   <- Sys.getenv("SAPFLUXR_ROOT", "E:/R/project/sapfluxr")
golden_dir <- Sys.getenv("SAPFLUXR_GOLDEN_DIR", "E:/R/project/golden_fixtures")
legacy_ref <- "legacy-0.9.3"

sx_files <- list(
  signal  = "E:/SapFlow/Tree data/Old data/SX01O204.txt",
  wood    = "E:/SapFlow/Tree data/Old YAML layout/SX01O204.yaml",
  weather = "E:/run_through_data/MU_BankWoodland_110925.csv"
)

args    <- commandArgs(trailingOnly = TRUE)
dataset <- if (length(args)) args[[1]] else "example"
stopifnot(dataset %in% c("example", "SX01O204", "all"))

# --- Load the legacy code from its tag ---------------------------------------

legacy_dir <- file.path(tempdir(), "sapfluxr-legacy")
git <- function(...) {
  # safe.directory is set per call: drives such as exFAT do not record file
  # ownership, which makes git refuse the repository otherwise.
  out <- system2("git", c("-c", shQuote(paste0("safe.directory=", pkg_root)),
                          "-C", shQuote(pkg_root), ...),
                 stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) stop("git failed: ", paste(out, collapse = "\n"))
  out
}
legacy_commit <- git("rev-parse", paste0(legacy_ref, "^{commit}"))
invisible(git("worktree", "add", "--quiet", "--detach", shQuote(legacy_dir), legacy_ref))
on.exit(try(git("worktree", "remove", "--force", shQuote(legacy_dir)), silent = TRUE), add = TRUE)

suppressMessages(pkgload::load_all(legacy_dir, quiet = TRUE, export_all = TRUE))
library(dplyr, warn.conflicts = FALSE)

# --- Stage recorder ----------------------------------------------------------

# Reduce objects to plain data: R6 objects become a list of their non-function
# fields, so the fixtures can be read without the legacy class definitions.
snapshot <- function(x) {
  if (inherits(x, "R6")) {
    fields <- ls(x, sorted = TRUE)
    fields <- fields[!vapply(fields, function(f) is.function(x[[f]]) || is.environment(x[[f]]), logical(1))]
    return(structure(lapply(stats::setNames(fields, fields), function(f) x[[f]]),
                     r6_class = class(x)[1]))
  }
  if (is.list(x) && !is.data.frame(x)) {
    keep_attr <- attributes(x)
    out <- lapply(x, snapshot)
    attributes(out) <- keep_attr
    return(out)
  }
  x
}

new_recorder <- function() {
  env <- new.env()
  env$stages <- list()
  env
}

# Run one stage, keep its result, and return the live (unsnapshotted) result.
stage <- function(rec, name, expr, chain = TRUE) {
  call_text <- paste(deparse(substitute(expr), width.cutoff = 80L), collapse = "\n")
  warns <- character()
  err   <- NULL
  t0    <- Sys.time()
  out   <- NULL
  utils::capture.output(
    out <- withCallingHandlers(
      tryCatch(expr, error = function(e) {
        err <<- conditionMessage(e)
        NULL
      }),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    type = "output"
  )
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  rec$stages[[name]] <- list(
    call     = call_text,
    output   = snapshot(out),
    error    = err,
    warnings = unique(warns),
    seconds  = secs,
    chain    = chain
  )
  shape <- if (is.data.frame(out)) sprintf("%d x %d", nrow(out), ncol(out)) else class(out)[1]
  cat(sprintf("  %-28s %-8s %-22s %6.1fs%s\n", name,
              if (is.null(err)) "ok" else "ERROR", shape, secs,
              if (is.null(err)) "" else paste0("  ", err)))
  out
}

save_fixtures <- function(rec, path, inputs) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fixtures <- list(
    meta = list(
      legacy_ref    = legacy_ref,
      legacy_commit = legacy_commit,
      captured_at   = Sys.time(),
      r_version     = R.version.string,
      packages      = vapply(c("dplyr", "changepoint", "segmented", "lubridate", "Rcpp"),
                             function(p) as.character(utils::packageVersion(p)), character(1)),
      inputs        = inputs
    ),
    stages = rec$stages
  )
  saveRDS(fixtures, path)
  cat(sprintf("Saved %d stages to %s (%.1f MB)\n", length(rec$stages), path,
              file.size(path) / 1024^2))
}

# --- Canonical chain (the order the Shiny app runs) --------------------------
#
# HPV -> QC flags -> spacing -> wound -> calibration -> Peclet -> sDMA ->
# flux density -> sapwood integration -> daily aggregation. Side branches
# (baseline variants, interpolation, changepoint detectors) are recorded with
# chain = FALSE.

run_chain <- function(rec, hp, vpd, wood, probe, methods, spacing) {
  vh <- stage(rec, "hpv", calc_heat_pulse_velocity(
    hp, methods = methods, probe_config = probe, wood_properties = wood,
    baseline_method = "mean_30s", confirm_parameters = FALSE, show_progress = FALSE
  ))
  for (b in c("mean_3s", "slope_intercept")) {
    stage(rec, paste0("hpv_baseline_", b), calc_heat_pulse_velocity(
      hp, methods = methods, probe_config = probe, wood_properties = wood,
      baseline_method = b, confirm_parameters = FALSE, show_progress = FALSE
    ), chain = FALSE)
  }

  vh <- stage(rec, "qc_flags", flag_vh_quality(vh, wood_properties = wood, verbose = FALSE))
  stage(rec, "qc_interpolate", filter_and_interpolate_vh(vh, verbose = FALSE), chain = FALSE)

  stage(rec, "daily_minima", calculate_daily_minima(vh, vh_col = "Vh_cm_hr"), chain = FALSE)
  stage(rec, "changepoints_pelt", detect_changepoints(
    vh_data = vh, sensor_position = "outer", hpv_method = "HRM",
    penalty = "BIC", min_segment_days = spacing$min_segment_days
  ), chain = FALSE)
  dual <- stage(rec, "dual_stable", find_dual_stable_periods(
    vh_data = vh, weather_data = vpd, vh_col = "Vs_cm_hr",
    predawn_window = c(2, 6), mode = "static", site_location = wood$site_location,
    vpd_threshold = 0.5, vpd_stability = 0.1, vh_threshold = 2, vh_stability = 0.5,
    min_n_points = 4, min_segment_days = spacing$min_segment_days
  ), chain = FALSE)

  stage(rec, "spacing_segment", apply_spacing_correction(
    vh, changepoints = spacing$segment_dates, offset_model = "segment",
    correction_math = "burgess", sensor_position = "both", hpv_method = "HRM",
    wood_properties = wood, probe_spacing = probe$probe_spacing, verbose = FALSE
  ), chain = spacing$model == "segment")
  if (!is.null(dual) && isTRUE(dual$n_changepoints > 0)) {
    stage(rec, "spacing_gradient", apply_spacing_correction(
      vh, changepoints = dual$changepoints, offset_model = "gradient",
      correction_math = "burgess", sensor_position = "both", hpv_method = "HRM",
      wood_properties = wood, probe_spacing = probe$probe_spacing, verbose = FALSE
    ), chain = spacing$model == "gradient")
  }
  chain_name <- paste0("spacing_", spacing$model)
  vh <- rec$stages[[chain_name]]$output
  if (is.null(vh)) stop("The chained spacing stage '", chain_name, "' produced nothing.")

  vh <- stage(rec, "wound", apply_wound_correction(
    vh, wood_properties = wood, confirm_parameters = FALSE, verbose = FALSE
  ))

  seg <- stage(rec, "calibration_segmented", compare_methods_segmented(
    vh, primary_method = "HRM", secondary_method = "MHR", sensor_position = "outer",
    create_plots = FALSE, verbose = FALSE, velocity_col = "Vs_cm_hr"
  ))
  if (isTRUE(seg$converged)) {
    for (s in c("outer", "inner")) {
      cal <- stage(rec, paste0("calibration_", s), calibrate_method_to_primary(
        vh, primary_method = "HRM", secondary_method = "MHR", sensor_position = s,
        threshold_velocity = seg$breakpoint, verbose = FALSE, velocity_col = "Vs_cm_hr"
      ))
      if (inherits(cal, "method_calibration")) {
        vh <- stage(rec, paste0("calibration_transform_", s),
                    transform_secondary_method(vh, calibration = cal))
      }
    }
  }

  vh <- stage(rec, "peclet", recalculate_peclet(vh, probe_config = probe, wood_properties = wood))
  vh <- stage(rec, "sdma", apply_sdma_processing(
    vh, secondary_method = "MHR", peclet_threshold = 1, probe_config = probe,
    wood_properties = wood, show_progress = FALSE
  ))

  flux <- stage(rec, "flux_density", apply_flux_conversion(
    vh, wood_properties = wood, velocity_col = "Vs_cm_hr", output_col = "Jv_cm3_cm2_hr"
  ))

  tm <- wood$tree_measurements
  areas <- stage(rec, "sapwood_areas", calc_sapwood_areas(
    dbh = tm$dbh, bark_thickness_dbh = tm$bark_thickness_dbh,
    bark_thickness_probe = tm$bark_thickness_probe,
    sapwood_thickness = tm$sapwood_thickness, probe_config = probe
  ))
  q <- stage(rec, "sap_flux", calc_sap_flux(flux, areas, method = "linear_decay"))
  stage(rec, "sap_flux_integration_app", apply_sap_flux_integration(
    dplyr::mutate(flux, dbh = tm$dbh, sapwood_thickness = tm$sapwood_thickness,
                  bark_thickness_dbh = tm$bark_thickness_dbh,
                  bark_thickness_probe = tm$bark_thickness_probe),
    method = "linear_decay", probe_config = probe
  ), chain = FALSE)

  stage(rec, "daily_flux", aggregate_daily_flux(q, group_cols = "method"))
  stage(rec, "aggregate_flux_daily", aggregate_flux(
    q, period = "daily", agg_fun = "sum", value_col = "Q_total_L_hr"
  ), chain = FALSE)
  invisible(rec)
}

# --- Dataset: bundled 10-day example -----------------------------------------

capture_example <- function() {
  cat("\n== Example (10-day jarrah slice) ==\n")
  rec <- new_recorder()
  ext <- file.path(legacy_dir, "inst", "extdata")
  f <- list(
    heat_pulse  = file.path(ext, "Sample_HeatPulse_Data.txt"),
    weather     = file.path(ext, "Sample_Meteorological_Data.txt"),
    wood        = file.path(ext, "Sample_Wood_Config.yml"),
    sfm1        = file.path(ext, "Sample_SFM1_Summary.csv"),
    dendrometer = file.path(ext, "Sample_Dendrometer_Data.csv"),
    soil        = file.path(ext, "Sample_SoilMoisture_Data.csv")
  )
  tz <- "Australia/Perth"

  # Data Input, as the app does it: read, shift each clock onto local standard
  # time, then keep the whole days every source covers.
  hp_raw <- stage(rec, "import_heat_pulse", read_heat_pulse_data(f$heat_pulse, show_progress = FALSE))
  wx_raw <- stage(rec, "import_weather", read_weather_data(f$weather, confirm = FALSE))
  dendro <- stage(rec, "import_dendrometer", read_dendrometer_data(f$dendrometer))
  stage(rec, "import_soil", read_soil_moisture_data(f$soil), chain = FALSE)
  stage(rec, "site_standard_tz", site_standard_tz(tz), chain = FALSE)
  stage(rec, "estimate_clock_offset_weather", estimate_clock_offset(
    wx_raw$datetime, wx_raw$air_temp_c, latitude = -31.95077, longitude = 115.85103,
    signal = "air_temperature"
  ), chain = FALSE)

  hp <- stage(rec, "align_heat_pulse", apply_clock_offset(hp_raw, utc_offset = 8, tz = tz))
  wx <- stage(rec, "align_weather", apply_clock_offset(wx_raw, utc_offset = 8, tz = tz))
  dendro <- stage(rec, "align_dendrometer", apply_clock_offset(
    select_series(dendro, unique(dendro$series)[1]), utc_offset = 0, tz = tz
  ))
  avail <- stage(rec, "data_availability", summarise_data_availability(
    list("Heat pulse" = hp, "Weather" = wx, "Dendrometer" = dendro), tz = tz
  ))
  days <- stage(rec, "common_days", select_common_days(avail, min_completeness = 90))
  hp <- stage(rec, "trim_heat_pulse", trim_to_days(hp, days, tz = tz))
  wx <- stage(rec, "trim_weather", trim_to_days(wx, days, tz = tz))
  vpd <- stage(rec, "vpd", calc_vpd(wx))

  wood  <- stage(rec, "wood_load", load_wood_properties(f$wood))
  wood  <- stage(rec, "wood_derive", calculate_wood_properties(wood))
  probe <- stage(rec, "probe_load", load_probe_config("symmetrical"))

  first_day <- as.Date(min(hp$measurements$datetime), tz = tz)
  run_chain(rec, hp, vpd, wood, probe,
            methods = c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu"),
            spacing = list(model = "segment", segment_dates = first_day, min_segment_days = 3))

  # Logger-summary (pre-processed) path.
  sfm <- stage(rec, "sfm1_import", read_vh_summary(f$sfm1, verbose = FALSE), chain = FALSE)
  stage(rec, "sfm1_deployments", summarise_deployments(sfm), chain = FALSE)
  if (!is.null(sfm)) {
    dep <- stage(rec, "sfm1_select", select_deployment(sfm, summarise_deployments(sfm)$deployment_id[1]),
                 chain = FALSE)
    stage(rec, "sfm1_recalc_k", recalc_vh_with_k(dep, k_new = 0.0027), chain = FALSE)
  }

  save_fixtures(rec, file.path(pkg_root, "tests", "testthat", "fixtures", "golden", "legacy_example.rds"),
                inputs = lapply(f, basename))
}

# --- Dataset: SX01O204 (Banksia menziesii, thesis Part 2) --------------------

capture_sx01o204 <- function() {
  cat("\n== SX01O204 (thesis Part 2 data) ==\n")
  missing <- !file.exists(unlist(sx_files))
  if (any(missing)) stop("Missing input files: ", paste(unlist(sx_files)[missing], collapse = ", "))
  rec <- new_recorder()
  data_start <- as.Date("2024-10-03")

  hp <- stage(rec, "import_heat_pulse", read_heat_pulse_data(
    sx_files$signal, show_progress = FALSE, trim_incomplete_days = TRUE
  ))
  wx <- stage(rec, "import_weather", read_weather_data(sx_files$weather, confirm = FALSE))
  vpd <- stage(rec, "vpd", dplyr::filter(calc_vpd(wx), as.Date(datetime) >= data_start))
  wood  <- stage(rec, "wood_load", load_wood_properties(sx_files$wood))
  wood  <- stage(rec, "wood_derive", calculate_wood_properties(wood))
  probe <- stage(rec, "probe_load", load_probe_config("symmetrical"))

  # Thesis 2A (results script 2A_baseline_correction_v3.R): HRM, wound first,
  # then dual-stable detection and gradient offset correction. Published
  # anchor: 9 calibration timestamps, offset range -1.883 to +0.021 cm/hr.
  vh_2a <- stage(rec, "thesis2a_hpv", calc_heat_pulse_velocity(
    hp, methods = "HRM", wood_properties = sx_files$wood, probe_spacing = 0.5,
    confirm_parameters = FALSE, show_progress = FALSE
  ), chain = FALSE)
  vh_2a <- stage(rec, "thesis2a_wound", dplyr::filter(
    apply_wound_correction(vh_2a, wound_diameter = 0.19, probe_spacing = "5mm",
                           confirm_parameters = FALSE, verbose = FALSE),
    as.Date(format(datetime, "%Y-%m-%d")) >= data_start
  ), chain = FALSE)
  dual_2a <- stage(rec, "thesis2a_dual_stable", find_dual_stable_periods(
    vh_data = dplyr::filter(vh_2a, sensor_position == "outer", method == "HRM"),
    weather_data = vpd, vh_col = "Vh_cm_hr", vpd_col = "vpd_kpa",
    predawn_window = c(2, 6), vpd_threshold = 0.5, vpd_stability = 0.1,
    vh_threshold = 2, vh_stability = 0.5, min_n_points = 4, min_segment_days = 14
  ), chain = FALSE)
  if (!is.null(dual_2a) && isTRUE(dual_2a$n_changepoints > 0)) {
    for (s in c("outer", "inner")) {
      stage(rec, paste0("thesis2a_gradient_", s), apply_gradient_offset_correction(
        vh_data = dplyr::filter(vh_2a, sensor_position == s, method == "HRM"),
        changepoints = dual_2a$changepoints, vh_col = "Vh_cm_hr", edge_handling = "extend"
      ), chain = FALSE)
    }
    cp <- dual_2a$changepoints
    cat(sprintf("  thesis 2A anchor: %d calibration timestamps, offset %.3f to %.3f cm/hr (expected 9, -1.883 to 0.021)\n",
                nrow(cp), min(cp$vh_value), max(cp$vh_value)))
  }

  # Canonical app-order chain with the two methods sDMA needs.
  hp_trim <- stage(rec, "trim_heat_pulse", subset_heat_pulse_data(
    hp, from = as.POSIXct(paste(data_start, "00:00:00"), tz = "UTC")
  ))
  run_chain(rec, if (is.null(hp_trim)) hp else hp_trim, vpd, wood, probe,
            methods = c("HRM", "MHR"),
            spacing = list(model = "gradient", segment_dates = data_start, min_segment_days = 14))

  save_fixtures(rec, file.path(golden_dir, "legacy_SX01O204.rds"),
                inputs = lapply(sx_files, basename))
}

# --- Run ---------------------------------------------------------------------

cat(sprintf("Legacy code: %s (%s)\n", legacy_ref, substr(legacy_commit, 1, 7)))
if (dataset %in% c("example", "all")) capture_example()
if (dataset %in% c("SX01O204", "all")) capture_sx01o204()
