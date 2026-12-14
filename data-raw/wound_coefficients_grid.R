# data-raw/wound_coefficients_grid.R
#
# Models heat ratio method wound correction coefficients over a grid of probe
# geometries: needle spacing 6.5-10 mm in 0.5 mm steps and needle diameter
# 1.0-2.0 mm in 0.1 mm steps (88 geometries), each with wound widths from
# the needle diameter (a wound no wider than the drilled hole) to 0.40 cm.
# Same model, settings, velocities and fit as data-raw/wound_coefficients.R;
# pulse 2 s for every geometry.
#
# Output:
#   data-raw/wound_grid/vh_<spacing>mm_needle_<d>mm.rds   simulated Vh per run
#   inst/extdata/wound_coefficients_grid.csv  fitted b, c, d, B per row, read
#     by wound_coefficient_grid() and used by correct_wound()
#
# Needle diameters 1.0, 1.5 and 2.0 mm run first (all spacings), then the
# rest. Each geometry is saved as it finishes. A rerun skips saved geometries
# and models only the wound widths a saved geometry is missing, so the script
# can be stopped and restarted, and the wound range widened later. On a
# 10-core laptop with 15 workers each run took about 3.5 s overall: about
# 17 hours for the first grid (wounds from 0.4 mm above the needle,
# 2026-12-10/11) and 3 h 40 min to add the four widths down to the needle
# diameter (2026-12-12). Both runs used a sapfluxr compiled without
# optimisation, about 2.8 times slower than a normal build (same results).
# Install with `R CMD INSTALL --preclean .` first: a plain `R CMD INSTALL .`
# reuses the debug object files devtools::load_all() leaves in src/.
# Windows may power-throttle R processes it treats as background work; if a
# geometry takes much longer, check CPU use.
#   Rscript data-raw/wound_coefficients_grid.R
# Optional: SAPFLUXR_LIB = a library holding the sapfluxr build to use.
#
# Reasoning: knowledge_docs/function_reasoning/20261206_wound_model_spacing.md

lib <- Sys.getenv("SAPFLUXR_LIB")
if (nzchar(lib)) .libPaths(c(lib, .libPaths()))
library(sapfluxr)
ns <- asNamespace("sapfluxr")
settings <- ns$wound_model_settings()

spacings_mm <- seq(6.5, 10, by = 0.5)
needles_mm <- seq(1.0, 2.0, by = 0.1)
pulse_s <- 2
out_dir <- file.path("data-raw", "wound_grid")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

wounds_for <- function(needle_mm) {
  # Wounds start at the needle diameter, a wound no wider than the drilled
  # hole (Burgess et al. 2001 started 0.4 mm wider, at 0.17 cm for 1.3 mm
  # needles), and run to 0.40 cm.
  round(seq(ceiling(round(needle_mm * 10, 6)) / 100, 0.40, by = 0.01), 2)
}

log_line <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), ..., "\n")
  utils::flush.console()
}

n_cores <- max(1L, min(15L, parallel::detectCores() - 1L))
start_cluster <- function() {
  cl <- parallel::makeCluster(n_cores)
  invisible(parallel::clusterCall(cl, function(p) .libPaths(p), .libPaths()))
  invisible(parallel::clusterEvalQ(cl, { library(sapfluxr); NULL }))
  parallel::clusterExport(cl, "settings", envir = globalenv())
  cl
}
cl <- start_cluster()
log_line("sapfluxr", as.character(utils::packageVersion("sapfluxr")),
         "from", find.package("sapfluxr"), "on", n_cores, "workers")

# Coarse needle sizes first, so a usable grid exists early; then the rest.
needle_order <- c(c(1.0, 1.5, 2.0), setdiff(round(needles_mm, 1), c(1.0, 1.5, 2.0)))
vh_file <- function(s, n) file.path(out_dir, sprintf("vh_%gmm_needle_%gmm.rds", s, n))

for (n in needle_order) {
  for (s in spacings_mm) {
    file <- vh_file(s, n)
    saved <- if (file.exists(file)) readRDS(file) else NULL
    wounds <- wounds_for(n)
    if (!is.null(saved)) wounds <- setdiff(wounds, round(saved$jobs$wound, 2))
    if (length(wounds) == 0L) next
    jobs <- expand.grid(vc = settings$fit_vc_cm_hr, wound = wounds,
                        spacing_mm = s, needle_diameter_mm = n)
    jobs$pulse_s <- pulse_s
    t0 <- Sys.time()
    rows <- split(jobs, seq_len(nrow(jobs)))
    # If a worker dies (for example killed by another program), start a new
    # cluster and redo this geometry, up to three times.
    vh <- NULL
    for (attempt in 1:3) {
      vh <- tryCatch(unlist(parallel::parLapplyLB(cl, rows, function(r) {
        sapfluxr:::simulate_wound_vh(
          r$vc, r$wound, r$spacing_mm / 10,
          needle_diameter_cm = r$needle_diameter_mm / 10,
          pulse_s = r$pulse_s, settings = settings
        )
      })), error = function(e) {
        log_line(sprintf("spacing %g mm, needle %g mm: attempt %d failed (%s); restarting workers",
                         s, n, attempt, conditionMessage(e)))
        try(parallel::stopCluster(cl), silent = TRUE)
        cl <<- start_cluster()
        NULL
      })
      if (!is.null(vh)) break
    }
    if (is.null(vh)) stop("spacing ", s, " mm, needle ", n, " mm failed three times")
    jobs$vh <- vh
    if (is.null(saved)) {
      saved <- list(settings = settings, jobs = jobs, started = t0, finished = Sys.time())
    } else {
      if (!identical(saved$settings, settings)) {
        stop("spacing ", s, " mm, needle ", n, " mm was saved with other model settings")
      }
      saved$jobs <- rbind(saved$jobs, jobs)
      saved$extended <- c(saved$extended, Sys.time())
    }
    saveRDS(saved, file)
    log_line(sprintf("spacing %g mm, needle %g mm: %d runs in %.1f min", s, n,
                     nrow(jobs), as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
}

parallel::stopCluster(cl)

# Fit every geometry and wound width ------------------------------------------
# Uses whatever geometries are saved, so it can be run on a partial grid.
sims <- do.call(rbind, lapply(list.files(out_dir, "^vh_.*\\.rds$", full.names = TRUE),
                              function(f) readRDS(f)$jobs))
keys <- c("spacing_mm", "needle_diameter_mm", "pulse_s", "wound")
tables <- do.call(rbind, lapply(split(sims, sims[keys], drop = TRUE), function(d) {
  cbind(d[1, c("spacing_mm", "needle_diameter_mm", "pulse_s")],
        data.frame(wound_diameter_cm = d$wound[1]),
        ns$fit_wound_coefficients(d$vh, d$vc))
}))
rownames(tables) <- NULL
tables <- tables[order(tables$spacing_mm, tables$needle_diameter_mm,
                       tables$wound_diameter_cm), ]
num <- c("b", "c", "d", "B_linear", "r_squared")
tables[num] <- lapply(tables[num], signif, digits = 5)
utils::write.csv(tables, file.path("inst", "extdata", "wound_coefficients_grid.csv"),
                 row.names = FALSE)
log_line("Wrote", nrow(tables), "rows to inst/extdata/wound_coefficients_grid.csv")
