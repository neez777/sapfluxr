# data-raw/wound_coefficients.R
#
# Builds inst/extdata/wound_coefficients_modelled.csv: heat ratio method wound
# correction tables for needle spacings with no published table, made with the
# package's numerical wound model (R/wound_model.R, src/wound_model.cpp).
#
# Steps
#   1. Check the model against the published Burgess et al. (2001) tables for
#      5 mm and 6 mm spacing (1.3 mm stainless steel needles, 60-100 s window).
#      The model's anisotropy (axial / tangential wood conductivity) in
#      inst/configurations/analysis_defaults.yaml was calibrated to these
#      tables; this step reports how closely they are reproduced.
#   2. Model the tables for each geometry in `geometries` and write the CSV.
#
# Install the package first (the model runs from the installed package), then
# run from the package root. About 15 minutes on 15 cores.
#   Rscript data-raw/wound_coefficients.R
#
# Reasoning: knowledge_docs/function_reasoning/20261206_wound_model_spacing.md

library(sapfluxr)
ns <- asNamespace("sapfluxr")
settings <- ns$wound_model_settings()

geometries <- data.frame(
  table = c("7mm", "7.5mm", "8mm"),
  spacing_mm = c(7, 7.5, 8),
  needle_diameter_mm = c(1.3, 1.3, 1.8),
  pulse_s = c(2, 2, 3),
  note = c(
    "ICT SFM1 needles at 7 mm spacing (for example grapevines)",
    "7.5 mm spacing as used by Sapflow+ sensors, 1.3 mm needles",
    "Implexx IX-SF30-G2: 1.8 mm needles, 3 s pulse"
  )
)
wounds_for <- function(needle_mm) {
  # Wounds start just above the needle diameter, as in Burgess's 0.17 cm
  # for 1.3 mm needles, and run to 0.40 cm.
  first <- max(0.17, ceiling((needle_mm / 10 + 0.04) * 100) / 100)
  seq(first, 0.40, by = 0.01)
}

n_cores <- max(1L, min(15L, parallel::detectCores() - 1L))
cl <- parallel::makeCluster(n_cores)
# Use the same library as this session (a wrapper, because serialising
# .libPaths itself would only change a copy of its private environment).
invisible(parallel::clusterCall(cl, function(p) .libPaths(p), .libPaths()))
invisible(parallel::clusterEvalQ(cl, { library(sapfluxr); NULL }))

simulate_jobs <- function(jobs) {
  parallel::clusterExport(cl, c("jobs", "settings"), envir = environment())
  jobs$vh <- parallel::parSapply(cl, seq_len(nrow(jobs)), function(r) {
    sapfluxr:::simulate_wound_vh(
      jobs$vc[r], jobs$wound[r], jobs$spacing_mm[r] / 10,
      needle_diameter_cm = jobs$needle_diameter_mm[r] / 10,
      pulse_s = jobs$pulse_s[r], settings = settings
    )
  })
  jobs
}

fit_tables <- function(sims, keys) {
  out <- lapply(split(sims, sims[keys], drop = TRUE), function(d) {
    cbind(d[1, keys, drop = FALSE], data.frame(wound_diameter_cm = d$wound[1]),
          ns$fit_wound_coefficients(d$vh, d$vc))
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}

# 1. Reproduce the published tables -----------------------------------------
check_jobs <- expand.grid(vc = settings$fit_vc_cm_hr,
                          wound = ns$wound_coefficients_5mm$wound_diameter_cm,
                          spacing_mm = c(5, 6))
check_jobs$needle_diameter_mm <- 1.3
check_jobs$pulse_s <- 2
check <- fit_tables(simulate_jobs(check_jobs), c("spacing_mm", "wound"))
published <- rbind(
  cbind(spacing_mm = 5, ns$wound_coefficients_5mm),
  cbind(spacing_mm = 6, ns$wound_coefficients_6mm)
)
cmp <- merge(check, published, by = c("spacing_mm", "wound_diameter_cm"),
             suffixes = c("_model", "_burgess"))
cmp$B_diff_pct <- 100 * (cmp$B_linear_model / cmp$B_linear_burgess - 1)
cmp$b_diff_pct <- 100 * (cmp$b_model / cmp$b_burgess - 1)
cat("Model against Burgess et al. (2001), anisotropy", settings$anisotropy, "\n")
print(cmp[c("spacing_mm", "wound_diameter_cm", "B_linear_burgess",
            "B_linear_model", "B_diff_pct", "b_diff_pct")], digits = 4)
cat(sprintf("B differences: mean %.2f%%, range %.2f to %.2f%%\n",
            mean(cmp$B_diff_pct), min(cmp$B_diff_pct), max(cmp$B_diff_pct)))

# 2. Model the new tables ------------------------------------------------------
jobs <- do.call(rbind, lapply(seq_len(nrow(geometries)), function(i) {
  g <- geometries[i, ]
  j <- expand.grid(vc = settings$fit_vc_cm_hr, wound = wounds_for(g$needle_diameter_mm))
  cbind(g[rep(1, nrow(j)), c("table", "spacing_mm", "needle_diameter_mm", "pulse_s")], j)
}))
tables <- fit_tables(simulate_jobs(jobs),
                     c("table", "spacing_mm", "needle_diameter_mm", "pulse_s", "wound"))
tables$wound <- NULL
tables <- tables[order(tables$spacing_mm, tables$wound_diameter_cm), ]
num <- c("b", "c", "d", "B_linear", "r_squared")
tables[num] <- lapply(tables[num], signif, digits = 5)

utils::write.csv(tables, "inst/extdata/wound_coefficients_modelled.csv",
                 row.names = FALSE)
parallel::stopCluster(cl)
saveRDS(list(settings = settings, check = cmp, geometries = geometries),
        "data-raw/wound_coefficients_check.rds")
cat("Wrote", nrow(tables), "rows to inst/extdata/wound_coefficients_modelled.csv\n")
