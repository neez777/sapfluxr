# sapfluxr 0.9.3

## Bug Fixes

* **Dual-criterion zero-flow detection found no changepoints on R < 4.5.0.**
  `find_dual_stable_periods()` intersected the VPD-stable and vh-stable date sets
  with `intersect()`. Before R 4.5.0 the set operations applied `as.vector()` to
  their arguments, stripping the `Date` class and returning bare numbers (see
  "The set operations now avoid the `as.vector()` transformation for same-kind
  apparently vector-like operands" in the R 4.5.0 release notes). The following
  `match()` against the daily statistics then compared `"20028"` with
  `"2024-11-01"`, matched nothing, and every mean-vh lookup returned `NA`.

  This is the root cause of the hang fixed in 0.9.2: that all-`NA` vector was
  the input which made `filter_stable_by_spacing()` loop forever. On R 4.5.0 and
  later the class survived and neither symptom appeared, so both faults were
  invisible on current R.

  | | R >= 4.5.0 | R < 4.5.0 |
  |---|---|---|
  | sapfluxr <= 0.9.1 | worked | hung |
  | sapfluxr 0.9.2 | worked | returned zero dual-stable dates |
  | sapfluxr 0.9.3 | works | works |

  The intersection is now taken by subsetting, which preserves the class on
  every R version. Results on R >= 4.5.0 are unchanged.

* **A failed date lookup now raises an error rather than returning nothing.**
  Every dual-stable date originates in `daily_stats$date`, so an unmatched entry
  is always an internal inconsistency. It previously produced an all-`NA` vector
  that yielded zero changepoints and reported "no stable periods found",
  directing users to adjust thresholds that were not the problem. The error now
  names the class of both operands.

* The `detect_stable_vpd_periods()` examples no longer use `intersect()` and
  `setdiff()` on `Date` vectors, which taught the same defect to anyone copying
  them.

# sapfluxr 0.9.2

## Bug Fixes

* **Minimum-spacing filters could loop forever instead of returning.** The three
  spacing filters used by changepoint selection — `filter_stable_by_spacing()`,
  `filter_stable_vpd_by_spacing()` and `filter_by_minimum_spacing()` — removed
  candidates by testing `date_diffs >= min_spacing_days` alone, which does not
  necessarily remove the candidate just selected. Two inputs made the candidate
  set stop shrinking, so the loop ran forever while appending to its result:

  - `min_spacing_days <= 0`, where the selected date's own distance of 0 always
    satisfies the test; and
  - an all-`NA` value vector, where `which.min()` returns `integer(0)`, the
    selected index becomes `NA`, and every computed distance is `NA`.

  The second is reachable in normal use: `find_dual_stable_periods()` looks up
  `mean_predawn_vh` for the intersected dates, and if that lookup does not match
  it passes an all-`NA` vector. The symptom was a pegged CPU and steadily growing
  memory with no error and no result — a hang rather than a failure, which made
  it very hard to diagnose. The selected candidate is now always dropped and an
  all-`NA` window ends the loop, so these functions terminate for every input.
  Selection behaviour is unchanged for valid inputs.

# sapfluxr 0.9.1

## Bug Fixes

* **sDMA output now carries `prepulse_temp_c`.** `apply_sdma_processing()` built its
  `sDMA:<method>` rows without the per-pulse pre-pulse temperature, so the
  temperature-dependent Becker & Edwards (dynamic) sap-flux conversion produced
  all-NA flux for sDMA rows — in the Shiny app, selecting Becker & Edwards yielded a
  result for HRM but not for `sDMA:MHR`. The column is now copied from the HRM
  source rows (pre-pulse temperature is a per-pulse/per-sensor measurement, identical
  across velocity methods for a given pulse, so the value is correct regardless of
  which method the sDMA switch selected). New tests in
  `tests/testthat/test-sdma-methods.R`; reasoning doc
  `knowledge_docs/function_reasoning/20260725_sdma_prepulse_temp_carry_through_reasoning.md`.

  Note: sDMA data must be **recomputed** against the rebuilt package to gain the
  column — existing sDMA results predating this fix will still NA-out under dynamic
  mode until step 7 is re-run.

---

# sapfluxr 0.9.0

## Behaviour Changes

* **`compare_methods_segmented()` now seeds the segmented regression starting value.**
  When `initial_breakpoint` is `NULL` (the default), the starting value is no longer the median
  primary-method velocity. It is now seeded from the R^2 threshold sweep performed by
  `find_optimal_calibration_threshold()`.

  `segmented::segmented()` refines the breakpoint by a local search around its starting value, so
  a poor start converges to a local optimum. In a high-frequency record most pulses are low-flow,
  so the median primary velocity sits in the low-flow cloud and the search settles there — well
  below the true method-handover point.

  The sweep grid is derived from the data (`0` to the 99th percentile of the observed
  primary-method range, in 40 steps) rather than assuming a fixed velocity ceiling, so the seed
  adapts to species, tree, sensor position and units. If the sweep cannot run, the median is used
  as a fallback, reproducing the previous behaviour. Passing `initial_breakpoint` explicitly still
  overrides the seed entirely.

  The seed only places the search in the correct basin — `segmented()` then refines it, and the
  returned breakpoint may fall above or below the seed. Seeding does not force the breakpoint
  upward, so a genuinely low breakpoint is still returned where the data supports one.

  This also reaches `compare_methods_enhanced()`, which forwards `...` to
  `compare_methods_segmented()`, and any caller that leaves `initial_breakpoint` unset — including
  the companion Shiny application, which required no change.

  **Verification status:** this change is not yet confirmed against the field data that prompted
  it. Synthetic hockey-stick datasets — including variants with a low-flow noise floor,
  heteroscedastic noise and a sparse high-flow tail — converge to the correct breakpoint from both
  the old median start and the new seeded start, so the accompanying tests exercise the seeding
  path but do not reproduce the original local-minimum failure. See
  `knowledge_docs/function_reasoning/20260724_segmented_breakpoint_seeding_reasoning.md` for the
  outstanding validation.

## Documentation

* **Becker & Edwards terminology clarified.** Documentation previously attached the Becker &
  Edwards name to `temperature_mode = "static"`, which read as though the per-measurement mode were
  a different method. The name is now reserved for `temperature_mode = "dynamic"`, where the
  temperature dependence is actually exercised, matching the companion Shiny application.
  `"static"` is described as evaluating the same temperature-dependent coefficient at a single
  fixed temperature.

  Wording only — no change to any calculation, argument name or accepted value. `k(T)` still
  underlies both temperature-dependent modes, and `calc_becker_edwards_k()` and the
  `becker_edwards.a0/a1/a2` configuration keys are unchanged, since those name the coefficient
  itself rather than a mode. Affects `calc_sap_flux_density()`, `apply_flux_conversion()`,
  `sap_flux_conversion_factor_at_temp()`, `calc_heat_pulse_velocity()` and vignettes 03 and 07.
* `calc_sap_flux_density()` gained the missing `@param` entries for `temperature_mode` and
  `temperature`, which were undocumented despite being in the signature.
* Fixed a broken reasoning-doc path in `sap_flux_conversion_factor_at_temp()`, which pointed at
  `becker_edwards_heat_capacity.md` rather than the actual
  `260702_becker_edwards_heat_capacity_reasoning.md`.
* New reasoning doc
  `knowledge_docs/function_reasoning/20260724_segmented_breakpoint_seeding_reasoning.md` covers why
  the median was the wrong statistic to initialise a structural-change search with, why the sweep
  grid is data-derived rather than configured, and the multi-start alternative that was considered
  and not taken.
* `compare_methods_segmented()` gains a "Breakpoint Seeding" section in its `@details`, and the
  `initial_breakpoint` parameter documentation now describes the automatic seed.

---

# sapfluxr 0.8.0

## New Features

* **Becker & Edwards temperature-dependent sap-flux conversion.** New exported
  `calc_becker_edwards_k()` returns the Becker & Edwards (1999) heat-capacity coefficient
  `k(T) = 0.400 + 0.00214*T - 0.000006*T^2` (T in degrees Celsius), and
  `sap_flux_conversion_factor_at_temp()` recomputes the sap-flux conversion factor `Z(T)` from it.
  Coefficients are configurable via the analysis YAML (`becker_edwards.a0/a1/a2`).
* `calc_sap_flux_density()` and `apply_flux_conversion()` gain a `temperature_mode` argument:
  `"constant"` (default, unchanged behaviour), `"static"` (single temperature), or `"dynamic"`
  (per-pulse temperature). This makes the heat-capacity term of the Vh→Jv conversion
  temperature-dependent, correcting the systematic bias of assuming constant wood heat capacity
  (worst at night and in cold conditions).
* `calc_heat_pulse_velocity()` now stores a `prepulse_temp_c` column — the representative pre-pulse
  baseline temperature per sensor position — enabling the dynamic Becker & Edwards conversion
  without re-reading raw temperature data. It also stamps the `pre_pulse` period as a result
  attribute (alongside `baseline_method`, `diffusivity`, and `probe_spacing`).
* `get_analysis_param()` is now exported, providing a cache-backed accessor for individual analysis
  configuration values by dotted key (e.g. `get_analysis_param("hrm.start_seconds")`). This pairs
  with the already-exported `set_analysis_param()` and lets callers (including the Shiny app) read
  config-driven values instead of hardcoding them.

## Documentation

* New reasoning doc `knowledge_docs/function_reasoning/260702_becker_edwards_heat_capacity_reasoning.md`
  documents the substitution of `k(T)` into the mass-based `Z` factor and flags it for verification
  against the source article.
* Flux-density vignette updated with the Becker & Edwards temperature options.
* Mermaid pipeline diagram updated: Stage 3 records `prepulse_temp_c`; Stage 8 notes the
  Static/Dynamic Becker & Edwards conversion.

---

# sapfluxr 0.7.0

## Breaking Changes

* `calc_heat_pulse_velocity()` no longer outputs a `peclet_number` column. Péclet numbers are now
  computed exclusively at the sDMA stage from corrected velocities, which is the scientifically
  correct point in the pipeline.

## New Features

* `apply_sdma_processing()` now accepts `probe_config` and `wood_properties` arguments and
  auto-computes the Péclet number internally — no separate `recalculate_peclet()` call is needed.
* `recalculate_peclet()` remains available as an optional pre-inspection utility for users who
  wish to inspect Pe values before committing to sDMA switching.
* Bundled example dataset: a 10-day thesis slice is now shipped in `inst/extdata/` and exposed as
  lazy-loaded data objects (`example_heat_pulse`, `example_weather`, `example_wood_config`) for
  use in vignettes and testing.

## Bug Fixes

* `fill_missing_pulses()` was silently re-injecting a `peclet_number = NA_real_` column into
  placeholder rows via `bind_rows()`, causing the column to reappear in HPV output even after it
  was removed from the C++ core. Fixed by removing the column from both placeholder tibbles.
* `globalVariables()` declaration in `sapfluxr-package.R` updated to remove `"peclet_number"`.

## Documentation

* Mermaid pipeline diagram (`heat_pulse_pipeline.mmd`) updated: the mandatory `recalculate_peclet()`
  node removed from Stage 7; `apply_sdma_processing()` node updated to note auto-computation.
* All vignettes updated to reflect the new Pe-at-sDMA architecture.

---

# sapfluxr 0.6.0

## New Features

* **Pre-pulse baseline expansion**: `calc_heat_pulse_velocity()` now supports three baseline
  methods via `set_analysis_param("baseline.method", ...)`:
  - `"mean_30s"` — 30-second average (original behaviour, default)
  - `"mean_3s"` — 3-second average (last 3 seconds before the pulse)
  - `"slope_intercept"` — linear regression through the pre-pulse period, extrapolated to pulse
    onset
* **HRMXa / HRMXb excluded**: these unpublished methods have been fully removed from all exports,
  documentation, and processing paths.
* Tree Location configuration restructured to support multi-tree deployments cleanly.

## Bug Fixes

* `find_dual_stable_periods()`: fixed a grouping bug where the triple-spacing filter was applied
  before the intersection step, causing second-half deployment dates to be silently dropped.
  The fix bypasses the filter in sub-calls and applies it once post-intersection.
* `filter_predawn()`: corrected timezone handling that caused misaligned predawn windows on
  datasets spanning daylight-saving transitions.

## Internal Changes

* File naming convention updated: step-number prefixes (e.g., `01a_`) retained internally but
  logical grouping improved for clarity.
* C++ source (`src/01e_heat_pulse_velocity.cpp`) updated: Péclet-number declarations and
  computation blocks removed from the HPV core in preparation for 0.7.0 pipeline restructure.

---

# sapfluxr 0.5.0

## New Features

* Added method calibration functions for aligning secondary methods to primary method using linear regression (`calibrate_method_to_primary()`, `calibrate_multiple_methods()`)
* Implemented sDMA (Selectable Dual Method Approach) for automatic method switching based on Peclet number (`apply_sdma_processing()`, `calc_sdma()`)
* Added dual-location calibration workflows for early and late calibration options (`apply_early_calibration_sdma()`, `apply_late_calibration_sdma()`)
* Enhanced wound correction with temporal tracking and support for multiple reinstallation dates
* Added calibration quality metrics (R², RMSE) and diagnostic plots

## Improvements

* Updated column schema to use method-specific diagnostic columns (e.g., `hrm_peclet_number` instead of generic `peclet_number`)
* Improved performance of spacing correction with vectorized operations
* Enhanced data validation and quality control throughout pipeline
* Added comprehensive function reasoning documentation for thesis integration
* Improved error handling and user-friendly error messages

## Documentation

* Added detailed function reasoning documents for calibration and sDMA methods
* Updated workflow diagrams to include calibration and sDMA phases
* Enhanced documentation with usage examples and scientific references
* Created integration guides for calibration workflows

## Bug Fixes

* Fixed column name compatibility in sDMA functions to work with new schema
* Corrected Peclet number calculations for edge cases in low-flow conditions
* Fixed spacing correction baseline selection for heartwood reference method

## Internal Changes

* Reorganised calibration code into separate modules (04a, 04b, 04c)
* Added R6 class support for future code tracking features
* Improved test coverage for calibration and sDMA functions

---

## sapfluxr 0.4.0

## Features

* Complete heat pulse velocity calculation pipeline
* Multiple HPV methods: HRM, MHR, HRMXa, HRMXb, Tmax variants
* Spacing correction with PELT, manual, VPD, and heartwood methods
* Data import supporting JSON, CSV, and legacy formats
* YAML-based configuration for probes and wood properties
* Quality control and validation throughout pipeline

## Initial Release

* First public release of sapfluxr package
* Core functionality for sap flow analysis
* Documentation and vignettes
