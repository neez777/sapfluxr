# sapfluxr 1.0.0

This release rebuilds sapfluxr around a single analysis object. The maths is
carried over: every pipeline stage was checked against the 0.9.3 results on the
bundled example.

## One object, one history

* `sapflow()` builds one object per tree. It holds the raw pulses or imported
  velocities, the weather and other logger series, the tree and probe settings,
  and every result. Each step takes the object and returns it, so
  the whole analysis is a pipe:

  ```r
  x <- sapflow(pulses = hp, weather = wx, probe = "symmetrical", tree = "tree_1.yaml") |>
    calc_velocity() |> flag_quality() |> find_zero_flow() |>
    correct_spacing() |> correct_wound() |> calc_flux_density() |>
    integrate_flux() |> aggregate_flux()
  ```

* **Nothing is overwritten.** `vh_raw_cm_hr` never changes. Each correction
  writes its own column (`vh_filled_cm_hr`, `vh_spacing_cm_hr`,
  `vh_wound_cm_hr`, `vh_cal_cm_hr`, `vh_sdma_cm_hr`), and `vh_cm_hr` is always
  the latest of them. In 0.9.3, gap filling overwrote `Vs_cm_hr` and erased
  earlier corrections; that can no longer happen.
* **Every step is recorded.** `steps(x)` lists them. `write_script(x)` writes an
  R script that rebuilds the analysis from the original files, including the
  clock offset, drift correction and trimming applied before `sapflow()`.
  The Shiny app uses this to export its script, so the script and the
  analysis can no longer drift apart.
* **One file each for the tree, the probe and the analysis settings.** A tree
  file holds everything about one tree, in four sections: its size (`tree`), its
  location (`site`), the wood sample (`wood`) and the probe's installation and
  wound (`installation`). `sapflow(tree = "tree_1.yaml")` reads it. A probe file
  holds the needle geometry and the heat pulse. Every name says its unit, such
  as `dbh_cm`. To start a file, copy the bundled `generic` tree, which explains
  each setting. `load_tree()` and `load_probe()` load the files and replace
  `load_wood_properties()` and `load_probe_config()`; both return plain lists.
* **A misspelt setting stops with a message.** An unknown name, a name under the
  wrong section, or a value of the wrong kind is an error in a tree, probe or
  analysis settings file, and the message suggests the right name. Unknown names
  in tree and probe files used to be ignored, so the value was lost without a
  word. Sizes that can't be right, such as sapwood thicker than the stem, give a
  warning as the tree is loaded. So does a wood sample with a weight or the
  volume missing, including when the file's densities are used instead, and a
  `final_wound_diameter_mm` without the dates the wound grows between, which is
  not used.
* **Change any setting as a file is loaded.** `load_tree("tree_1.yaml", overrides
  = list(dbh_cm = 48.3))` changes any setting by its name in the file, and
  `load_probe()` does the same. A setting can also be changed afterwards
  (`probe$heat_pulse_duration_s <- 3`). Either way `write_script()` names the
  file and lists what was changed, so the script rebuilds the same settings.
* **Which thermal diffusivity is used.** A `thermal_diffusivity_cm2_s` in the tree
  file is always used. Without one, it is calculated from the wood sample, and
  without a sample it is 0.0025 cm^2/s. Before, a value given with a wood sample
  had no effect. `load_tree()` shows the value and where it came from.
* **Constants and limits are analysis settings.** The physical constants, the
  default thermal diffusivity and the largest plausible velocity moved from the
  wood files to the analysis settings. The Siau conductivity coefficient there
  now has an effect; it was fixed in the code. The velocity limit
  (`quality_calculation.hard_max_vh_cm_hr`) is 200 cm/hr for every analysis;
  it was 500 when no wood file was given.
* **Calculated values are never read from a file.** Wood files used to store
  them rounded, and those were used, so velocities and sap flux can differ from
  before by up to about 0.002%.
* **The eucalyptus and pine presets are gone.** Their thermal diffusivities had
  no source.
* **Scripts show what was done.** `write_script()` writes each step with the
  settings it used, including those that came from the analysis settings
  (`calc_velocity(methods = "HRM", baseline = "mean_30s", hrm_averaging =
  "mean_of_ratios", ...)`), and lays long calls out one argument to a line.
  `steps()` lists the same settings.
* **Scripts no longer depend on defaults.** `write_script()` also pins the
  analysis settings: `write_script(x, file = )` writes them all to a settings
  file next to the script (`<name>_settings.yaml`, or `settings_file =`), which
  the script reads with `sapflow(config = )`, with a comment listing those that
  differ from the defaults; a printed script gives only the settings that
  differ from the installed defaults. Every script starts with the new
  `check_settings()`, which warns when the installed sapfluxr version, or its
  default settings, differ from those the analysis was run with. Scripts
  written by earlier builds of 1.0.0 have none of this: settings they leave
  out follow the defaults installed when they are run, so they may not
  reproduce the original results. For example, the HRM averaging default
  changed from `ratio_of_means` to `mean_of_ratios` on 15 December 2026.
* **Settings from the object.** The short baseline window
  (`baseline.short_window_seconds`) and the Becker and Edwards coefficients
  (`becker_edwards`) are now read from the analysis settings, so a project
  YAML or `sapflow(config = )` changes them; they were read from the package
  defaults.
* **Re-running a step clears the steps after it.** A warning says which
  results were removed.
* **Quality flags** have two columns: `quality_flag` is one of `"OK"`,
  `"WARNING"`, `"SUSPECT"` or `"ERROR"`, and `flag_reason` says why (for
  example `"outlier"`, `"extreme_velocity"`, `"logger_no_value"`). They replace
  `DATA_OUTLIER`, `CALC_FAILED` and the rest.
* **Settings** come from three tiers: the package defaults
  (`inst/configurations/analysis_defaults.yaml`), then an optional project
  YAML file or list given to `sapflow(config = )`, then function arguments.
  The resolved settings are kept in the object. There is no global option
  state, so `set_analysis_param()` and its relatives are gone.

## New importers

* `read_heat_pulse()` reads raw temperatures from ICT loggers, as before, and
  any CSV of temperatures once you map its columns with `col_map`. It also
  reads the binary `.bin` files that SFM1 loggers store and Sap Flow Tool
  opens (`format = "sfm_bin"`, found automatically), keeping each pulse's
  logger serial. Each pulse's block header goes into the diagnostics: the
  battery and external supply voltages (R1-5 and R1-6 files) and, for R1-6,
  the heat pulse duration, battery temperature and external supply current.
* A heat pulse duration recorded by the logger (SFM1 R1-6 `.bin` files) is
  used in place of a probe preset's value, with a message when they differ.
  It sets the start of the HRM window and the Tmax (Kluitenberg) and Tmax
  spacing calculations. A probe file, or the result of `load_probe()`,
  keeps its own value.
* `read_velocity()` reads velocities a logger has already calculated:
  * ICT SFM1 exports, read whole with each row's logger serial;
  * Implexx and Edaphic Campbell TOA5 files, with one table per probe. HRM
    comes from the logged Alpha, and Tmax_Coh and Tmax_Klu from the logged
    Tmax. The IX-SF30 needles are 0.8 cm from the heater.
  * any CSV of velocities or ratios, in wide or long layout, optionally split
    by a tree column.
* `find_deployments()` and `select_deployment()` split any imported record,
  raw traces or velocities, into deployments: at a gap longer than a week (168 hours),
  a change of logger serial (SFM1 exports and `.bin` files record it), or a
  break point. They replace the splitting the SFM1 reader did by itself.

  The logger's own corrected outputs (ICT "Corrected", Implexx SFD and
  TotalSapFlow) are never used, because sapfluxr applies its own corrections.
* `read_weather()` and `read_series()` (dendrometer, soil moisture) map their
  columns the same way. All four readers share YAML presets
  (`list_presets("import")`).
* `trim_to_days()` takes `from` and `to` as well as `dates`, and works on every
  reader's output. `summarise_data_availability()` shows each probe,
  deployment and dendrometer as its own source.

## New analysis features

* `calc_velocity()` offers three pre-pulse baselines (`"mean_30s"`,
  `"mean_3s"`, `"slope_intercept"`) and optional Savitzky-Golay smoothing of
  the raw traces. Smoothing adds `MHR_SG`, `Tmax_Coh_SG` and `Tmax_Klu_SG`
  next to the unsmoothed methods, and the Tmax peak time is found to a
  fraction of a sample.
* **Faster velocity calculation, in R.** `calc_velocity()` works out every
  pulse at once, as matrices with one row per pulse and one column per
  sample, instead of looping over pulses. The maths is plain R
  (`R/velocity_traces.R`) and the per-pulse C++ kernels are gone. A year of
  1 Hz traces (16,416 pulses) takes about 1 s instead of 27 s, or 2 s with
  Savitzky-Golay smoothing. The velocities are the same as before, apart from
  exact ties between two smoothed samples with the fitted-line baseline (2 of
  230,412 velocities in that year).
* **Faster ICT import, in R.** `read_heat_pulse()` reads an ICT raw-temperature
  file in one pass over its bytes: the header of each pulse is read by key,
  and every other byte that is not part of a number is blanked before one
  `scan()` reads all the temperatures. The C++ record parser is gone. A year
  of 1 Hz traces (116 MB) imports in about 2.5 s instead of 5.5 s, with
  identical temperatures and diagnostics. The missing-pulse and gap checks no
  longer loop over pulses.
* **Outlier check in R.** `flag_quality()`'s rolling-mean outlier check is
  plain R, working on the whole series at once; the C++ kernel is gone. It
  sums each window in the same order the kernel did, so the same readings
  are flagged.
* **Settings files that can't be found now stop.** `load_tree()`, `load_probe()`
  and `sapflow()` stop when the name is neither a preset nor an existing file,
  saying where they looked and which presets exist, and when a file can't be
  read or is empty. They used to swap in built-in values with a warning, so the
  analysis failed later or used the wrong probe.
* **Split files read as one record.** A long record saved as several files
  (`SFM1B70P_part1.bin`, `SFM1B70P_part2.bin`, ...) is read as one by giving
  `read_heat_pulse()` all the paths; the new `find_file_parts()` lists a split
  file's parts in order and warns when one is missing. Reading one part alone
  says when the others are in its folder. The files must be one logger's and
  one format. Pulses are put in time order and numbered through, a pulse in
  two files is kept once, missing-pulse placeholders are added across the
  joins as within one file, and `diagnostics$source_file` and
  `metadata$files` show where each pulse came from. `write_script()` reads all
  the files again. Works for every raw-temperature format.
* **Damaged sample rates in `.bin` files.** Some SFM1 `.bin` blocks hold no
  valid sample rate. The reader used 1 Hz for them, so that pulse's readings
  ran on for nearly an hour, into the next pulses. They now take the rate of
  the file's other blocks, with a warning.
* **`.bin` files read about 15 times faster.** The reader built a small table
  for every pulse and joined them at the end, which took about 90% of the
  time; it now builds each table once. A 52 MB file (about 920 pulses at
  10 Hz) reads in about 2 s instead of 40 s, and five such parts join in
  about 20 s instead of 3.5 minutes. The data read are identical.
* `pulse_temperatures()` and `plot_pulse_temperatures()` give each
  thermistor's mean temperature, pulse by pulse, from the raw data: a quick
  check for a thermistor that has failed or lost contact.
* `velocity_variants()` calculates every variant side by side (12 for HRM, 3
  for MHR and MHR_SG, 1 for each Tmax method), to compare the options before
  choosing. Each is named in words, such as "HRM (ICT), from end of pulse
  (ICT), 30 s mean" (HRM (Burgess) is the mean of the ratios, HRM (ICT) the
  ratio of the mean rises), and `in_use` marks the variants the analysis
  uses. `plot_velocity_variants()` plots them.
* Rows for pulses missing from the record are always added: the
  `fill_missing` argument of `calc_velocity()` is gone.
* `find_zero_flow()` replaces changepoint and dual-stable detection with one
  function:
  * `approach = "stable"` combines any of sap flow, VPD, soil moisture, wind
    and dendrometer, each with its own criteria;
  * `approach = "cut_stem"` takes an end-of-deployment zero from cutting the
    stem;
  * approaches can be combined with `add = TRUE`.

  The dendrometer test asks for a steady stem: no more than one sensor step
  of change in any hour of the predawn window (`rate_steps_max = 1`). An
  optional `"temperature"` source asks for steady air temperature, so a
  cooling night that shrinks the stem and sensor frame is not read as flow.
* `clean_dendro()` checks a dendrometer record before the zero-flow test. It
  flags days when the sensor was not following the stem (a flat, stuck
  reading) or was still settling in after installation as `SUSPECT`, removes
  jumps, and works out tree water deficit (`twd`). The raw readings are kept;
  `dendro_jumps()` lists the jumps found. The zero-flow test then uses the
  checked record and leaves flagged nights to the other sources.
* `find_zero_flow(approach = "changepoint", penalty = "AIC")` is accepted,
  as the app offered it; AIC finds at least as many changepoints as BIC.
* `plot_calibration(methods = )` draws only the methods asked for.
* `calibrate_methods(window = )` sets the calibration window for each method
  in Peclet numbers. By default MHR is fitted from Pe 0.3 and the Tmax
  methods from Pe 0.7 to 1, because a fit that starts from zero flow reads too
  high at fast flow; the windows are in the `calibration.window` settings.
* `correct_wound()` has wound coefficients for needle spacings of 7.5 to 8 mm
  and needle diameters of 1.0 to 2.0 mm as well as the published 5 and 6 mm
  tables (Burgess et al. 2001). The new coefficients come from a numerical
  model of the heat pulse in wounded sapwood, calibrated to reproduce the
  published tables. They cover wounds from the needle diameter (a wound no
  wider than the drilled hole) to 0.40 cm, and are interpolated at the
  probe's spacing and needle diameter (`coefficients = ` and
  `needle_diameter = ` override them).
* **The wound model is now its own package,
  [sapfluxrwound](https://github.com/neez777/sapfluxrwound)**, so sapfluxr has
  no compiled code and installs without Rtools. `model_wound_coefficients()`
  and the coefficients for other spacings from 6.5 to 10 mm, which earlier
  builds of 1.0.0 had, moved there unchanged. For a probe sapfluxr doesn't
  cover, sapfluxrwound saves a coefficient file that
  `correct_wound(coefficients = "<file>.csv")` reads and checks against the
  probe. `wound_coverage()` says whether a probe needs one, and gives the
  commands. `read_wound_coefficients()` opens a file to look at.
* `correct_wound()` warns when the published 5 and 6 mm tables, which are for
  1.3 mm needles, are used with needles more than 0.2 mm thicker or thinner.
  The results don't change.
* `correct_wound()` warns when a coefficient file was made for a thermal
  diffusivity more than 5% from the one the velocities were calculated with
  (`wound_coefficients.diffusivity_tolerance_percent` in the settings). For
  imported velocities that haven't been recalculated, that is the logger's. The
  results don't change. When a probe needs a coefficient file, the commands
  that sapfluxr shows for making one now ask for that diffusivity.
* `plot_figure()` draws figures common in sap flow papers: the mean diel
  course, a date by time-of-day fingerprint, seasonal sap flow with its
  drivers, night over day flow, hysteresis against VPD, the HRM window of one
  pulse, sap flow with stem radius and tree water deficit, and the radial
  profile. The radial profile shows each sapwood ring's level as
  `integrate_flux()` used it, the ring's share of water use, and a simulated
  profile that rises from zero at the cambium and falls to zero at the
  heartwood, holding the same area as the ring levels.
  `plot_data()` returns the data behind each.
* `plot_corrections()` takes `stages`, to show only some correction stages,
  and `plot_flux()` takes `methods`, and `sensors` for sap flux density.
* `correct_spacing(math = "tmax_geometry")` estimates needle positions from
  zero-flow peak times and an independent k (Ren et al. 2017).
* `estimate_from_tmax()` gives thermal diffusivity for a known spacing, or the
  needle spacing for a known k, from zero-flow peak times. It replaces
  `estimate_k_from_tmax()`.
* The Peclet number is now computed once, from the spacing-corrected HRM
  velocity before wound correction, and read by `apply_sdma()`.
* `calc_velocity(k = )` recalculates imported velocities from their ratios with
  a new thermal diffusivity, and keeps the imported values. Without it they keep
  the logger's value, and the first step after `sapflow()` now warns when that is
  more than 1% from the tree's. HRM and MHR velocities, and the sap flow
  calculated from them, are out by the same percentage.
* `check_sensor_position()` compares each sensor's depth from the cambium
  with the sapwood depth, and with whether its trace shows a daily cycle of
  meaningful size. A sensor placed in heartwood that shows clear daily flow,
  or one placed in sapwood that shows none, means the sapwood depth, the bark
  thickness at the probe or the probe spacer may be wrong, or the sensor has
  failed. `flag_quality()` runs the check, warns on a mismatch and keeps the
  table in `x$checks$sensor_position` (`check_position = FALSE` turns it off).
  Thresholds are in the `sensor_check` settings.
* `pipeline_status()` lists the processing steps, whether each has been
  applied and, if it can't run yet, why. The Shiny app uses it to mark
  finished pages and explain unavailable ones.

## Results that differ from the previous release

* **The HRM window starts at the end of the heat pulse by default.** Two
  new `calc_velocity()` arguments (settings `hrm.averaging` and `hrm.timing`)
  choose between the conventions of Burgess et al. (2001) and of ICT
  International's Sap Flow Tool:
  * `hrm_timing = "pulse_end"` (default) counts the 60-100 s window from the
    end of the heat pulse, as ICT does, so it starts the probe's
    `heat_pulse_duration` later than 0.9.3. `"pulse_start"` counts it from
    the start, as 0.9.3 did.
  * `hrm_averaging = "mean_of_ratios"` (default) is the 0.9.3 behaviour
    (Burgess et al. 2001): the ratio at each sample, averaged.
    `"ratio_of_means"` takes the ratio of the mean downstream and upstream
    rises over the window, as ICT does.

  Both ICT options together reproduce Sap Flow Tool 1.6.0's uncorrected
  velocities on an SFM1 record to rounding error, given the logger's 3 s
  pulse. 0.9.3 velocities were 1-2% higher there, with occasional larger
  errors on single pulses where the upstream rise was small.
* **The HRM window and pulse-trace time axis are one sample later.** 0.9.3
  labelled the last pre-pulse sample 0 s. Time is now counted from the first
  sample after the pre-pulse period, when the pulse starts, as the MHR and Tmax
  peak times always were. `hrm_window_start_sec` and the pulse plots shift by
  one sampling interval.
* **sDMA switching.** Because the Peclet number now comes from the velocity
  before wound correction, sDMA switches far less often. On the bundled
  example no pulse switches; in 0.9.3, 21% of rows switched to the
  secondary method. Daily totals change wherever 0.9.3 switched.
* **Polynomial wound correction.** `correct_wound(math = "polynomial")` now
  uses Burgess et al. (2001) Eq. 6, `b * Vh + c * Vh^2 + d * Vh^3`. 0.9.3
  squared and cubed the products (`(c * Vh)^2 + (d * Vh)^3`), which made those
  terms vanishingly small, so the correction was close to `b * Vh`. The
  default linear correction is unchanged.
* **Published wound widths only.** The 5 and 6 mm wound tables had rows for
  0.25, 0.27 and 0.29 cm that are not in Burgess et al. (2001). They are
  removed, and `correct_wound()` interpolates between the published widths
  there. Only wounds between 0.24 and 0.30 cm change: the default linear
  correction by up to 0.5%, the polynomial one by up to 2% at velocities to
  20 cm/hr and 5% at 40 cm/hr. Six *b* values in the 6 mm table, 0.0001 below
  the paper's, are corrected; they change the polynomial correction by less
  than 0.01%.
* **Wound growth with some removal diameters missing.** When some
  reinstallations had a measured wound and others did not, 0.9.3 gave the
  installations without one no growth at all. They now grow at the last
  installation's rate, as they always did when no removal diameters were
  given.
* **Zero-flow dates.** 0.9.3 labelled predawn windows by their UTC date, so in
  time zones east of UTC each dual-stable night was reported one day early.
  Dates are now local site dates.
* **Calibration window.** 0.9.3 calibrated every secondary method on all
  readings from zero flow up to the breakpoint. MHR is now fitted from Pe 0.3
  and the Tmax methods from Pe 0.7 to 1, so their calibrated values differ.
  `window = c(0, "breakpoint")` restores the old fit.
* **Extreme velocities from loggers.** Imported velocities beyond the
  extreme limit are flagged `WARNING` (`extreme_velocity`), as calculated
  ones were. `flag_quality()` then raises any that are also above the
  illogical limit to `ERROR`.
* **Calibrating a sensor with no flow.** `calibrate_methods()` no longer
  calibrates a sensor whose HRM trace shows no daily cycle while another
  sensor's does, such as an inner sensor in heartwood: 0.9.3 fitted it
  anyway. That sensor's secondary method is
  left uncalibrated, with the reason in `x$calibration$fits$reason`, and
  `apply_sdma()` keeps HRM for it. `check_flow = FALSE` restores the old
  behaviour.
* **Time.** Every timestamp is held in local standard time for the site
  (`site_standard_tz()`, no daylight saving). Readers label the logger's
  clock with `tz`, and `apply_clock_offset()` sets the offset once.
* **Gap filling counts readings, not hours.** `fill_gaps()` fills a reading
  only when it is the only one missing or chosen in a row and the readings
  either side are both flagged `OK`, with a straight line between them. It
  works the same whether readings are 10 minutes or 2 hours apart.
  `max_gap_readings` (setting `gap_filling.max_gap_readings`, default 1)
  replaces `max_gap_hours`. 0.9.3 filled gaps up to 1 hour, measured from the
  reading before to the reading after: one reading of 30 minute data, up to
  five readings of 10 minute data, none of hourly data, and its readings
  either side needed only a value. Readings are counted by time, so a
  timestamp missing from the table counts as a missing reading, a stray
  pulse seconds after another does not, and a logger clock a second out
  changes nothing. Unfilled readings are flagged `gap_too_long` or, when a
  reading either side is not `OK`, `flagged_neighbour`. The `method`
  argument and the moving-average fill are gone. On the 0.9.3 test data the
  same readings are filled with the same values, plus two single readings
  0.9.3 missed by a second of clock drift.
* **Rapid changes across a removed reading.** `flag_quality()` judges the
  change between two readings against `max_change` for each reading interval
  between them, so a step across a reading removed as an outlier is allowed
  twice the change. It used to be judged as one step, which flagged the
  reading after the gap and left the gap unfilled (`flagged_neighbour`). The
  check is now plain R; the C++ kernel is gone.
* **Rapid changes after a spike.** `flag_quality()` compares each reading
  with the last reading it has not flagged, as its help said. 0.9.3 compared
  it with the reading just before, even one just flagged, so a lone spike
  flagged the reading after it as well, and the gap of two was too long to
  fill. A reading that fails but is close to the flagged one just before it
  marks a step to a new level: it is kept, so one real step flags one
  reading. On the 0.9.3 test data, the only readings no longer flagged are
  ones that followed a spike.
* **Choosing empty readings.** Rows with no velocity are filled only when
  `"missing_value"` is one of `fill_gaps(reasons = )`, as it is by default;
  0.9.3 always filled them. `"missing_pulse"` is read as `"missing_value"`.
  `negative_velocity` and `cross_sensor` can be chosen too. The preview
  (`dry_run = TRUE`) and `x$tree$filled_gaps` list only gaps holding readings
  chosen for filling, with the number of readings in each and its `outcome`:
  `"filled"`, `"too_long"`, `"flagged_neighbour"` or `"series_end"` (a gap at
  the start or end of a record, with a reading on one side only).
* **Water-use completeness.** `aggregate_flux()` counts only readings with
  flux density. `integrate_flux()` counts missing flux density as zero flow
  and now marks those timestamps (`flux_missing` in `flux(x, "tree")`), so a
  day with unfilled gaps shows a completeness below 1 and can be dropped with
  `min_completeness`. 0.9.3 counted every row.
* `plot_velocity(column = "vh_filled_cm_hr")` shows the uncorrected
  velocities with the filled values in place.
* **Missing ICT pulses.** A pulse missing from an ICT raw-temperature file is
  placed at the pulse interval after the pulse before it (for 30 minute data,
  30 minutes later). 0.9.3 read the interval in minutes as seconds and placed
  it 30 seconds later, so its `missing_pulse` row in the velocity table had
  that time. The placeholder rows also no longer add five empty columns
  (`battery_voltage`, `battery_current`, `temp_logger`, `sensor_1`,
  `sensor_2`) to the diagnostics. `example_heat_pulse` was rebuilt.
* Imported heat pulse data record the sapfluxr version that read them
  (`metadata$package_version`). It was always recorded as "dev".
* **Sap flux density at a wood temperature was too high.** With
  `calc_flux_density(temperature = "static")` or `"dynamic"`, Becker and Edwards'
  heat capacity coefficient was applied to the mass of wood instead of its
  volume, which made sap flux density and water use about 13 to 15% too high.
  At 20 degrees C both now agree with `"constant"`, which was right and has not
  changed. 0.9.3 had the same error.
* ICT text files in the older layout, with `"Rdg"` blocks, stop with an error
  that says what to do instead. They used to give an empty record.

## Removed

* HRMXa and HRMXb are not part of this release.
* The SILO importers, which give only daily data.
* The second aggregation chain (`aggregate_daily()`, `apply_sapwood_metrics()`
  and the normalisation helpers), which expected a column nothing produced.
* `apply_zero_flow_offset()`, superseded by the spacing-correction offset.
* Interactive `readline()` prompts.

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

# sapfluxr 0.4.0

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
