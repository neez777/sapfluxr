# Probe settings: the presets, a user's own file, and changes to either.

test_that("the bundled probes load with the values in their files", {
  probe <- load_probe()
  expect_s3_class(probe, "probe_settings")
  expect_identical(probe, load_probe("symmetrical"))
  expect_equal(probe$upstream_distance_mm, 5)
  expect_equal(probe$downstream_distance_mm, 5)
  expect_equal(probe$needle_diameter_mm, 1.27)
  expect_equal(probe$heat_pulse_duration_s, 2)
  expect_equal(probe_spacing_cm(probe), 0.5)

  expect_equal(probe_spacing_cm(load_probe("symmetrical_6mm")), 0.6)
  expect_equal(probe_spacing_cm(load_probe("implexx_ix_sf30")), 0.8)
  asymmetrical <- load_probe("asymmetrical")
  expect_equal(c(asymmetrical$upstream_distance_mm, asymmetrical$downstream_distance_mm),
               c(5, 10))
})

test_that("every bundled probe is complete", {
  for (name in list_presets("probe")$name) {
    expect_no_message(probe <- load_probe(name))
    expect_named(probe, names(probe_file_spec()$probe))
  }
})

test_that("overrides change any probe setting", {
  probe <- load_probe("symmetrical", overrides = list(
    upstream_distance_mm = 7, downstream_distance_mm = 7, needle_diameter_mm = 1.3,
    heat_pulse_duration_s = 2.68, name = "Seven"
  ))
  expect_equal(probe_spacing_cm(probe), 0.7)
  expect_equal(probe$needle_diameter_mm, 1.3)
  expect_equal(probe$heat_pulse_duration_s, 2.68)
  expect_identical(probe$name, "Seven")
  # The rest is the preset's.
  expect_equal(probe$needle_length_mm, 35)
  expect_error(load_probe(overrides = list(spacing = 7)), "Unknown setting.*`spacing`")
  expect_error(load_probe(overrides = list(7)), "named list")
})

test_that("a probe can come from a file or a list", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c("probe:", "  upstream_distance_mm: 7", "  downstream_distance_mm: 7",
               "  needle_length_mm: 30", "  needle_diameter_mm: 1.3",
               "  inner_sensor_from_tip_mm: 10", "  outer_sensor_from_tip_mm: 20",
               "  spacer_thickness_mm: 0", "  heat_pulse_duration_s: 3"), path)
  from_file <- load_probe(path)
  expect_equal(probe_spacing_cm(from_file), 0.7)
  expect_identical(load_probe(yaml::read_yaml(path))$needle_length_mm, 30)
  # sapflow() reads either itself.
  x <- sapflow(velocity = make_velocity(), probe = path)
  expect_equal(x$tree$probe$heat_pulse_duration_s, 3)
  x <- sapflow(velocity = make_velocity(), probe = yaml::read_yaml(path))
  expect_equal(x$tree$probe$heat_pulse_duration_s, 3)
})

test_that("a probe file's gaps are filled from the usual probe, with a message", {
  spacing <- list(probe = list(upstream_distance_mm = 7, downstream_distance_mm = 7))
  expect_message(probe <- load_probe(spacing), "heat_pulse_duration_s = 2")
  expect_equal(probe$needle_length_mm, 35)
  # The distances are never guessed.
  expect_error(load_probe(list(probe = list(upstream_distance_mm = 7))),
               "need downstream_distance_mm")
  expect_error(load_probe("symmetrical", list(upstream_distance_mm = NULL)),
               "need upstream_distance_mm")
})

test_that("a missing or unreadable probe file is an error", {
  expect_error(load_probe("no_such_probe"), "one of the presets: .*symmetrical")
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines("probe: [1, 2", path)
  expect_error(load_probe(path), "Could not read")
  writeLines("just text", path)
  expect_error(load_probe(path), "holds no settings")
  expect_error(load_probe(5), "path of a YAML file")
})

test_that("a tree file given as a probe says so, and the other way round", {
  tree <- system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")
  expect_error(load_probe(tree), "This is a tree file.*Give it to `tree`")
  probe <- list_presets("probe")$file[1]
  expect_error(load_tree(probe), "This is a probe file.*Give it to `probe`")
})

test_that("probe settings changed after loading are checked by sapflow()", {
  probe <- load_probe()
  probe$heat_pulse_duration_s <- 3L
  x <- sapflow(velocity = make_velocity(), probe = probe)
  expect_identical(x$tree$probe$heat_pulse_duration_s, 3)
  probe$heat_pulse_duration <- 4
  expect_error(sapflow(velocity = make_velocity(), probe = probe),
               "did you mean `heat_pulse_duration_s`")
})

test_that("probe settings print by name", {
  expect_output(print(load_probe()), "upstream_distance_mm +5")
})
