test_that("headers are normalised for matching", {
  header <- c("﻿Date_Time", "Air Temperature_°C ", "  Relative   Humidity_%")
  out <- sapfluxr:::normalise_header(header)
  expect_identical(out[1], "date_time")
  expect_match(out[2], "^air temperature_")
  expect_identical(out[3], "relative humidity_%")
})

test_that("weather columns are detected from a real-world header", {
  preset <- sapfluxr:::load_import_preset("generic_weather")
  header <- c("﻿Date_Time", "Air Temperature_°C ", "Relative Humidity_%",
              "Atmospheric Pressure_kPa")
  found <- sapfluxr:::detect_columns(header, preset$columns)
  expect_identical(found[["datetime"]], header[1])
  expect_identical(found[["air_temp_c"]], header[2])
  expect_identical(found[["relative_humidity"]], header[3])
  expect_identical(found[["pressure_kpa"]], header[4])
  expect_true(is.na(found[["wind_speed_m_s"]]))
})

test_that("SFM1 columns are detected and corrected outputs ignored", {
  preset <- sapfluxr:::load_import_preset("ict_sfm1")
  header <- c("Date ", "Time ", "Uncorrected Out (cm/hr)", "Uncorrected In (cm/hr)",
              "Corrected Out (cm/hr)", "Corrected In (cm/hr)",
              "Sap Flow Out (kg/hr)", "Ratio Out", "Ratio In",
              "Max Td Out (°C)")
  found <- sapfluxr:::detect_columns(header, preset$columns, preset$ignore)
  expect_identical(found[["vh_raw_outer_cm_hr"]], "Uncorrected Out (cm/hr)")
  expect_identical(found[["temp_ratio_inner"]], "Ratio In")
  expect_false(any(grepl("^Corrected|^Sap Flow", stats::na.omit(found))))
})

test_that("each file column is claimed by one target only", {
  found <- sapfluxr:::detect_columns(
    c("temp_a", "temp_b"),
    list(first = "^temp", second = "^temp")
  )
  expect_identical(unname(found), c("temp_a", "temp_b"))
})

test_that("map_columns() renames, checks and records the mapping", {
  data <- data.frame(Stamp = 1:2, T = c(10, 11), RH = c(50, 60), Junk = 0)
  out <- sapfluxr:::map_columns(
    data, c(datetime = "Stamp", air_temp_c = "T", relative_humidity = "RH",
            pressure_kpa = NA),
    required = c("datetime", "air_temp_c")
  )
  expect_identical(names(out), c("datetime", "air_temp_c", "relative_humidity"))
  expect_identical(attr(out, "column_mapping"),
                   c(datetime = "Stamp", air_temp_c = "T", relative_humidity = "RH"))

  kept <- sapfluxr:::map_columns(data, c(datetime = "Stamp"), keep_unmapped = TRUE)
  expect_true(all(c("datetime", "T", "Junk") %in% names(kept)))

  expect_error(sapfluxr:::map_columns(data, c(datetime = "Nope")), "not found")
  expect_error(sapfluxr:::map_columns(data, c(datetime = "Stamp"),
                                      required = "air_temp_c"), "not mapped")
  expect_error(sapfluxr:::map_columns(data, "Stamp"), "named character")
})

test_that("every shipped import preset is valid", {
  presets <- list_presets("import")
  expect_true(all(c("ict_sfm1", "implexx_toa5", "generic_weather",
                    "tomst_dendro_long", "ict_json") %in% presets$name))
  for (name in presets$name) {
    expect_s3_class(sapfluxr:::load_import_preset(name), "sapfluxr_preset")
  }
  expect_error(sapfluxr:::load_import_preset("nope"), "Available")
})

test_that("invalid presets are rejected with reasons", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c("name: bad", "reader: soup", "columns: [a, b]"), path)
  expect_error(sapfluxr:::load_import_preset(path), "reader")
})

test_that("probe and tree presets are listed, including the Implexx probe", {
  probes <- list_presets("probe")
  expect_true(all(c("symmetrical", "implexx_ix_sf30") %in% probes$name))
  expect_true("generic" %in% list_presets("tree")$name)
  expect_true(all(nzchar(c(probes$description, list_presets("tree")$description))))

  probe <- load_probe("implexx_ix_sf30")
  expect_equal(probe$heat_pulse_duration_s, 3)
  expect_equal(probe_spacing_cm(probe), 0.8)
})
