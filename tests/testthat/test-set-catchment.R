# =============================================================================
# Tool:         test-set-catchment
# Description:  set_catchment() writes each setting into the file it belongs to, by name, and
#               refuses one that neither file takes
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-27
# Tier:         1
# Inputs:       temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, withr, yaml
# =============================================================================

test_that("set_catchment() writes each setting into the right file, in place", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  written <- set_catchment(folder, area_km2 = 52.3, step_hours = 1,
                           period = c("2015-10-01", "2024-10-01"),
                           gauge_ids = c("254336TP", "SS92F014"),
                           effort = "quick", flood_response = TRUE,
                           calibration = c("2016-10-01", "2021-09-30 23:00"),
                           check_min_floods = 5, name = "Test River", gauge = "999")
  expect_equal(unname(written[names(written) == "area_km2"]), c("rain.yml", "site.yml"))
  rain <- yaml::read_yaml(file.path(folder, "rain.yml"))
  site <- yaml::read_yaml(file.path(folder, "site.yml"))
  expect_equal(rain$catchment$area_km2, 52.3)
  expect_equal(site$site$area_km2, 52.3)
  expect_equal(site$data$step_hours, 1)
  expect_equal(rain$period$period_from, "2015-10-01")
  expect_equal(rain$period$period_to, "2024-10-01")
  expect_equal(unlist(rain$rain_gauges$gauge_ids), c("254336TP", "SS92F014"))
  expect_equal(site$effort, "quick")
  expect_true(site$flood_response)
  expect_equal(unlist(site$calibration), c("2016-10-01", "2021-09-30 23:00"))
  expect_equal(site$check_min_floods, 5)        # added: the short file leaves it out
  expect_identical(site$site$gauge, "999")      # stays text
  expect_equal(site$site$name, "Test River")
  # Nothing else moved: the validation window and the stop are as they were.
  expect_equal(unlist(site$validation), c("2019-10-01", "2024-09-30 23:45"))
  expect_true(site$stop_after_checks)
  # Both files still read as settings (area, step and the rest are valid keys).
  expect_no_error(reach.utils::read_flat_yaml(
    file.path(folder, "rain.yml"), reach.forcing::rain_setting_names(), "rain.yml"))
})

test_that("set_catchment() replaces a block value and refuses a misspelt setting", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  # The template's gauges: block is three lines; one value replaces all of them.
  set_catchment(folder, search_radius_km = 15, gauge_ids = character(0))
  rain <- yaml::read_yaml(file.path(folder, "rain.yml"))
  expect_equal(rain$rain_gauges$search_radius_km, 15)
  expect_length(rain$rain_gauges$gauge_ids, 0)
  expect_error(set_catchment(folder, efort = "quick"), "Not a setting")
  expect_error(set_catchment(folder, period = "2015-10-01"), "period must be")
  expect_error(set_catchment(file.path(folder, "nowhere"), effort = "quick"), "folder")
  # Setting a key twice leaves one line.
  set_catchment(folder, effort = "quick")
  set_catchment(folder, effort = "thorough")
  site <- readLines(file.path(folder, "site.yml"))
  expect_equal(sum(grepl("^effort:", site)), 1)
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$effort, "thorough")
})

test_that("new_catchment() takes settings in the one call, and a file left readable", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder, area_km2 = 40, step_hours = 0.25,
                                 period = c("2016-10-01", "2023-10-01"), effort = "quick"))
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$data$step_hours, 0.25)
  expect_equal(yaml::read_yaml(file.path(folder, "rain.yml"))$period$period_to, "2023-10-01")
  # An existing file is never overwritten, but the settings given still go into it.
  suppressMessages(new_catchment(folder, effort = "thorough"))
  expect_equal(yaml::read_yaml(file.path(folder, "site.yml"))$effort, "thorough")
})

test_that("new_catchment() writes the short rain.yml, and set_catchment() reaches the rest", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  lines <- readLines(file.path(folder, "rain.yml"))
  expect_lt(length(lines), 60)
  set_catchment(folder, grid_spacing_m = 250, rain_methods = c("thiessen", "idw"))
  s <- reach.forcing::read_rain_settings(file.path(folder, "rain.yml"))
  expect_equal(s$grid_spacing_m, 250)
  expect_equal(s$rain_methods, c("thiessen", "idw"))
})

test_that("set_catchment() writes a window of blocks, which reads back as given", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  set_catchment(folder,
                calibration = list(c("2010-10-01", "2012-09-30 23:00"),
                                   c("2013-10-01", "2015-09-30 23:00")),
                validation = list(c("2012-10-01", "2013-09-30 23:00"),
                                  c("2015-10-01", "2016-09-30 23:00")))
  site <- yaml::read_yaml(file.path(folder, "site.yml"))
  expect_length(site$calibration, 2L)
  expect_equal(unlist(site$calibration[[2]]), c("2013-10-01", "2015-09-30 23:00"))
  expect_length(site$validation, 2L)
})

# Regression: a backslash was written as it stood, which YAML reads as a special character.
test_that("a Windows path set by name reads back as it was given", {
  folder <- withr::local_tempdir()
  suppressMessages(new_catchment(folder))
  set_catchment(folder, catchment_boundary = "C:\\new\\boundary.shp")
  rain <- yaml::read_yaml(file.path(folder, "rain.yml"))
  expect_identical(rain$catchment$catchment_boundary, "C:\\new\\boundary.shp")
})
