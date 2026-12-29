# =============================================================================
# Tool:         test-inception-report
# Description:  inception_report() against a made-up year whose answers can be worked by hand
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, withr, yaml
# =============================================================================

# The water year from 1 October 2010 by the hour: 8760 steps.
hours <- as.POSIXct("2010-10-01 09:00:00", tz = "UTC") + 3600 * (0:8759)

# A catchment 10 km square. Gauge A is at x = 2 km and B at 6 km, so the line between their polygons
# is at 4 km: weights 0.4 and 0.6. Rain is 0.1 mm an hour at A and 0.2 at B.
make_catchment <- function(settings = list(), a = 0.1, b = 0.2, level = 0.5, flow = level,
                           env = parent.frame()) {
  folder <- file.path(withr::local_tempdir(.local_envir = env), "Test_Brook")
  dir.create(file.path(folder, "data"), recursive = TRUE)
  put <- function(value, name) {
    data.table::fwrite(data.frame(time = format(hours, "%Y-%m-%d %H:%M:%S"), value = value),
                       file.path(folder, "data", name))
  }
  put(a, "a.csv")
  put(b, "b.csv")
  put(level, "level.csv")
  put(flow, "flow.csv")
  data.table::fwrite(data.frame(x = c(0, 10, 10, 0, 0) * 1000, y = c(0, 0, 10, 10, 0) * 1000),
                     file.path(folder, "data", "boundary.csv"))
  basic <- list(
    from_year = 2010L, to_year = 2010L, flow_file = "flow.csv", level_file = "level.csv",
    rain_gauges = list(
      list(id = "0A", name = "A", file = "a.csv", x = 2000, y = 5000, saar = 800, elevation = 100),
      list(id = "0B", name = "B", file = "b.csv", x = 6000, y = 5000, saar = 1250,
           elevation = 300)),
    boundary_file = "boundary.csv")
  yaml::write_yaml(utils::modifyList(basic, settings), file.path(folder, "inception.yml"))
  folder
}

run <- function(folder) suppressMessages(inception_report(folder))

test_that("a full set of files gives the answers worked by hand", {
  # The curve is a straight line from 0 to 400 m, so heights halfway between the gauges split
  # the catchment in two.
  folder <- make_catchment(list(
    catchment_saar = 1000, hypsometric_file = "heights.csv",
    rating_limbs = list(list(from = 0, to = 2, C = 1, a = 0, n = 1)),
    flow_thresholds = list(QMED = 0.6)))
  data.table::fwrite(data.frame(elevation = seq(0, 400, 10), area_fraction = seq(1, 0, -0.025)),
                     file.path(folder, "data", "heights.csv"))
  x <- run(folder)

  expect_s3_class(x, "flode_inception")
  expect_equal(x$coverage$station, c("Flow station", "Flow station", "A", "B"))
  expect_equal(x$coverage$readings_pct, rep(100, 4))
  expect_equal(x$annual_rain$average_mm, c(876, 1752))         # 8760 hours
  expect_equal(x$annual_rain$ratio, c(876 / 800, 1752 / 1250))
  expect_equal(as.numeric(x$weights), c(0.4, 0.6), tolerance = 1e-6)
  # 0.4 x 0.1 x 1000/800 + 0.6 x 0.2 x 1000/1250
  expect_equal(range(x$catchment_rain$rain_mm), c(0.146, 0.146), tolerance = 1e-6)
  # Q = h, and the flow is the level.
  expect_equal(x$comparison$summary$largest_difference, c(0, 0))
  expect_length(x$flags, 0)
  expect_named(x$left_out, "Largest events")

  weights <- data.table::fread(file.path(folder, "inception", "tables", "gauge_weights.csv"))
  expect_equal(weights$weight_by_elevation, c(0.5, 0.5), tolerance = 0.03)
  rain <- readLines(file.path(folder, "inception", "pdm", "rainfall.csv"))
  expect_length(rain, 8761)
  html <- paste(readLines(x$report, warn = FALSE), collapse = "")
  for (part in c("Water years", "Double mass", "Gauge weights", "Hypsometric|heights", "Rating",
                 "Files for PDM for PCs")) {
    expect_match(html, part)
  }
  expect_output(print(x), "Test_Brook.*Nothing was flagged.*Largest events: no performance_file")
})

test_that("what is wrong with the data is flagged, and nothing stops", {
  level <- rep(0.5, 8760)
  level[1:876] <- 2.5                       # a tenth is above the rating
  flow <- level
  flow[4381:8760] <- NA                     # half the year
  a <- rep(0.1, 8760)
  a[24 * 100 + 1:720] <- 0                  # 30 days dry, while B has 24 x 0.2 x 30 = 144 mm
  b <- rep(0.2, 8760)
  b[c(5, 9)] <- -1
  folder <- make_catchment(list(rating_limbs = list(
    list(from = 0, to = 1, C = 1, a = 0, n = 1),
    list(from = 1, to = 2, C = 1.1, a = 0, n = 1))), a = a, b = b, level = level, flow = flow)
  x <- run(folder)
  has <- function(text) expect_true(any(grepl(text, x$flags, fixed = TRUE)), info = text)
  has("Flow station flow has 50.0% of its readings.")
  has("B has 2 rain readings below zero, taken as missing.")
  has("A recorded no rain from 9 January 2011 to 7 February 2011")
  has("while the others averaged 144 mm.")
  has("do not meet at 1 m: the flow steps by +0.1 m3/s (+10.0%).")
  has("10.00% of levels are outside the rating.")
  expect_length(x$flags, 5)
  expect_output(print(x), "To look into")
  # Where B is missing A has all the weight.
  expect_equal(x$catchment_rain$rain_mm[5], 0.1)
})

test_that("a dry gauge is flagged at 50 mm, not below, and not across a missing day", {
  day <- as.Date("2020-01-01") + 0:9
  flags <- function(a, b) .inception_dry_flags(list(day = day, rain = cbind(A = a, B = b)))
  expect_length(flags(rep(0, 10), rep(5, 10)), 1)              # 50 mm
  expect_length(flags(rep(0, 10), rep(4.9, 10)), 0)
  expect_length(flags(c(rep(0, 5), NA, rep(0, 4)), rep(9, 10)), 0)   # 45 and 36 mm
  expect_length(flags(rep(1, 10), rep(0, 10)), 0)              # B missed 10 mm
  expect_null(.inception_dry_flags(list(day = day, rain = cbind(A = rep(0, 10)))))
})

test_that("sections with nothing to work on are left out, with why", {
  folder <- make_catchment()
  yaml::write_yaml(list(from_year = 2010L, to_year = 2010L, flow_file = "flow.csv"),
                   file.path(folder, "inception.yml"))
  x <- run(folder)
  expect_true(all(c("Level", "Rain", "Rating", "Largest events") %in% names(x$left_out)))
  expect_null(x$weights)
  expect_null(x$catchment_rain)
  expect_false(file.exists(file.path(folder, "inception", "pdm", "rainfall.csv")))
  # Rain without a boundary is a plain average.
  x <- run(make_catchment(list(boundary_file = NULL)))
  expect_equal(x$catchment_rain$rain_mm[1], 0.15)
  expect_true("Thiessen weights" %in% names(x$left_out))
})

test_that("inception.yml's problems are all named at once", {
  folder <- make_catchment()
  expect_error(run(withr::local_tempdir()), "There is no inception.yml")
  yaml::write_yaml(list(
    from_year = 2012L, to_year = 2010L, river_station = 1234L, min_coverage = 2,
    flow_file = "gone.csv", rain_gauges = list(list(id = 55L, height = 3)),
    rating_limbs = list(list(from = 0, to = 1)), flow_thresholds = 5),
    file.path(folder, "inception.yml"))
  said <- tryCatch(run(folder), error = conditionMessage)
  for (part in c("from_year", "river_station must be in quotes", "min_coverage", "gone.csv",
                 "does not know: height", "needs an id, in quotes", "rating_limbs needs",
                 "flow_thresholds must be names")) {
    expect_match(said, part, fixed = TRUE)
  }
  writeLines(c("from_year: 2010", "to_year: 2010"), file.path(folder, "inception.yml"))
  expect_error(run(folder), "give a river_station")
})

test_that("a finished period is downloaded once, and a failed chunk is not kept", {
  calls <- 0
  ok <- TRUE
  testthat::local_mocked_bindings(
    download_hydrology = function(parameters, from_date, to_date, ...) {
      calls <<- calls + 1
      expect_identical(as.character(c(from_date, to_date)), c("2010-10-01", "2011-10-02"))
      r <- data.frame(dateTime = hours, value = 0.5, quality = "Good", measure_notation = "m")
      list(flow = reach.utils::hydro_series(r, "flow"), summary = data.frame(ok = ok))
    }, .package = "reach.io")
  period <- .inception_period(2010, 2010)
  cache <- withr::local_tempdir()
  ok <- FALSE
  first <- .inception_download("0123", "flow", period, cache)
  expect_length(list.files(cache), 0)
  ok <- TRUE
  .inception_download("0123", "flow", period, cache)
  again <- .inception_download("0123", "flow", period, cache)
  expect_equal(calls, 2)
  expect_equal(again$time, first$time)
  expect_equal(again$value, first$value)
})

test_that("the largest events are listed and the record around each asked for", {
  folder <- make_catchment(list(river_station = "0123", performance_file = "events.csv",
                                performance_events = 2L, event_hours = 24))
  data.table::fwrite(data.frame(
    WISKI = "0123", Location = "Test", Type = "Flow", EventID = c(3, 1, 2),   # its rank
    Datetime_obs = c("2011-01-01 12:00:00", "2011-02-01 12:00:00", "2011-03-01 12:00:00"),
    Obs = c(5, 9, 7)), file.path(folder, "data", "events.csv"))
  asked <- NULL
  testthat::local_mocked_bindings(
    download_event_data = function(events, hours, out_dir) {
      asked <<- list(events$value, hours, basename(out_dir))
      warning("one came to nothing")
      structure(list(), files = "one.csv")
    }, .package = "reach.io")
  x <- run(folder)
  expect_equal(x$events$value, c(9, 7))
  expect_equal(asked, list(c(9, 7), 24, "events"))
  expect_match(paste(readLines(x$report, warn = FALSE), collapse = ""),
               "record around 1 of the 2 largest events.*one came to nothing")
})

test_that("a later rating that will not read is flagged", {
  limbs <- data.frame(station_id = "1", rating_id = c("1", "2"), rating_key = c("k1", "k2"),
                      start_date = as.Date(c("2000-01-01", "2015-01-01")), lower_level = 0,
                      upper_level = c(2, 2), C = c(1, NA), a = 0, n = 1)
  testthat::local_mocked_bindings(read_operational_ratings = function(...) {
    data.table::as.data.table(limbs)
  }, .package = "reach.rate")
  got <- .inception_rating(list(ratings_file = "x"))
  expect_match(got$from, "rating 1, in force from 01 January 2000")
  expect_match(got$unused, "rating 2, a limb has a missing level")
  # An older one is no matter.
  limbs$start_date <- rev(limbs$start_date)
  expect_null(.inception_rating(list(ratings_file = "x"))$unused)
})

test_that("new_catchment() writes inception.yml, keeps it, and its practice data run", {
  folder <- file.path(withr::local_tempdir(), "Practice")
  suppressMessages(new_catchment(folder, practice = TRUE))
  file <- file.path(folder, "inception.yml")
  expect_true(file.exists(file))
  expect_silent(x <- run(folder))
  # The blocked funnel is found; the three-hour clock error is for compare_rain().
  expect_length(x$flags, 1)
  # Blocked from 1 October to 31 December, with some dry days either side.
  expect_match(x$flags, "Church Green recorded no rain from .+ September 2011 to .+ January 2012")
  expect_equal(sum(as.numeric(x$weights)), 1)
  writeLines("from_year: 1999", file)
  expect_message(new_catchment(folder, practice = TRUE), "Kept as they were.*inception.yml")
  expect_identical(readLines(file), "from_year: 1999")
})
