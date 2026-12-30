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
# `gauge` adds to the river gauge.
# A river that never moves is a stuck gauge to the checks, so this one rises by 20 mm over the year.
moving <- function(x) x + seq(0, 0.02, length.out = 8760)
make_catchment <- function(settings = list(), gauge = list(), a = 0.1, b = 0.2, level = moving(0.5),
                           flow = level, env = parent.frame()) {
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
    from_year = 2010L, to_year = 2010L,
    river_gauges = list(utils::modifyList(
      list(id = "0123", name = "Bridge", flow_file = "flow.csv", level_file = "level.csv"), gauge)),
    rain_gauges = list(
      list(id = "0A", name = "A", file = "a.csv", x = 2000, y = 5000, saar = 800, elevation = 100),
      list(id = "0B", name = "B", file = "b.csv", x = 6000, y = 5000, saar = 1250,
           elevation = 300)),
    boundary_file = "boundary.csv")
  basic[names(settings)] <- settings
  yaml::write_yaml(basic, file.path(folder, "inception.yml"))
  folder
}

run <- function(folder) suppressMessages(inception_report(folder))

test_that("a full set of files gives the answers worked by hand", {
  # The curve is a straight line from 0 to 400 m, so heights halfway between the gauges split
  # the catchment in two.
  folder <- make_catchment(list(
    catchment_saar = 1000, hypsometric_file = "heights.csv"),
    gauge = list(rating_limbs = list(list(from = 0, to = 2, C = 1, a = 0, n = 1)),
                 thresholds = list(list(name = "QMED", flow = 0.6))))
  data.table::fwrite(data.frame(elevation = seq(0, 400, 10), area_fraction = seq(1, 0, -0.025)),
                     file.path(folder, "data", "heights.csv"))
  x <- run(folder)

  expect_s3_class(x, "flode_inception")
  expect_equal(x$coverage$station, c("Bridge", "Bridge", "A", "B"))
  expect_equal(x$coverage$readings_pct, rep(100, 4))
  expect_equal(x$annual_rain$average_mm, c(876, 1752))         # 8760 hours
  expect_equal(x$annual_rain$ratio, c(876 / 800, 1752 / 1250))
  expect_equal(as.numeric(x$weights), c(0.4, 0.6), tolerance = 1e-6)
  # 0.4 x 0.1 x 1000/800 + 0.6 x 0.2 x 1000/1250
  expect_equal(range(x$catchment_rain$rain_mm), c(0.146, 0.146), tolerance = 1e-6)
  # Q = h, and the flow is the level.
  expect_equal(x$comparison$Bridge$summary$largest_difference, c(0, 0))
  expect_length(x$flags, 0)
  # Rain that never varies has no floods to set the gauges against, and no response to find. One
  # year of flow gives no QMED.
  expect_named(x$left_out, c("Bridge against the rain gauges", "Bridge recessions",
                             "Bridge flood frequency", "Bridge water balance"))
  expect_null(x$draft)

  weights <- data.table::fread(file.path(folder, "inception", "tables", "gauge_weights.csv"))
  expect_equal(weights$weight_by_elevation, c(0.5, 0.5), tolerance = 0.03)
  rain <- readLines(file.path(folder, "inception", "pdm", "rainfall.csv"))
  expect_length(rain, 8761)
  html <- paste(readLines(x$report, warn = FALSE), collapse = "")
  for (part in c("River gauges", "Rain gauges", "Double mass", "Gauge weights",
                 "Hypsometric|heights", "Rating review", "Files for PDM for PCs")) {
    expect_match(html, part)
  }
  # The sections a person writes are there as prompts, without the tables to fill in.
  expect_match(html, "To write: Say why this catchment was chosen")
  expect_false(grepl("Area flooded", html))
  expect_output(print(x), "Test_Brook.*Nothing was flagged.*Report: ")
})

test_that("an hourly gauge that never moves is flagged as stuck", {
  x <- run(make_catchment(level = 0.5))
  expect_identical(x$flags, "Bridge: 100% of its flow is marked as doubtful.")
  expect_true("Stuck on one value for two days" %in% x$marked$found)
})

test_that("what is wrong with the data is flagged, and nothing stops", {
  level <- rep(0.5, 8760)
  level[1:876] <- 2.5                       # a tenth is above the rating
  level <- moving(level)
  flow <- level
  flow[4381:8760] <- NA                     # half the year
  a <- rep(0.1, 8760)
  a[24 * 100 + 1:720] <- 0                  # 30 days dry, while B has 24 x 0.2 x 30 = 144 mm
  b <- rep(0.2, 8760)
  b[c(5, 9)] <- -1
  folder <- make_catchment(gauge = list(rating_limbs = list(
    list(from = 0, to = 1, C = 1, a = 0, n = 1),
    list(from = 1, to = 2, C = 1.1, a = 0, n = 1))), a = a, b = b, level = level, flow = flow)
  x <- run(folder)
  has <- function(text) expect_true(any(grepl(text, x$flags, fixed = TRUE)), info = text)
  has("Bridge flow has 50.0% of its readings.")
  has("B has 2 rain readings below zero, taken as missing.")
  has("A recorded no rain from 9 January 2011 to 7 February 2011")
  has("while the others averaged 144 mm.")
  has("Bridge: the rating's limbs do not meet at 1 m: the flow steps by +0.1 m3/s (+10.0%).")
  has("Bridge: 10.00% of levels are outside the rating.")
  expect_length(x$flags, 5)
  expect_output(print(x), "To look into")
  # Where B is missing A has all the weight.
  expect_equal(x$catchment_rain$rain_mm[5], 0.1)
})

test_that("a dry gauge is flagged at 50 mm, not below, and not across a missing day", {
  day <- as.Date("2020-01-01") + 0:9
  flags <- function(a, b) .inception_dry_runs(list(day = day, rain = cbind(A = a, B = b)))$gauge
  expect_length(flags(rep(0, 10), rep(5, 10)), 1)              # 50 mm
  expect_length(flags(rep(0, 10), rep(4.9, 10)), 0)
  expect_length(flags(c(rep(0, 5), NA, rep(0, 4)), rep(9, 10)), 0)   # 45 and 36 mm
  expect_length(flags(rep(1, 10), rep(0, 10)), 0)              # B missed 10 mm
  expect_null(.inception_dry_runs(list(day = day, rain = cbind(A = rep(0, 10)))))
})

test_that("sections with nothing to work on are left out, with why", {
  folder <- make_catchment()
  local_mocked_bindings(.inception_stations = function(ids) NULL)
  local_mocked_bindings(.inception_download = function(...) stop("none there", call. = FALSE))
  yaml::write_yaml(list(from_year = 2010L, to_year = 2010L,
                        river_gauges = list(list(id = "0123", flow_file = "flow.csv"))),
                   file.path(folder, "inception.yml"))
  x <- run(folder)
  expect_identical(x$left_out, c(
    "0123 level" = "none there",
    "Rain" = "no rain_gauges in inception.yml", "0123 behaviour" = "no rain",
    "0123 flood frequency" = "1 full water year of flow, and it takes 4",
    "0123 water balance" = "no rain", "0123 draft approach" = "no rain", "0123 rating" = "no ratings_file or rating_limbs",
    "0123 rating in the record" = "it needs both flow and level"))
  expect_null(x$weights)
  expect_null(x$catchment_rain)
  expect_false(file.exists(file.path(folder, "inception", "pdm", "rainfall.csv")))
  # No rain gauge that can be read, and only one that can.
  gauge <- function(id, file) list(id = id, name = id, file = file, x = 2000, y = 5000)
  local({
    local_mocked_bindings(.inception_download = function(...) stop("none there", call. = FALSE))
    one <- run(make_catchment(list(rain_gauges = list(gauge("0A", "a.csv"), list(id = "0B")))))
    expect_identical(one$records$level, c("alone", "none", "gone"))
    none <- run(make_catchment(list(rain_gauges = list(list(id = "0A"), list(id = "0B")))))
    expect_identical(none$records$level, c("none", "gone", "gone"))
    expect_identical(none$records$why[2], "None there")
  })
  # Rain without a boundary is a plain average.
  x <- run(make_catchment(list(boundary_file = NULL)))
  expect_equal(x$catchment_rain$rain_mm[1], 0.15)
  expect_true("Thiessen weights" %in% names(x$left_out))
})

test_that("inception.yml's problems are all named at once", {
  folder <- make_catchment()
  expect_error(run(withr::local_tempdir()), "There is no inception.yml")
  yaml::write_yaml(list(
    from_year = 2012L, to_year = 2010L, min_coverage = 2,
    rain_gauges = list(list(id = 55L, height = 3)), word_template = "none.docx",
    match_hours = 0,
    models = list(list(type = "PDM"), list(name = "M", flow_file = "a.csv", score_from = "May"),
                  list(name = "M", gauge = "77", colour = "red")),
    river_gauges = list(
      1234L,
      list(id = "1", name = "Same", flow_file = "gone.csv", weir = "yes", datum = "high",
           photo = "a.csv", wiski_limbs = list(list(C = 1))),
      list(id = "1", name = "Same", rating_limbs = list(list(from = 0, to = 1)),
           thresholds = list(list(name = "Both", flow = 1, level = 2))))),
    file.path(folder, "inception.yml"))
  said <- tryCatch(run(folder), error = conditionMessage)
  for (part in c("from_year", "each of river_gauges needs an id, in quotes", "min_coverage",
                 "river gauge 1: flow_file: there is no file at", "does not know: weir",
                 "datum must be a number", "photo must be a PNG", "none.docx",
                 "does not know: height", "each of rain_gauges needs an id", "rating_limbs needs",
                 "wiski_limbs needs",
                 "match_hours must be above 0", "each of models needs a name",
                 "model M: give the gauge", "score_from must be a date", "does not know: colour",
                 "gauge 77 is not one of river_gauges", "models have the same name",
                 "each of thresholds needs a name and either", "river_gauges have the same id",
                 "river_gauges have the same name")) {
    expect_match(said, part, fixed = TRUE)
  }
  writeLines(c("from_year: 2010", "to_year: 2010"), file.path(folder, "inception.yml"))
  expect_error(run(folder), "give some river_gauges or rain_gauges")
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

test_that("the WISKI rating and the gaugings are set against the rating in use", {
  # Level runs from 0.5 to 1.5 m. In use Q = h; in WISKI Q = 1.1 h, but only up to 1.2 m.
  folder <- make_catchment(gauge = list(
    rating_limbs = list(list(from = 0, to = 1, C = 1, a = 0, n = 1),
                        list(from = 1, to = 999, C = 1, a = 0, n = 1)),
    wiski_limbs = list(list(from = 0, to = 1.2, C = 1.1, a = 0, n = 1)),
    thresholds = list(list(name = "Warning", level = 1), list(name = "QMED", flow = 1.3)),
    gaugings_file = "gaugings.csv"), level = seq(0.5, 1.5, length.out = 8760))
  gaugings <- data.frame(
    `Station number` = c("0123", "0123", "0123", "0123", "9999", "0123"),
    Date = "01/02/2009", Time = "12:00:00", Stage = c(0.5, 0.6, 0.8, 1.1, 0.7, 0.9),
    Flow = c(0.55, 0.66, 0.88, 1.1, 7, NA), check.names = FALSE)
  data.table::fwrite(gaugings, file.path(folder, "data", "gaugings.csv"))
  x <- run(folder)
  d <- x$rating_differences
  expect_identical(d$at, c("Warning", "Highest recorded"))
  expect_equal(d$in_use_cms, c(1, 1.5))
  expect_equal(d$wiski_cms, c(1.1, NA))
  expect_equal(d$difference_pct, c(10, NA))
  # Three gaugings sit 10% above limb 1 in use, and on WISKI's; the one on limb 2 is on it. The
  # other station's and the one with no flow are not used.
  expect_identical(x$gauged$rating, c("In use", "In use", "WISKI"))
  expect_equal(x$gauged$gaugings, c(3, 1, 4))
  expect_equal(x$gauged$middle_difference_pct, c(10, 0, 0))
  expect_equal(x$gauged$highest_gauged_m, c(0.8, 1.1, 1.1))
  expect_identical(x$flags, c(
    "Bridge: at 1 m (warning) the WISKI rating gives 10% more flow than the one in use.",
    paste("Bridge: the 3 gaugings on limb 1 of the in-use rating are 10% above it, taking the",
          "middle one."),
    # Flow is the level, which climbs evenly: (1.5^2 - 1.1^2) / (1.5^2 - 0.5^2).
    "Bridge: 52% of its flow came at levels above the highest gauging."))
  expect_match(paste(readLines(x$report, warn = FALSE), collapse = ""),
               "4 gaugings. The highest is at 1.1 m; the level has reached 1.5 m. 1 more in")
  # An export of other stations is left out, with why, and the rest still runs.
  gaugings[["Station number"]] <- c("1", "2")
  data.table::fwrite(gaugings, file.path(folder, "data", "gaugings.csv"))
  x <- run(folder)
  expect_match(x$left_out[["Bridge spot gaugings"]], "more than one station")
  expect_null(x$gauged)
})

test_that("a WISKI rating alone is reviewed", {
  x <- run(make_catchment(gauge = list(
    wiski_limbs = list(list(from = 0, to = 2, C = 1, a = 0, n = 1)))))
  expect_equal(x$comparison$Bridge$summary$largest_difference, c(0, 0))
  expect_identical(x$left_out[["Bridge rating"]], "no ratings_file or rating_limbs")
  expect_null(x$rating_differences)
})

test_that("each river gauge has the weights and rain of its own catchment", {
  # The rain gauges' polygons meet at x = 4 km. Upper's catchment runs from 0 to 5 km, so it is
  # 0.8 A and 0.2 B, and Lower's from 4 to 10 km, all B. Mid has none.
  folder <- make_catchment()
  square <- function(from, to, name) {
    data.table::fwrite(data.frame(x = c(from, to, to, from, from) * 1000,
                                  y = c(0, 0, 10, 10, 0) * 1000), file.path(folder, "data", name))
  }
  square(0, 5, "upper.csv")
  square(4, 10, "lower.csv")
  # The descriptors have the SAAR, and an AREA 20% under the boundary's 50 km2.
  writeLines(c("AREA,40", "SAAR,1000"), file.path(folder, "data", "upper_feh.csv"))
  s <- yaml::read_yaml(file.path(folder, "inception.yml"))
  gauge <- function(id, name, ...) {
    list(id = id, name = name, flow_file = "flow.csv", level_file = "level.csv", ...)
  }
  s$river_gauges <- list(
    gauge("U", "Upper", boundary_file = "upper.csv", descriptors_file = "upper_feh.csv"),
    gauge("L", "Lower", boundary_file = "lower.csv"), gauge("M", "Mid"))
  yaml::write_yaml(s, file.path(folder, "inception.yml"))
  x <- run(folder)

  w <- x$river_weights
  expect_identical(w$station, rep(c("Upper", "Lower"), each = 2))
  expect_equal(w$weight, c(0.8, 0.2, 0, 1), tolerance = 1e-6)
  # Upper: 1000/800 and 1000/1250. Lower has no SAAR.
  expect_equal(w$factor, c(1.25, 0.8, 1, 1))
  expect_named(x$river_rain, c("Upper", "Lower"))
  # 0.8 x 0.1 x 1.25 + 0.2 x 0.2 x 0.8, and all of B.
  expect_equal(range(x$river_rain$Upper$rain_mm), c(0.132, 0.132), tolerance = 1e-6)
  expect_equal(range(x$river_rain$Lower$rain_mm), c(0.2, 0.2), tolerance = 1e-6)
  # The whole catchment's is as it was.
  expect_equal(x$catchment_rain$rain_mm[1], 0.16, tolerance = 1e-6)

  pdm <- function(name) file.path(folder, "inception", "pdm", name)
  expect_equal(data.table::fread(pdm("rainfall_U.csv"))$rainfall[1], 0.132, tolerance = 1e-6)
  expect_true(file.exists(pdm("rainfall_L.csv")))
  expect_false(file.exists(pdm("rainfall_M.csv")))
  expect_match(x$left_out[["Mid own rain"]], "only the whole catchment's rain")
  expect_match(x$left_out[["Lower SAAR adjustment"]], "catchment_saar")
  expect_identical(x$flags, paste("Upper: its boundary encloses 50.0 km2, but its descriptors give",
                                  "an AREA of 40.0 km2."))
  html <- paste(readLines(x$report, warn = FALSE), collapse = "")
  expect_match(html, "Thiessen weights over each river gauge")
})

# Average annual rain by 1 km squares, the same all the way up. A's box, 1.5 to 2.5 km, is 800 and its
# area, 0 to 4 km, averages 1000. B's box is 1000 and its area, 4 to 10 km, averages 1300.
put_saar <- function(folder, name, column = "1991to2020") {
  by_x <- c(1200, 800, 800, 1200, 1000, 1000, 1000, 1600, 1600, 1600)
  at <- expand.grid(x = 1:10, y = 1:10)
  grid <- data.frame(x = at$x * 1000 - 500, y = at$y * 1000 - 500)
  grid[[column]] <- by_x[at$x]
  sf::st_write(sf::st_as_sf(grid, coords = c("x", "y"), crs = 27700),
               file.path(folder, "data", name), quiet = TRUE)
}

test_that("weights are adjusted by a grid of average annual rain", {
  folder <- make_catchment(list(saar_file = "saar.shp"))
  put_saar(folder, "saar.shp")
  data.table::fwrite(data.frame(x = c(0, 5, 5, 0) * 1000, y = c(0, 0, 10, 10) * 1000),
                     file.path(folder, "data", "upper.csv"))
  s <- yaml::read_yaml(file.path(folder, "inception.yml"))
  s$river_gauges[[1]]$boundary_file <- "upper.csv"
  yaml::write_yaml(s, file.path(folder, "inception.yml"))
  x <- run(folder)
  # 1000/800 and 1300/1000, not the 800 and 1250 typed in for the gauges.
  expect_equal(as.numeric(x$weights@factors), c(1.25, 1.3), tolerance = 1e-6)
  expect_equal(x$annual_rain$saar_mm, c(800, 1000), tolerance = 1e-6)
  # 0.4 x 0.1 x 1.25 + 0.6 x 0.2 x 1.3
  expect_equal(range(x$catchment_rain$rain_mm), c(0.206, 0.206), tolerance = 1e-6)
  # The rainfac is 0.4 x 1.25 + 0.6 x 1.3 = 1.28, and the SAAR 0.4 x 1000 + 0.6 x 1300 = 1180.
  w <- data.table::fread(file.path(folder, "inception", "tables", "gauge_weights.csv"))
  expect_equal(w$pdm_weight, c(0.5, 0.78) / 1.28, tolerance = 1e-6)
  html <- paste(readLines(x$report, warn = FALSE), collapse = "")
  expect_match(html, "SAAR is 1180 mm. The rainfac that goes with the PDM weights is 1.280")
  # Upper is 0.8 A and 0.2 B, whose part of it, 4 to 5 km, is 1000.
  expect_equal(x$river_weights$factor, c(1.25, 1), tolerance = 1e-6)
  expect_equal(x$river_weights$rainfac, c(1.2, 1.2), tolerance = 1e-6)
  expect_equal(x$river_rain$Bridge$rain_mm[1], 0.8 * 0.1 * 1.25 + 0.2 * 0.2, tolerance = 1e-6)
})

test_that("the grid can be the Met Office's NetCDF", {
  skip_if_not_installed("ncdf4")
  folder <- make_catchment(list(saar_file = "saar.nc"))
  east <- ncdf4::ncdim_def("projection_x_coordinate", "m", (1:10) * 1000 - 500)
  north <- ncdf4::ncdim_def("projection_y_coordinate", "m", (1:10) * 1000 - 500)
  rain <- ncdf4::ncvar_def("rainfall", "mm", list(east, north), -999)
  nc <- ncdf4::nc_create(file.path(folder, "data", "saar.nc"), rain)
  ncdf4::ncvar_put(nc, rain, rep(c(1200, 800, 800, 1200, 1000, 1000, 1000, 1600, 1600, 1600), 10))
  ncdf4::nc_close(nc)
  # As from the shapefile above.
  expect_equal(as.numeric(run(folder)$weights@factors), c(1.25, 1.3), tolerance = 1e-6)
})

test_that("a grid of average annual rain that will not do is refused or reported", {
  folder <- make_catchment(list(saar_file = "saar.gpkg"))
  put_saar(folder, "saar.gpkg", "1961to1990")
  expect_error(run(folder), "no column 1991to2020 or saar, for HadUK_1991_2020")
  folder <- make_catchment(list(saar_file = "saar.gpkg", saar_dataset = "HadUK"))
  put_saar(folder, "saar.gpkg")
  expect_error(run(folder), "saar_dataset must be one of")
  # A gauge off the grid has no SAAR, so the weights are left as they are, and it says so.
  folder <- make_catchment(list(saar_file = "saar.gpkg"))
  put_saar(folder, "saar.gpkg")
  s <- yaml::read_yaml(file.path(folder, "inception.yml"))
  s$rain_gauges[[1]]$x <- -2000
  yaml::write_yaml(s, file.path(folder, "inception.yml"))
  x <- run(folder)
  expect_match(x$left_out[["SAAR adjustment"]], "No SAAR value above 0 in gauge_saar for: A")
  expect_length(x$weights@factors, 0)
})

test_that("one river gauge's boundary serves for the whole catchment", {
  folder <- make_catchment(list(boundary_file = NULL),
                           gauge = list(boundary_file = "boundary.csv", catchment_saar = 1000))
  x <- run(folder)
  expect_equal(as.numeric(x$weights), c(0.4, 0.6), tolerance = 1e-6)
  expect_equal(x$catchment_rain$rain_mm[1], 0.146, tolerance = 1e-6)
  expect_null(x$river_rain)
  expect_false(file.exists(file.path(folder, "inception", "pdm", "rainfall_0123.csv")))
  # One that cannot be read is left out, with why.
  writeLines("a,b", file.path(folder, "data", "boundary.csv"))
  x <- run(folder)
  expect_true("Bridge own rain" %in% names(x$left_out))
  expect_equal(x$catchment_rain$rain_mm[1], 0.15)
})

test_that("a model is scored against its gauge, and one without a file is described", {
  # One peak of 11 at step 5000 over a flow of 1. The model holds 2 and peaks at 9, 3 hours later.
  flow <- rep(1, 8760)
  flow[4999:5001] <- c(6, 11, 6)
  sim <- rep(2, 8760)
  sim[5002:5004] <- c(5, 9, 5)
  models <- list(
    list(name = "BRIDGE_PDM", type = "PDM", gauge = "0123", flow_file = "sim.csv",
         description = "Calibrated in 2015 to the ten largest events.", score_from = "2010-11-01"),
    list(name = "BRIDGE_FMP", type = "FMP"))
  folder <- make_catchment(list(models = models, performance_events = 1, volume_hours = 6),
                           flow = flow)
  data.table::fwrite(data.frame(time = format(hours, "%Y-%m-%d %H:%M:%S"), value = sim),
                     file.path(folder, "data", "sim.csv"))
  x <- run(folder)
  p <- x$model_peaks
  expect_equal(c(p$obs, p$sim, p$error), c(11, 9, -2))
  expect_equal(p$timing_h, 3)
  # 13 steps: observed 10 + 23 = 33, simulated 2 x 10 + 19 = 39.
  expect_equal(p$volume_error_pct, 100 * 6 / 33)
  fit <- x$model_scores
  expect_equal(nrow(fit), 1)
  expect_identical(c(fit$from, fit$to), c("2010-11-01", "2011-10-01"))
  # The first 735 hours, to the end of October, are not scored: from 09:00 on the 1st, 15 hours
  # and 30 days.
  expect_equal(fit$steps, 8760 - 735)
  # Observed: 8022 steps at 1 and 23. Simulated: 8022 at 2 and 19.
  expect_equal(fit$bias_pct, 100 * (8022 * 2 + 19 - 8022 - 23) / (8022 + 23))
  expect_identical(x$left_out[["BRIDGE_FMP scores"]],
                   "no flow_file or level_file of what it simulated")
  html <- paste(readLines(x$report, warn = FALSE), collapse = "")
  expect_match(html, "Calibrated in 2015 to the ten largest events")
  expect_match(html, "To write: Say what the model covers")
})

test_that("a model's peaks are graded, and a period left out is not", {
  # Peaks of 11 and 21 over a flow of 1. The model is right on the first. On the second it is
  # 5 hours late and 10 low, 48%.
  flow <- sim <- rep(1, 8760)
  flow[2999:3001] <- sim[2999:3001] <- c(6, 11, 6)
  flow[5999:6001] <- c(10, 21, 10)
  sim[6004:6006] <- c(5, 11, 5)
  model <- list(name = "BRIDGE_PDM", gauge = "0123", flow_file = "sim.csv")
  with_model <- function(...) {
    folder <- make_catchment(list(models = list(c(model, list(...))), performance_events = 2,
                                  volume_hours = 6), flow = flow)
    data.table::fwrite(data.frame(time = format(hours, "%Y-%m-%d %H:%M:%S"), value = sim),
                       file.path(folder, "data", "sim.csv"))
    x <- run(folder)
    x$html <- paste(readLines(x$report, warn = FALSE), collapse = " ")
    x
  }
  x <- with_model()
  expect_identical(as.character(x$model_peaks$peak_grade), c("Very Low", "Very High"))
  expect_identical(as.character(x$model_peaks$timing_grade), c("Very Low", "Very High"))
  expect_identical(x$model_grades$measure, c("peak flow", "timing", "volume"))
  expect_equal(x$model_grades$moderate_or_better_pct, c(50, 50, 50))
  expect_match(x$html, "every 60 minutes")
  expect_match(x$flags, "BRIDGE_PDM is short of .*50% of 2 peaks .* for peak flow", all = FALSE)
  # The second flood is at step 6000: 5999 hours after 09:00 on 1 October, 8 June.
  x <- with_model(exclude = list(list(from = "2011-06-01", to = "2011-06-30", reason = "bad data")))
  expect_identical(x$model_peaks$excluded, c("bad data", NA))
  expect_equal(x$model_grades$moderate_or_better_pct, c(100, 100, 100))
  expect_false(any(grepl("short of", x$flags)))
  expect_equal(x$model_scores$NSE, 1)
  expect_error(with_model(exclude = list(list(from = "2011-06-01", to = "2011-06-30"))),
               "exclude needs from, to and reason")
})

test_that("a model's threshold crossings are graded, and only in its own record", {
  # Both rise from 1 to 11 in an hour, so are at 6 half way. The model is right on the first flood
  # and 2 hours late on the second, and has one of its own.
  flow <- sim <- rep(1, 8760)
  for (k in c(2000, 5000)) flow[k + 0:2] <- 11
  for (k in c(2000, 5002, 7000)) sim[k + 0:2] <- 11
  level <- rep(0.5, 8760)
  thresholds <- list(list(name = "Warning", flow = 6), list(name = "Alert", level = 0.9))
  go <- function(thresholds) {
    folder <- make_catchment(list(models = list(list(name = "BRIDGE_PDM", gauge = "0123",
                                                     flow_file = "sim.csv"))),
                             gauge = list(thresholds = thresholds), flow = flow, level = level)
    data.table::fwrite(data.frame(time = format(hours, "%Y-%m-%d %H:%M:%S"), value = sim),
                       file.path(folder, "data", "sim.csv"))
    run(folder)
  }
  x <- go(thresholds)
  expect_identical(x$model_crossings$threshold, rep("Warning", 3))
  expect_equal(x$model_crossings$timing_h, c(0, 2, NA))
  expect_identical(as.character(x$model_crossings$timing_grade), c("Very High", "Very Low", NA))
  expect_equal(x$model_crossing_grades$moderate_or_better_pct, 50)
  expect_identical(x$model_crossing_grades$false_alarms, 1L)
  expect_match(x$flags, "crosses thresholds: 50% of 2 at Warning Moderate or better, against 80%",
               all = FALSE)
  # A threshold in the other record is no use to this model.
  x <- go(thresholds[2])
  expect_null(x$model_crossings)
  expect_false(any(grepl("crosses thresholds", x$flags)))
})

test_that("a project's own performance standards are used and named", {
  expect_identical(.inception_standards(NULL)$standards$changed, character(0))
  own <- .inception_standards(list(share_pct = 70, level_mm = list(50, 100, 150, 200)))
  expect_identical(own$standards$changed, c("level_mm", "share_pct"))
  expect_match(.inception_standards(list(flow = 1))$problem, "takes only")
  expect_match(.inception_standards(list(flow_pct = 10))$problem, "four increasing")
})

test_that("a level model has no percentages, and one out of time is left out", {
  level <- 0.5 + sin(seq_len(8760) / 50) / 10
  models <- list(list(name = "L", gauge = "0123", level_file = "level.csv"),
                 list(name = "OLD", gauge = "0123", level_file = "level.csv",
                      score_from = "2015-01-01"))
  x <- run(make_catchment(list(models = models), level = level))
  expect_equal(x$model_scores$NSE, 1)
  expect_true(is.na(x$model_scores$bias_pct))
  expect_true(all(is.na(x$model_peaks$volume_error_pct)))
  expect_match(x$left_out[["OLD scores"]], "no time in common")
})

test_that("HYRAD rain is compared on the days both have", {
  # The gauges' weighted rain is 0.4 x 0.1 + 0.6 x 0.2 = 0.16 mm an hour. The radar has 0.12,
  # which is 25% less, and lacks one hour of the second day.
  radar <- function(value, keep = TRUE, unit = "rainfall(mm)") {
    c("Made up", paste0("Year,Month,Day,Minutes,Date,Time,", unit),
      paste0(format(hours, "%Y,%m,%d,0,%d/%m/%Y,%H:%M,"), value)[keep])
  }
  folder <- make_catchment(list(radar_file = "radar.csv"))
  file <- file.path(folder, "data", "radar.csv")
  writeLines(radar(0.12, -30), file)
  x <- run(folder)
  expect_equal(x$radar$days, c(364, 364))
  expect_equal(x$radar$gauges_mm, rep(364 * 24 * 0.16, 2), tolerance = 1e-6)
  expect_equal(x$radar$radar_mm, rep(364 * 24 * 0.12, 2))
  expect_identical(x$flags, "The radar has 25% less rain than the weighted gauges.")
  writeLines(radar(2, unit = "evaporation(mmpday)"), file)
  expect_match(run(folder)$left_out[["Radar rain"]], "evaporation, not rain")
})

test_that("each river gauge's radar is set against the rain of its own catchment", {
  # A's polygon is west of 4 km and B's east of it. So Upper, 0 to 4 km, has A's 0.1 mm an hour and
  # Lower, 4 to 10 km, has B's 0.2. One export holds both: 0.13 over Upper, which is 30% more, and
  # 0.18 over Lower, 10% less.
  radar <- function(id, value) paste0(id, format(hours, ",%Y,%m,%d,0,%d/%m/%Y,%H:%M,"), value)
  heading <- "ID,Year,Month,Day,Minutes,Date,Time,rainfall(mm)"
  square <- function(folder, from, to, name) {
    data.table::fwrite(data.frame(x = c(from, to, to, from) * 1000, y = c(0, 0, 10, 10) * 1000),
                       file.path(folder, "data", name))
  }
  gauge <- function(id, name, ...) {
    list(id = id, name = name, flow_file = "flow.csv", level_file = "level.csv", ...)
  }
  rivers <- list(gauge("U", "Upper", boundary_file = "upper.csv", radar_id = "01"),
                 gauge("L", "Lower", boundary_file = "lower.csv", radar_file = "lower_radar.csv"),
                 gauge("M", "Mid", radar_id = "01"))
  folder <- make_catchment(list(radar_file = "radar.csv", radar_id = "02", river_gauges = rivers))
  square(folder, 0, 4, "upper.csv")
  square(folder, 4, 10, "lower.csv")
  # 02 is the whole, at the 0.16 the gauges give it.
  writeLines(c("Made up", heading, radar("01", 0.13), radar("02", 0.16)),
             file.path(folder, "data", "radar.csv"))
  writeLines(c(heading, radar("03", 0.18)), file.path(folder, "data", "lower_radar.csv"))
  x <- run(folder)
  expect_equal(x$radar$difference_pct, c(0, 0), tolerance = 1e-6)
  all <- x$river_radar[x$river_radar$water_year == "All", ]
  expect_identical(all$station, c("Upper", "Lower"))
  expect_equal(all$gauges_mm, 365 * 24 * c(0.1, 0.2), tolerance = 1e-6)
  expect_equal(all$difference_pct, c(30, -10), tolerance = 1e-6)
  expect_identical(grep("radar", x$flags, value = TRUE),
                   "Upper: the radar has 30% more rain than the weighted gauges.")
  expect_match(x$left_out[["Mid radar rain"]], "give a boundary_file")

  # An ID with no file to look it up in.
  folder <- make_catchment(list(river_gauges = rivers[1]))
  square(folder, 0, 4, "upper.csv")
  expect_error(run(folder), "radar_id needs a radar_file")
})

test_that("one river gauge's radar serves for the whole catchment", {
  folder <- make_catchment(gauge = list(radar_file = "radar.csv"))
  writeLines(c("Year,Month,Day,Minutes,Date,Time,rainfall(mm)",
               paste0(format(hours, "%Y,%m,%d,0,%d/%m/%Y,%H:%M,"), 0.12)),
             file.path(folder, "data", "radar.csv"))
  x <- run(folder)
  # 0.12 against 0.16, once and not twice.
  expect_equal(x$radar$difference_pct, c(-25, -25), tolerance = 1e-6)
  expect_null(x$river_radar)
  expect_length(grep("radar", x$flags), 1)
})

# A HYRAD export of daily evaporation, 1 October 2010 to 1 October 2011: `value` in mm a day.
evaporation_export <- function(value, id = NULL) {
  days <- as.Date("2010-10-01") + 0:365
  c(paste0(if (length(id)) "ID,", "Year,Month,Day,Minutes,Date,Time,evaporation(mmpday)"),
    paste0(if (length(id)) paste0(id, ","), format(days, "%Y,%m,%d,0,%d/%m/%Y,00:00,"), value))
}

test_that("a day's evaporation starts at HYRAD's time and is spread evenly", {
  # A stuck river, which has no floods or water balance to flag.
  stuck <- "Bridge: 100% of its flow is marked as doubtful."
  folder <- make_catchment(list(evaporation_file = "pe.csv"), level = 0.5)
  file <- file.path(folder, "data", "pe.csv")
  value <- rep(2, 366)
  value[1:2] <- c(0.96, 4.8)
  writeLines(evaporation_export(value), file)
  x <- run(folder)
  got <- x$evaporation_series[["Whole catchment"]]
  # From 09:00 on 1 October, 15 hours at 0.96 / 96 = 0.01 mm a step, then a day at 4.8 / 96 = 0.05
  expect_equal(got$evaporation_mm[c(1, 60, 61, 156, 157)], c(0.01, 0.01, 0.05, 0.05, 2 / 96))
  # 0.6 mm, 4.8 mm, then 363 days and the 9 hours to 09:00 on 1 October at 2 mm a day. The rain
  # is 0.16 mm an hour.
  expect_equal(x$evaporation$evaporation_mm, rep(5.4 + 2 * (363 + 9 / 24), 2))
  expect_equal(x$evaporation$rain_mm, rep(365 * 24 * 0.16, 2), tolerance = 1e-6)
  expect_equal(x$evaporation$days, c(365, 365))
  expect_identical(x$flags, stuck)
  pdm <- data.table::fread(file.path(folder, "inception", "pdm", "evaporation.csv"))
  expect_named(pdm, c("year", "month", "day", "hour", "minute", "second", "evaporation"))
  expect_equal(nrow(pdm), 365 * 96)
  expect_equal(unlist(pdm[61, 1:5], use.names = FALSE), c(2010, 10, 2, 0, 0))
  expect_true(any(grepl("Potential evaporation", readLines(x$report))))

  # A day of -999 is missing: it touches two days from 09:00, and is flagged and left blank.
  value[100] <- -999
  writeLines(evaporation_export(value), file)
  x <- run(folder)
  expect_equal(x$evaporation$days, c(363, 363))
  expect_match(setdiff(x$flags, stuck), "Whole catchment: the evaporation lacks 1 day")
  expect_equal(sum(is.na(x$evaporation_series[[1]]$evaporation_mm)), 96)

  writeLines(sub("evaporation(mmpday)", "rainfall(mm)", evaporation_export(2), fixed = TRUE), file)
  expect_match(run(folder)$left_out[["Whole catchment evaporation"]], "rain, not evaporation")

  # Taken out of the settings, its file goes too.
  settings <- yaml::read_yaml(file.path(folder, "inception.yml"),
                              handlers = list("bool#yes" = identity))
  settings$evaporation_file <- NULL
  yaml::write_yaml(settings, file.path(folder, "inception.yml"))
  x <- run(folder)
  expect_null(x$evaporation)
  expect_false(file.exists(file.path(folder, "inception", "pdm", "evaporation.csv")))
})

test_that("the PDM files are cut to the dates given and filled when asked", {
  # An hourly year. Rain lacks steps 100 to 139 at both gauges, 40 hours. Level lacks step 200, one
  # hour, and flow steps 200 to 203, more than the hour it may join. Evaporation lacks one day of 2.
  a <- rep(0.1, 8760)
  a[100:139] <- NA
  level <- seq_len(8760) / 1000
  flow <- level
  level[200] <- NA
  flow[200:203] <- NA
  pe <- rep(2, 366)
  pe[4] <- -999
  settings <- list(evaporation_file = "pe.csv", pdm_fill = TRUE)
  folder <- make_catchment(settings, a = a, b = a, level = level, flow = flow)
  writeLines(evaporation_export(pe), file.path(folder, "data", "pe.csv"))
  read <- function(folder, name) {
    as.data.frame(data.table::fread(file.path(folder, "inception", "pdm", paste0(name, ".csv"))))
  }
  x <- run(folder)
  expect_equal(read(folder, "rainfall")$rainfall[99:101], c(0.1, 0, 0))
  expect_equal(read(folder, "level_0123")$level[199:201], c(0.199, 0.2, 0.201))
  expect_equal(which(is.na(read(folder, "flow_0123")$flow)), 200:203)
  expect_equal(range(read(folder, "evaporation")$evaporation), rep(2 / 96, 2))
  expect_match(x$flags, "2 days with no rain gauge reading are zero in the PDM file", all = FALSE)
  # Only the files are filled.
  expect_equal(which(is.na(x$catchment_rain$rain_mm)), 100:139)

  # From 09:00 on 2 October, a day after the start, to the end of 3 October: 39 hours.
  folder <- make_catchment(list(pdm_from = "2010-10-02 09:00", pdm_to = "2010-10-03"), level = level)
  x <- run(folder)
  got <- read(folder, "level_0123")
  expect_equal(nrow(got), 39)
  expect_equal(got$level[1], 0.025)
  expect_equal(unlist(got[39, c("day", "hour")], use.names = FALSE), c(3, 23))
  expect_equal(nrow(x$catchment_rain), 8760)

  folder <- make_catchment(list(pdm_from = "2010-10-05", pdm_to = "2010-10-02"))
  expect_error(run(folder), "pdm_from must be before pdm_to")
  folder <- make_catchment(list(pdm_from = "1 October"))
  expect_error(run(folder), "pdm_from must be a date")
  folder <- make_catchment(list(pdm_to = "2012-10-05"))
  expect_error(run(folder), "within from_year to to_year")
})

test_that("a step left out of a file is a blank row in the PDM file", {
  d <- data.frame(dateTime = hours[c(1:3, 5)], value = 1:4)
  got <- .pdm_series(d, "flow", list(pdm_fill = FALSE))
  expect_equal(got$value, c(1, 2, 3, NA, 4))
  expect_equal(got$dateTime, hours[1:5])
})

test_that("the Thiessen areas are written as shapefiles", {
  # A's polygon runs from 0 to 4 km and B's from 4 to 10, over 10 km.
  folder <- make_catchment()
  run(folder)
  shape <- sf::st_read(file.path(folder, "inception", "gis", "thiessen.shp"), quiet = TRUE)
  expect_equal(shape$gauge, c("A", "B"))
  expect_equal(shape$area_km2, c(40, 60))
  expect_equal(shape$weight, c(0.4, 0.6))
})

test_that("a level stuck beside a flow that moves does not stop the report", {
  x <- run(make_catchment(level = 0.5, flow = moving(0.5)))
  expect_true(file.exists(x$report))
  expect_identical(x$marked$found, "Stuck on one value for two days")
  one <- data.frame(stage_m = 0.5, discharge_cms = 2)
  two <- data.frame(stage_m = c(0.4, 0.6), discharge_cms = c(1, 3))
  expect_false(.rating_apart(one, two)$differ)
})

test_that("a series can be a CSV that WISKI exports", {
  folder <- make_catchment()
  writeLines(c("Station Number,0123", rep("Detail,---", 14),
               "Time stamp,Value [m],State of value,Interpolation,Absolute value,Tags,Remarks",
               paste0(format(hours, "%d/%m/%Y %H:%M:%S"), ",0.7,G,101,21.7,,clear, no weed")),
             file.path(folder, "data", "level.csv"))
  run(folder)
  got <- data.table::fread(file.path(folder, "inception", "pdm", "level_0123.csv"))
  expect_equal(range(got$level), c(0.7, 0.7))
  expect_equal(nrow(got), 8760)
})

test_that("each river gauge has its own evaporation, and one gauge's serves for the whole", {
  gauge <- function(id, name, ...) {
    list(id = id, name = name, flow_file = "flow.csv", level_file = "level.csv", ...)
  }
  folder <- make_catchment(list(
    evaporation_file = "pe.csv", evaporation_id = "01",
    river_gauges = list(gauge("U", "Upper", evaporation_id = "02"), gauge("L", "Lower"))))
  file <- file.path(folder, "data", "pe.csv")
  both <- c(evaporation_export(2, "01"), evaporation_export(1, "02")[-1])
  writeLines(both, file)
  x <- run(folder)
  all <- x$evaporation[x$evaporation$water_year == "All", ]
  expect_identical(all$area, c("Whole catchment", "Upper"))
  expect_equal(all$evaporation_mm, c(730, 365))
  # Upper has no boundary, so no rain of its own to set beside it.
  expect_equal(is.na(all$rain_mm), c(FALSE, TRUE))
  expect_true(file.exists(file.path(folder, "inception", "pdm", "evaporation_U.csv")))

  folder <- make_catchment(gauge = list(evaporation_file = "pe.csv", evaporation_id = "02"))
  writeLines(both, file.path(folder, "data", "pe.csv"))
  x <- run(folder)
  expect_equal(x$evaporation$evaporation_mm, c(365, 365))
  expect_identical(unique(x$evaporation$area), "Whole catchment")

  folder <- make_catchment(gauge = list(evaporation_id = "02"))
  expect_error(run(folder), "evaporation_id needs an evaporation_file")
})

test_that("the largest events are listed and the record around each asked for", {
  folder <- make_catchment(list(
    performance_file = "events.csv", performance_events = 2L, event_hours = 24,
    river_gauges = list(
      list(id = "0123", name = "Bridge", flow_file = "flow.csv", level_file = "level.csv"),
      list(id = "0456", name = "Mill", flow_file = "flow.csv", level_file = "level.csv"))))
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
  # Mill has none in the table, so it gets the peaks of its own record.
  expect_equal(x$events$value[x$events$site_id == "0123"], c(9, 7))
  expect_equal(max(x$events$value[x$events$site_id == "0456"]), 0.52)
  expect_identical(x$left_out[["Mill performance events"]], "performance_file has none for it")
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
  gauge <- list(id = "0123", rating_station_id = NA_character_)
  got <- .inception_rating(gauge, "x")
  expect_match(got$from, "rating 1, in force from 01 January 2000")
  expect_match(got$unused, "rating 2, a limb has a missing level")
  # An older one is no matter.
  limbs$start_date <- rev(limbs$start_date)
  expect_null(.inception_rating(gauge, "x")$unused)
  # With several gauges, each has to say which station in the export is its own.
  expect_error(.inception_rating(gauge, "x", only = FALSE), "rating_station_id")
  gauge$rating_station_id <- "2"
  expect_error(.inception_rating(gauge, "x"), "no rating for")
})

test_that("new_catchment() writes inception.yml, keeps it, and its practice data run", {
  folder <- file.path(withr::local_tempdir(), "Practice")
  suppressMessages(new_catchment(folder, practice = TRUE))
  file <- file.path(folder, "inception.yml")
  expect_true(file.exists(file))
  expect_silent(x <- run(folder))
  # The blocked funnel, the three-hour clock error and the model's two hours late are all found.
  expect_length(x$flags, 7)
  expect_match(x$flags[5], "PRACTICE_PDM is short of .*: 0% of 10 peaks .* for timing, against 80%")
  expect_match(x$flags[6], "PRACTICE_PDM is short of .* crosses thresholds: 0% of 6 at Large flood")
  expect_identical(x$flags[7], "Hill Farm's clock is 3 hours late.")
  # Two years give floods to calibrate on, and too few to say how rare they are.
  expect_equal(sum(x$floods$use), 106)
  expect_null(x$annual_floods)
  expect_match(x$left_out[["Practice Bridge flood frequency"]], "2 full water years")
  expect_match(x$left_out[["Practice Bridge QMED from its descriptors"]], "BFIHOST19")
  # Blocked from 1 October to 31 December, with some dry days either side.
  expect_match(x$flags[1], "Church Green recorded no rain from .+ September 2011 to .+ January 2012")
  # The gaugings above 0.8 m are of a rating up to 12% above the one in use, as WISKI's is.
  expect_match(x$flags[2:3], "the WISKI rating gives .+ more flow than the one in use")
  expect_match(x$flags[4], "the 15 gaugings on limb 2 of the in-use rating are .+ above it")
  # The made-up model is 10% low and two hours late; the radar is about 8% low.
  expect_equal(x$model_scores$bias_pct, -10, tolerance = 0.01)
  expect_equal(x$model_scores$middle_timing_hours, 2)
  expect_equal(x$radar$difference_pct[3], -8, tolerance = 0.3)
  expect_equal(sum(as.numeric(x$weights)), 1)
  expect_identical(x$crossings$name, c("Large flood", "Flood alert", "Flood warning"))
  expect_equal(x$descriptors$value[x$descriptors$descriptor == "AREA"], 60)
  writeLines("from_year: 1999", file)
  expect_message(new_catchment(folder, practice = TRUE), "Kept as they were.*inception.yml")
  expect_identical(readLines(file), "from_year: 1999")
})

test_that("gaps, crossings and peaks are those worked by hand", {
  period <- .inception_period(2010, 2010)
  # A record by the hour, from 10 days into the year to its end, with 24 steps missing from step 500
  # and 23 from step 600.
  value <- rep(0.5, 8760)
  value[c(1:240, 500:523, 600:622)] <- NA
  value[c(1000, 1002, 1025)] <- 2                  # 2 and then 23 hours apart: one crossing
  value[1049] <- 1                                 # 24 hours on: another, exactly at the threshold
  value[3000] <- 3
  s <- list(data = data.frame(time = hours, value = value), step = 3600)
  gaps <- .inception_gaps(s, period)
  expect_equal(gaps$days, c(10, 1))
  expect_equal(gaps$from, hours[c(1, 500)])
  expect_equal(gaps$to, hours[c(240, 523)])

  limits <- data.frame(name = c("Warning", "Never", "No record"),
                       record = c("level", "level", "flow"), value = c(1, 9, 1))
  got <- .inception_crossings(limits, list(level = s, flow = list(why = "none")))
  expect_equal(got$crossings, c(3, 0, NA))
  expect_equal(got$hours_above, c(5, 0, NA))
  expect_identical(got$last, c(format(hours[3000], "%Y-%m-%d"), NA, NA))

  # The peak at 1025 is within 5 days of 1000's, so it is the same event.
  peaks <- .inception_peaks(s, 2)
  expect_equal(peaks$value, c(3, 2))
  expect_equal(peaks$time, hours[c(3000, 1000)])
})

test_that("descriptors are read from a .cd3, a web service CSV and a plain list", {
  put <- function(...) {
    file <- withr::local_tempfile(.local_envir = parent.frame())
    writeLines(c(...), file)
    file
  }
  cd3 <- put("[CDS DETAILS]", "NOMINAL AREA,55", "[DESCRIPTORS]", "IHDTM NGR,GB,404000,200200",
             "CENTROID NGR,GB,404100,203700", "DTM AREA,60.5", "FARL,-9999", "RMED-1H,9.8", "[END]")
  got <- .inception_descriptors(cd3)
  expect_equal(c(got[["AREA"]], got[["RMED1H"]]), c(60.5, 9.8))
  expect_false("FARL" %in% names(got))                    # -9999 is the archive's missing
  expect_equal(attr(got, "outlet"), c(404000, 200200))
  expect_equal(attr(got, "centroid"), c(404100, 203700))
  web <- .inception_descriptors(put("VERSION,\"Made up\",1", "CATCHMENT,GB,404000,200200,ST 04 00",
                                    "AREA,60.5", "SAAR,905"))
  expect_equal(as.numeric(web[c("AREA", "SAAR")]), c(60.5, 905))
  expect_equal(attr(web, "outlet"), c(404000, 200200))
  expect_error(.inception_descriptors(put("time,value", "2020-01-01,3")), "no FEH catchment")
  # A value no catchment can have is refused, and the report leaves the descriptors out.
  bad <- put("AREA,60", "BFIHOST19,46")
  expect_error(.inception_descriptors(bad), "BFIHOST19")
  got <- .profile_descriptors(list(name = "Bridge", descriptors_file = bad))
  expect_named(got$left_out, "Bridge descriptors")
})

test_that("what inception.yml leaves out comes from the API, and what it gives stands", {
  stations <- data.frame(id = c("1", "2", "3"), station = c("Weir", "Weir", "Hill"),
                         river = "River Test", easting = c(1, 2, 3), northing = c(4, 5, 6),
                         records = "level")
  attr(stations, "measures") <- data.frame(id = c("1", "1", "3"),
                                           parameter = c("level", "level", "rainfall"),
                                           notation = c("a", "b", "c"))
  asked <- NULL
  local_mocked_bindings(.inception_stations = function(ids) {
    asked <<- ids
    stations
  })
  testthat::local_mocked_bindings(record_span = function(measure_notation) {
    day <- function(x) as.POSIXct(x, tz = "UTC")
    data.frame(measure_notation, first = day(c("2005-01-01", "2001-01-01", "2010-01-01")),
               last = day(c("2020-01-01", "2006-01-01", "2021-01-01")))
  }, .package = "reach.io")
  gauges <- .inception_rivers(list(
    list(id = "1", river = "Mine", x = 99), "2", list(id = "9", name = "Own")), "")$gauges
  gauges[[3]]$flow_file <- gauges[[3]]$level_file <- "own.csv"
  s <- .inception_look_up(list(river_gauges = gauges,
                               rain_gauges = .inception_gauges(list(list(id = "3")))$table))
  expect_identical(asked, c("1", "2", "3"))               # 9 has files for both
  # Two stations called Weir are told apart by their ids.
  expect_identical(vapply(s$river_gauges, `[[`, "", "name"), c("Weir (1)", "Weir (2)", "Own"))
  expect_identical(s$river_gauges[[1]][c("river", "x", "y")], list(river = "Mine", x = 99, y = 4))
  expect_identical(s$rain_gauges$name, "Hill")
  # Two level records: from the first of them to the last.
  expect_equal(.span_of(s$spans, "1", "level"),
               as.POSIXct(c("2001-01-01", "2020-01-01"), tz = "UTC"))
  expect_null(.span_of(s$spans, "2", "level"))
})

test_that("the Word draft has the report's sections, and is never written over", {
  skip_if_not(reach.utils::has_pandoc(), "pandoc is not installed")
  folder <- make_catchment(list(word_draft = TRUE), gauge = list(
    river = "Test Brook",
    thresholds = list(list(name = "Warning", level = 0.4, target_area = "000FWF000"))))
  x <- run(folder)
  expect_identical(basename(x$draft), "inception_draft.docx")
  unpacked <- withr::local_tempdir()
  utils::unzip(x$draft, exdir = unpacked)
  xml <- paste(readLines(file.path(unpacked, "word", "document.xml"), warn = FALSE), collapse = "")
  headings <- regmatches(xml, gregexpr("Heading1\".*?</w:p>", xml))[[1]]
  words <- c("Executive summary", "Introduction", "Catchment overview", "Hydrometric data",
             "Existing forecast models", "Rating review", "Proposed approach",
             "Files for PDM for PCs")
  expect_length(headings, length(words))
  for (i in seq_along(words)) expect_match(headings[i], words[i], fixed = TRUE)
  for (part in c("To write: ", "Bridge, Test Brook", "000FWF000", "Flood history", "<w:drawing>")) {
    expect_match(xml, part, fixed = TRUE)
  }
  before <- tools::md5sum(x$draft)
  expect_identical(basename(run(folder)$draft), "inception_draft_2.docx")
  expect_identical(tools::md5sum(x$draft), before)
})

test_that("without pandoc the rest is still written", {
  testthat::local_mocked_bindings(has_pandoc = function() FALSE, .package = "reach.utils")
  expect_message(x <- inception_report(make_catchment(list(word_draft = TRUE))), "No Word draft")
  expect_null(x$draft)
  expect_true(file.exists(x$report))
})

test_that("words written under a prompt take its place, and are never changed", {
  folder <- make_catchment()
  x <- run(folder)
  file <- file.path(folder, "inception_words.md")
  expect_identical(normalizePath(x$words), normalizePath(file))
  first <- readLines(file)
  # Made and left alone, it changes nothing: every prompt is still to write.
  page <- function(x) paste(readLines(x$report, warn = FALSE), collapse = "\n")
  count <- function(html) lengths(regmatches(html, gregexpr("To write: ", html)))
  prompts <- sum(startsWith(first, "> "))
  expect_equal(count(page(x)), prompts)
  expect_equal(count(page(run(folder))), prompts)
  expect_identical(readLines(file), first)

  under <- function(lines, prompt, ...) {
    at <- grep(paste0("> ", prompt), lines, fixed = TRUE)
    expect_length(at, 1)
    append(lines, c(...), at)
  }
  grDevices::png(file.path(folder, "map.png"))
  graphics::plot(1)
  grDevices::dev.off()
  lines <- under(first, "Say why this catchment", "It floods, <often>", "and early.", "",
                 "- One", "  goes on", "- Two", "", "1. First", "2. Second")
  lines <- under(lines, "Add maps of elevation", "![The hills](map.png)", "![Gone](no.png)")
  row <- grep("| Date | River |", lines, fixed = TRUE) + 2L
  lines[row] <- "| 2007 | Test | Mill \\| Weir | High | Me |"
  # The same prompt stands under each gauge: only A's is written.
  a <- grep("^#### A$", lines)
  fit <- grep("> Say whether the gauge is fit to use", lines, fixed = TRUE)
  lines <- append(lines, "A is fit.", min(fit[fit > a]))
  writeLines(lines, file)
  x <- run(folder)
  html <- page(x)
  expect_equal(count(html), prompts - 4)
  for (part in c("<p>It floods, &lt;often&gt; and early.</p>",
                 "<ul><li>One goes on</li><li>Two</li></ul>", "<p>1. First</p>",
                 "<figcaption>The hills</figcaption>", "There is no PNG or JPEG at",
                 "<td>Mill | Weir</td>")) {
    expect_match(html, part, fixed = TRUE)
  }
  expect_match(html, "id=\"a\">A<.*A is fit.*id=\"b\">B<")
  expect_length(x$flags, 0)
  expect_identical(readLines(file), lines)
})

test_that("a new gauge's prompts are added, and words with no place left are flagged", {
  folder <- make_catchment()
  run(folder)
  file <- file.path(folder, "inception_words.md")
  lines <- readLines(file)
  at <- grep("> Describe the gauge: ", lines, fixed = TRUE)
  lines <- append(lines, "A flat weir.", at)
  writeLines(lines, file)
  settings <- yaml::read_yaml(file.path(folder, "inception.yml"))
  settings$river_gauges[[1]]$name <- "New Bridge"
  yaml::write_yaml(settings, file.path(folder, "inception.yml"))
  x <- run(folder)
  after <- readLines(file)
  expect_identical(after[seq_along(lines)], lines)
  # Its profile has its own headings above it again. There is no rating, so no more than that.
  expect_identical(grep("^#", after[-seq_along(lines)], value = TRUE)[1:3],
                   c("## Hydrometric data", "### River gauges", "#### New Bridge"))
  expect_length(x$flags, 1)
  expect_match(x$flags, "River gauges > Bridge > Describe the gauge", fixed = TRUE)
  expect_match(paste(readLines(file.path(folder, "inception", "summary.md")), collapse = ""),
               "has words that no prompt")
  expect_false(grepl("A flat weir", paste(readLines(x$report, warn = FALSE), collapse = "")))
})
