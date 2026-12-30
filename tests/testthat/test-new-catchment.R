# =============================================================================
# Tool:         test-new-catchment
# Description:  new_catchment() writes every module's settings and never overwrites them, and
#               the practice catchment holds the faults it is meant to
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-27
# Tier:         1
# Inputs:       temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, withr, yaml
# =============================================================================

test_that("new_catchment() sets up the settings and the data, and never overwrites", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  expect_message(new_catchment(folder), "compare_rain")
  expect_true(all(file.exists(file.path(folder, c("rain.yml", "site.yml", "data/README.txt")))))
  # A folder for each kind of data, once: one deleted from a folder in use stays deleted.
  expect_true(all(dir.exists(file.path(folder, "data", c("river_gauges", "hyrad", "ratings")))))
  unlink(file.path(folder, "data", "photos"), recursive = TRUE)
  # rain.yml writes to the rain module; site.yml gives no rain, so it takes 1_rain's.
  expect_identical(reach.forcing::read_rain_settings(folder)$output_folder,
                   file.path(normalizePath(folder, winslash = "/"), "1_rain"))
  site <- yaml::read_yaml(file.path(folder, "site.yml"))
  expect_null(site$data$rain)
  expect_null(site$rain_comparison)
  writeLines("mine", file.path(folder, "site.yml"))
  expect_message(new_catchment(folder), "Kept as they were.*site.yml")
  expect_identical(readLines(file.path(folder, "site.yml")), "mine")
  expect_false(dir.exists(file.path(folder, "data", "photos")))
})

test_that("new_catchment() writes postproc.yml and never overwrites it", {
  folder <- file.path(tempfile("catchment-"), "My_River")
  on.exit(unlink(dirname(folder), recursive = TRUE), add = TRUE)
  suppressMessages(new_catchment(folder))
  file <- file.path(folder, "postproc.yml")
  expect_identical(readLines(file), readLines(
    system.file("examples", "postproc.yml", package = "reach.hydro")))
  writeLines("key_lead_h: 3", file)
  said <- capture_messages(new_catchment(folder))
  expect_match(said, "Kept as they were.*postproc.yml", all = FALSE)
  expect_identical(readLines(file), "key_lead_h: 3")
})

test_that("new_catchment() writes the short site.yml, which keeps the full defaults for the rest", {
  folder <- file.path(withr::local_tempdir(), "river")
  suppressMessages(new_catchment(folder))
  lines <- readLines(file.path(folder, "site.yml"))
  expect_lt(length(lines), 60)
  expect_true(any(grepl("examples", lines)))
  # The settings it leaves out take their defaults when it is read (rain given as a file here).
  set_catchment(folder, rain = "rain.csv")
  dir.create(file.path(folder, "data"), showWarnings = FALSE)
  for (f in c("flow.csv", "pet.csv", "rain.csv")) {
    writeLines(c("time,value", "2020-01-01 00:00:00,1"), file.path(folder, "data", f))
  }
  s <- reach.hydro::read_site_settings(file.path(folder, "site.yml"))
  expect_equal(s$check_min_floods, 10)
  expect_equal(s$check_max_missing_pct, 25)
  expect_false(is.null(s$rain))
})

test_that("new_catchment() writes rating.yml and the practice rating data", {
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  expect_message(new_catchment(folder, practice = TRUE), "review_rating")
  expect_true(all(file.exists(file.path(folder, "data", c("stage.csv", "flow_15min.csv",
                                                          "gaugings.csv", "ratings.csv")))))
  s <- yaml::read_yaml(file.path(folder, "rating.yml"))
  expect_identical(s$stage$stage_file, "stage.csv")
  expect_identical(s$files$flow_file, "flow_15min.csv")
  # A second call keeps what is there.
  expect_message(new_catchment(folder, practice = TRUE), "Kept as they were.*rating.yml")
})

test_that("rating.yml is reach.rate's template, for a catchment of your own", {
  folder <- withr::local_tempdir()
  suppressMessages(new_catchment(folder))
  template <- system.file("examples", "rating.yml", package = "reach.rate")
  expect_identical(readLines(file.path(folder, "rating.yml")), readLines(template))
})

test_that("the practice rating data follow the rating in force, and the gaugings sit above it", {
  r <- .rating_practice_data()
  # The upper limb's C makes the limbs meet at 0.8 m: C = 8 x 0.7^(1.6 - 1.8) = 8 x 1.07394
  # = 8.5915, to four places.
  expect_identical(r$ratings$C, c(8, 8.5915))
  expect_equal(8 * 0.7^1.6, 8.5915 * 0.7^1.8, tolerance = 1e-4)
  # The flow is the rating in force at the stage: at 0.5 m, 8 x 0.4^1.6 = 1.8467.
  at <- which(r$stage == 0.5)[1]
  expect_equal(r$flow[at], round(8 * 0.4^1.6, 4))
  # 15-minute steps; 40 gaugings, 15 above 0.8 m, the highest below the record's highest stage.
  expect_identical(unique(diff(as.numeric(r$time))), 900)
  expect_identical(nrow(r$gaugings), 40L)
  expect_identical(sum(r$gaugings$Stage > 0.8), 15L)
  expect_lt(max(r$gaugings$Stage), max(r$stage))
  # Below 0.8 m the true rating is the one in force: each gauging is within 4 standard errors
  # (4 x 4%) of it.
  low <- r$gaugings[r$gaugings$Stage <= 0.8, ]
  expect_true(all(abs(log(low$Flow / (8 * (low$Stage - 0.1)^1.6))) < 0.16))
})

# Guards: the practice catchment runs, and its two faults are found.
test_that("the practice catchment's faults are found", {
  folder <- tempfile("rain-practice-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  f <- file.path(suppressMessages(new_catchment(folder, practice = TRUE)), "rain.yml")
  utils::capture.output(x <- suppressWarnings(reach.forcing::compare_rain(f, report = FALSE)))
  # Hill Farm is stamped three hours late, all year.
  hill <- x$clocks[x$clocks$gauge == "hill_farm", ]
  expect_identical(hill$verdict, "out all year")
  expect_identical(c(hill$summer_lag_h, hill$winter_lag_h), c(3, 3))
  expect_true(all(x$clocks$verdict[x$clocks$gauge != "hill_farm"] == "in step"))
  # Church Green, blocked for three months, bends furthest on its double-mass curve and misses
  # the most events.
  r <- x$ranking
  expect_identical(r$rain[which.max(r$double_mass_bend_pct)], "church_green")
  expect_identical(r$rain[which.max(r$missed_events_pct)], "church_green")
  # The averages are recommended, never a single gauge.
  expect_true(all(x$recommended$series %in% x$built))
  # The flow was made by a PDM from the true rain, so over whole water years the balance closes.
  expect_identical(x$diagnosis$gap$kind, "closes")
  expect_false(any(grepl("does not close", x$handoff$warnings)))
})

# Regression: the hand-off said "a excess" for a balance with too much flow. Twice the flow
# is far more than Fu's curve allows, so it warns.
test_that("a balance that does not close is written with the right article", {
  folder <- tempfile("rain-practice-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  f <- file.path(suppressMessages(new_catchment(folder, practice = TRUE)), "rain.yml")
  flow_file <- file.path(folder, "data", "flow.csv")
  flow <- utils::read.csv(flow_file, colClasses = "character", check.names = FALSE)
  flow[[2]] <- as.character(2 * as.numeric(flow[[2]]))
  utils::write.csv(flow, flow_file, row.names = FALSE, quote = FALSE)
  utils::capture.output(x <- suppressWarnings(reach.forcing::compare_rain(f, report = FALSE)))
  w <- grep("water balance does not close", x$handoff$warnings, value = TRUE)
  expect_false(any(grepl("a excess", w, fixed = TRUE)))
  expect_true(any(grepl("an excess", w)))
})

test_that("the practice data leave a session with no random state without one", {
  name <- ".Random.seed"
  old <- if (exists(name, envir = globalenv())) get(name, envir = globalenv())
  on.exit(if (!is.null(old)) assign(name, old, envir = globalenv()))
  set.seed(1)
  rm(list = name, envir = globalenv())
  .rating_practice_data()   # draws the rain and flow, then the gaugings
  expect_false(exists(name, envir = globalenv()))
})

test_that("new_catchment() writes run.R with the folder's path in it, and never overwrites it", {
  folder <- file.path(withr::local_tempdir(), "Jo's River")
  expect_message(new_catchment(folder), "Open run.R")
  file <- file.path(folder, "run.R")
  script <- readLines(file)
  expect_match(script[1], "Jo's River: from the inception report")
  expect_false(any(grepl("{{", script, fixed = TRUE)))
  code <- parse(file)
  given <- Filter(function(e) identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("folder")),
                  as.list(code))
  expect_length(given, 1)
  expect_identical(eval(given[[1]][[3]]), normalizePath(folder, winslash = "/"))
  # Every flode function it calls is there to call.
  called <- intersect(all.names(code), c("inception_report", "use_inception", "run_catchment"))
  expect_length(called, 3)
  expect_true(all(called %in% getNamespaceExports("flode")))
  writeLines("mine", file)
  expect_message(new_catchment(folder), "Kept as they were.*run.R")
  expect_identical(readLines(file), "mine")
})
