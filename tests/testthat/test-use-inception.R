# =============================================================================
# Tool: test-use-inception
# Description: Tests of the drafted approach and of handing its settings to run_catchment()
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: made-up series; the practice catchment
# Outputs: testthat expectations
# Dependencies: testthat, withr
# =============================================================================

test_that("depths are added up and flows averaged on the step asked for", {
  start <- as.POSIXct("2011-10-01 09:00", tz = "UTC")
  time <- start + 900 * (0:7)
  sum_of <- .to_step(time, c(1, 2, 3, 4, 1, NA, 1, 1), 900, start, start + 7200, 3600, TRUE)
  expect_equal(sum_of$value, c(10, NA))   # an hour with a quarter missing is missing
  expect_equal(sum_of$time, start + c(0, 3600))
  mean_of <- .to_step(time, c(1, 2, 3, 4, 1, NA, 1, 4), 900, start, start + 10800, 3600, FALSE)
  expect_equal(mean_of$value, c(2.5, 2, NA))   # (1 + 1 + 4) / 3; then nothing
  same <- .to_step(time, 1:8, 900, start, start + 7200, 900, TRUE)
  expect_equal(same$value, 1:8)
})

test_that("the series start and end with the rain, and a gap in it is counted", {
  period <- .inception_period(2011, 2011)
  time <- period$start + 3600 * (0:99)
  g <- list(flow = list(step = 3600, data = data.frame(time = time, value = 1)))
  wet <- c(NA, NA, rep(1, 40), NA, NA, NA, rep(1, 50), rep(NA, 5))
  rain <- list(rain = cbind(A = wet), time = time, step = 3600)
  s <- .approach_series(g, rain, data.frame(time = time, rain_mm = wet), NULL, NULL,
                        list(start = time[1], end = time[100] + 3600))
  expect_equal(range(s$flow$time), time[c(3, 95)])
  expect_equal(nrow(s$gauges$A), 93)
  expect_equal(s$no_rain_hours, 3)
  expect_identical(.approach_series(list(), rain, NULL, NULL, NULL, period)$why, "no flow")
})

test_that("a long record is drafted in whole water years", {
  # Ten water years by the hour: one to warm up, then two to calibrate on and one to check, thrice.
  time <- seq(as.POSIXct("2010-10-01 09:00", tz = "UTC"),
              as.POSIXct("2020-10-01 08:00", tz = "UTC"), by = 3600)
  rain <- rep(c(1, 0, 0, 0), length.out = length(time))
  plan <- reach.hydro::plan_windows(time, rep(1, length(time)), rain, 60)
  expect_identical(.windows_said(plan, "warm-up"), "2010/11")
  expect_identical(.windows_said(plan, "calibration"),
                   "2011/12 to 2012/13, 2014/15 to 2015/16 and 2017/18 to 2018/19")
  expect_identical(.windows_said(plan, "validation"), "2013/14, 2016/17 and 2019/20")
  rows <- .approach_rows(list(name = "Bridge"), plan, NULL, c(A = 0.7, B = 0, C = 0.3),
                         data.frame(gauge = "C", decision = "Moved 3 hours earlier", reason = "Clock"),
                         list(), FALSE, "C", 12.34)
  expect_identical(rows$draft[1:3], c("Put C right", "A 70% and C 30%", "None given"))
  expect_identical(rows$because[2], "C: moved 3 hours earlier (Clock).")
  expect_identical(rows$draft[rows$item == "Trust the rating to"], "12.3 m3/s")
  # A water balance that does not close comes first, beside any gauge to put right.
  open <- .approach_rows(list(name = "Bridge"), plan, NULL, c(A = 1), NULL, list(), TRUE, "C", NULL,
                         gap = list(kind = "excess", gap_mm = 387.2))
  expect_identical(open$draft[open$item == "First"],
                   c("Put C right", "Find out why the water balance does not close"))
  expect_identical(open$because[2], "There is 387 mm a year too much flow")
  shut <- .approach_rows(list(name = "Bridge"), plan, NULL, c(A = 1), NULL, list(), TRUE,
                         character(0), NULL, gap = list(kind = "closes", gap_mm = 0))
  expect_false("First" %in% shut$item)
})

# One report on the practice catchment, with Hill Farm's clock put right, for the tests below.
practice <- local({
  made <- NULL
  function() {
    if (is.null(made)) {
      folder <- file.path(withr::local_tempdir(.local_envir = teardown_env()), "Practice")
      suppressMessages(new_catchment(folder, practice = TRUE))
      file <- file.path(folder, "inception.yml")
      lines <- readLines(file)
      at <- grep("name: Hill Farm", lines)
      lines[at] <- sub("}$", ", shift_hours: -3, reason: Logger clock}", lines[at])
      writeLines(lines, file)
      x <- suppressMessages(inception_report(folder))
      # The settings files as a new catchment has them.
      unlink(file.path(folder, c("rain.yml", "rating.yml", "site.yml")))
      suppressMessages(new_catchment(folder))
      made <<- list(folder = folder, x = x)
    }
    made
  }
})

test_that("the report drafts an approach", {
  x <- practice()$x
  draft <- stats::setNames(x$approach$table$draft, x$approach$table$item)
  because <- stats::setNames(x$approach$table$because, x$approach$table$item)
  expect_false("First" %in% names(draft))   # the clock has been put right
  expect_match(because[["Rain"]], "Hill Farm: moved 3 hours earlier (Logger clock)", fixed = TRUE)
  expect_match(draft[["Surface store"]], "about 6 hours")
  expect_identical(x$approach$windows$role, c("calibration", "validation"))
  # Every flood fit to use is in the warm-up, the years to calibrate on or those to check on.
  in_windows <- sum(x$approach$windows$floods)
  start <- as.POSIXct(x$approach$windows$start[1], tz = "UTC")
  expect_equal(in_windows, sum(x$floods$use & x$floods$peak_time >= start))
  page <- paste(readLines(x$report, warn = FALSE), collapse = "")
  expect_match(page, "A draft, from what the data show")
  expect_true(file.exists(file.path(practice()$folder, "inception", "tables", "approach.csv")))
})

test_that("settings are shown, then written, and a value someone has set is kept", {
  p <- practice()
  files <- file.path(p$folder, c("rain.yml", "rating.yml", "site.yml"))
  set_catchment(p$folder, effort = "quick", calibration = c("2011-01-01", "2011-12-31 23:00"))
  before <- lapply(files, readLines)
  shown <- use_inception(p$x)
  expect_s3_class(shown, "flode_hand_over")
  expect_identical(lapply(files, readLines), before)
  expect_false(dir.exists(file.path(p$folder, "data", "from_inception")))
  expect_identical(shown$setting[shown$action == "keep"], "calibration")
  expect_output(print(shown), "Kept, as you have set it.*calibration.*Nothing is written yet")

  expect_output(use_inception(p$x, write = TRUE), "Next: run_catchment")
  rain <- reach.forcing::read_rain_settings(file.path(p$folder, "rain.yml"))
  expect_equal(rain$area_km2, 60)
  expect_equal(rain$step_hours, 1)
  expect_identical(rain$gauges$name, c("Mill Lane", "Church Green", "Hill Farm", "West Moor"))
  expect_true(all(is.finite(rain$gauges$x) & is.finite(rain$gauges$y)))
  site <- yaml::read_yaml(file.path(p$folder, "site.yml"))
  expect_identical(site$calibration, c("2011-01-01", "2011-12-31 23:00"))
  expect_identical(site$effort, "quick")
  expect_identical(site$site$gauge, "PRACTICE")
  # Of the three thresholds one is a flow.
  expect_identical(site$thresholds, list(list(name = "Large flood", value = 5L)))

  # Hill Farm's rain is three hours earlier than its own file has it, and that file is as it was.
  data <- file.path(p$folder, "data")
  own <- data.table::fread(file.path(data, .rain_practice_data()$gauges$file[3]))
  given <- data.table::fread(file.path(data, "from_inception", "rain_hill_farm.csv"))
  at <- match(as.numeric(given$time), as.numeric(own$time) - 3 * 3600)
  expect_gt(sum(!is.na(at)), 17000)
  expect_equal(given$value[!is.na(at)], own$value[at[!is.na(at)]])
  expect_true(all(file.exists(file.path(data, rain$gauges$file), file.path(data, rain$flow_file))))
})

test_that("what it wrote before is its own to change, and nothing else is", {
  p <- practice()
  capture.output(use_inception(p$x, write = TRUE))
  expect_false("set" %in% use_inception(p$x)$action)
  moved <- p$x
  moved$approach$hand_over[[1]]$area_km2 <- 61
  set_catchment(p$folder, step_hours = 0.5)
  again <- use_inception(moved)
  expect_identical(again$setting[again$action == "set"], c("area_km2", "area_km2"))
  expect_true(all(again$action[again$setting == "step_hours" & again$file != "rating.yml"] == "keep"))
})

test_that("the settings the practice catchment comes with are not taken for someone's choice", {
  p <- practice()
  fresh <- file.path(withr::local_tempdir(), "Practice")
  suppressMessages(new_catchment(fresh, practice = TRUE))
  x <- p$x
  attr(x, "folder") <- fresh
  expect_false("keep" %in% use_inception(x)$action)
  set_catchment(fresh, effort = "standard", validation = c("2012-02-01", "2012-09-28 23:00"))
  shown <- use_inception(x)
  expect_identical(shown$setting[shown$action == "keep"], "validation")
})

test_that("what to settle before calibrating is said, and stops nothing", {
  p <- practice()
  expect_length(attr(use_inception(p$x), "first"), 0)
  doubt <- p$x
  doubt$approach$hand_over[[1]]$first <- "Find out why the water balance does not close"
  expect_output(print(use_inception(doubt)),
                "Before you calibrate: find out why the water balance does not close")
})

test_that("a gauge whose position is not known is named", {
  p <- practice()
  expect_length(attr(use_inception(p$x), "no_position"), 0)
  lost <- p$x
  rain <- lost$approach$hand_over[[1]]$rain_gauges
  rain$x[rain$name == "Hill Farm"] <- NA
  lost$approach$hand_over[[1]]$rain_gauges <- rain
  expect_output(print(use_inception(lost)), "No position for Hill Farm, so the rain can only be")
})

test_that("a folder with two river gauges has to be told which", {
  p <- practice()
  two <- p$x
  two$approach$hand_over <- c(two$approach$hand_over, list(Weir = two$approach$hand_over[[1]]))
  two$approach$hand_over$Weir$gauge$id <- "0002"
  expect_error(use_inception(two), "Practice Bridge, Weir")
  expect_error(use_inception(two, gauge = "Mill"), "no draft for Mill")
  expect_s3_class(use_inception(two, gauge = "0002"), "flode_hand_over")
  none <- p$x
  none$approach$hand_over <- list()
  expect_error(use_inception(none), "nothing to hand over")
  expect_error(use_inception(3), "inception_report")
})
