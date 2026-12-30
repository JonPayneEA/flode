# =============================================================================
# Tool:         test-inception-behaviour
# Description:  The inception report's water balance, response and answers, against made-up rain and flow
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       none
# Outputs:      testthat expectations
# Dependencies: testthat, reach.utils, stats
# =============================================================================

# Hourly rain for whole water years from 1 October 2010, and flow that is `share` of it on 10 km2,
# spread over the 5 hours that start 10 hours later: its middle is 12 hours after the rain.
storms <- function(share = 0.5, years = 2, seed = 1) {
  time <- seq(as.POSIXct("2010-10-01 09:00", tz = "UTC"),
              as.POSIXct(sprintf("%d-10-01 08:00", 2010 + years), tz = "UTC"), by = 3600)
  n <- length(time)
  rain <- reach.utils::with_seed(seed, ifelse(stats::runif(n) < 0.03, stats::rexp(n, 1 / 3), 0))
  late <- c(rep(0, 14), rain[seq_len(n - 14)])
  for (k in 10:13) late <- late + c(rep(0, k), rain[seq_len(n - k)])
  # 1 mm in an hour on 10 km2 is 10 / 3.6 m3/s.
  list(time = time, rain = rain, flow = 0.02 + share * late / 5 * 10 / 3.6, pet = rep(0.06, n),
       own = TRUE)
}

gauge <- list(name = "Bridge", id = "0123")
ten <- list(km2 = 10, from = "its boundary")

test_that("flow is averaged by the hour and by the day from 09:00", {
  at <- as.POSIXct("2010-10-01 09:00", tz = "UTC") + 900 * (0:7)
  data <- data.frame(time = at, value = c(1, 2, 3, 6, NA, 4, 8, NA))
  expect_equal(.hourly_flow(data, at[c(1, 5)]), c(3, 6))
  r <- storms(years = 1)
  r$flow <- rep(c(1, 3), each = 24, length.out = length(r$time))
  r$flow[1:2] <- NA
  expect_equal(.daily_flow(r)[1:3], c(1, 3, 1))
  r$flow[1:3] <- NA
  expect_equal(.daily_flow(r)[1:3], c(3, 1, 3))
})

test_that("a gap is bridged by a line, and rain in a long one is left out", {
  got <- .without_gaps(c(1, NA, 3, NA, NA, NA, NA, 8), rep(2, 8))
  expect_equal(got$flow, 1:8)
  expect_equal(got$rain, c(2, 2, 2, 0, 0, 0, 0, 2))
})

test_that("the response time is the lag that was put in, and a month's gap does not move it", {
  # The method can read a short, sharp response an hour or two long.
  r <- storms()
  expect_lte(abs(.behaviour_events(r)$response_h - 12), 2)
  r$flow[5000:5720] <- NA
  got <- .behaviour_events(r)
  expect_lte(abs(got$response_h - 12), 2)
  spoilt <- got$events$flow_start < 5700 & got$events$flow_end > 5020
  expect_false(any(spoilt))
})

test_that("a river gauge's area is its boundary's, its descriptors' or the whole catchment's", {
  whole <- structure(list(), area_km2 = 40)
  own <- c(gauge, list(boundary = structure(list(), area_km2 = 10)))
  expect_equal(.area_of(own, whole, FALSE)$km2, 10)
  expect_equal(.area_of(gauge, whole, TRUE)$km2, 40)
  expect_null(.area_of(gauge, whole, FALSE))
  file <- withr::local_tempfile(fileext = ".csv", lines = c("AREA,25", "SAAR,900"))
  with_file <- c(gauge, list(descriptors_file = file))
  expect_equal(.area_of(with_file, whole, TRUE)$km2, 25)
})

test_that("a balance short of flow is found, with its size, and one that closes is not", {
  short <- storms(share = 0.1)
  got <- .balance_of(gauge, short, ten)
  # Fu's curve with w = 3.5, the thirstiest catchment allowed, for the mean year.
  rain <- sum(short$rain) / 2
  flow <- sum(short$flow) * 3.6 / 10 / 2
  dry <- sum(short$pet) / 2 / rain
  least <- rain - rain * (1 + dry - (1 + dry^3.5)^(1 / 3.5))
  gap <- got$diagnosis$gap
  expect_identical(gap$kind, "deficit")
  expect_equal(gap$gap_mm, least - flow, tolerance = 1e-6)
  expect_match(got$findings$text[1], sprintf("^Bridge: %.0f mm a year less flow", least - flow))
  expect_match(got$findings$text[1], "The rating could not be tested.", fixed = TRUE)
  expect_no_match(got$findings$text[1], "SAAR")
  expect_match(.balance_of(gauge, short, ten, adjusted = FALSE)$findings$text[1], "SAAR")
  # The gap is not said again for each year.
  expect_length(got$findings$text, 1)

  # Flow in the middle of the range that Fu's curve allows.
  most <- rain - rain * (1 + dry - (1 + dry^1.5)^(1 / 1.5))
  sound <- .balance_of(gauge, storms(share = (least + most) / 2 / rain), ten)
  expect_identical(sound$diagnosis$gap$kind, "closes")
  expect_null(sound$findings)
})

test_that("rain that could be out by the gap is a suspect only when more than one average is given", {
  short <- storms(share = 0.1)
  rain_of <- function(x) x$diagnosis$suspects$verdict[x$diagnosis$suspects$suspect == "rain"]
  expect_identical(rain_of(.balance_of(gauge, short, ten)), "unlikely")
  half <- list("without A" = short$rain / 4)
  expect_identical(rain_of(.balance_of(gauge, short, ten, half)), "likely")
})

test_that("each gauge is left out in turn, with the weights and factors of the rest", {
  rain <- list(rain = cbind(A = c(1, 2), B = c(3, 6), C = c(5, 0)), step = 3600,
               time = as.POSIXct("2010-10-01 09:00", tz = "UTC") + c(0, 3600))
  own <- data.frame(station = "Bridge", gauge = c("A", "B", "C"), weight = c(0.5, 0.25, 0.25),
                    factor = c(1, 1, 2))
  got <- .rain_without_each(list(gauge), list(list(own = TRUE)), rain, NULL, own)$Bridge
  expect_named(got, paste("without", c("A", "B", "C")))
  # Without A: B and C at a half each, C doubled. Without C: A at 2/3 and B at 1/3.
  expect_equal(got[[1]], c((3 + 10) / 2, 3))
  expect_equal(got[[3]], c(5 / 3, 10 / 3))
  equal <- .rain_without_each(list(gauge), list(list(own = TRUE)), rain, NULL, NULL)$Bridge
  expect_equal(equal[[2]], c(3, 1))
})

test_that("a wet year that sheds more is not flagged, and one shedding too much for its rain is", {
  apart <- "runoff ratio apart from other years"
  balance <- list(years = data.frame(period = c("a", "b", "c", "d"), runoff_ratio = c(.2, .2, .35, .6),
                                     flow_mm = c(100, 100, 350, 600), flags = c("", "", apart, apart)))
  diagnosis <- list(years = data.frame(period = c("a", "b", "c", "d"), flow_low_mm = 360,
                                       flow_high_mm = 500))
  expect_identical(.years_apart(diagnosis, balance)$period, "d")
})

test_that("a balance is not worked out without what it needs", {
  r <- storms(years = 1)
  expect_match(.balance_of(gauge, r, NULL)$why, "no area")
  expect_match(.balance_of(gauge, r[names(r) != "pet"], ten)$why, "no evaporation_file")
  r$own <- FALSE
  expect_match(.balance_of(gauge, r, ten)$why, "no rain of its own")
})

test_that("the opening says what stops a model", {
  records <- function(river, rain) {
    data.frame(record = c("Bridge", "A", "B"), kind = c("River gauge", rep("Rain gauge", 2)),
               level = c(river, rain))
  }
  flowing <- list(c(gauge, list(flow = list(data = 1))))
  open <- list(each = list(Bridge = list(diagnosis = list(gap = list(kind = "deficit")))))
  expect_identical(.verdict(records("none", c("none", "none")), list(), flowing),
                   "Nothing found here would stop a PDM.")
  expect_identical(.verdict(records("none", c("fix", "check")), list(), flowing),
                   "Not yet. Put A right first. Look into B before relying on it.")
  expect_match(.verdict(records("check", c("none", "none")), open, flowing),
               "^Not yet. The water balance does not close at Bridge")
  expect_match(.verdict(records("none", c("none", "none")), list(), list(gauge)),
               "there is no flow to calibrate")
  expect_match(.verdict(records("none", c("gone", "out")), list(), flowing),
               "there is no rain to calibrate")
})

test_that("a river gauge is told what was checked", {
  river <- c(gauge, list(flow = list(data = 1)))
  why <- function(rating, kind) {
    .records_table(list(river), list(list()), list(rating), .finding("", "", "")[0, ], NULL, NULL, NULL,
                   list(Bridge = list(diagnosis = list(gap = list(kind = kind)))))$why
  }
  expect_match(why(list(), "not assessed"), "only how full it is was checked")
  expect_identical(why(list(joins = 1), "closes"),
                   "No fault found in how full it is, its rating and its water balance.")
})

test_that("the practice report answers the five questions", {
  skip_on_cran()
  folder <- file.path(withr::local_tempdir(), "Practice")
  suppressMessages(new_catchment(folder, practice = TRUE))
  x <- suppressMessages(inception_report(folder))
  expect_match(x$verdict, "^Not yet. Put Hill Farm right first.")
  expect_length(x$answers$answer, 5)
  expect_match(x$answers$answer[1], "^Yes")
  expect_identical(x$water_balance$water_year, c("2010/11", "2011/12"))
  page <- paste(readLines(x$report), collapse = "\n")
  expect_match(page, "Can it be modelled?", fixed = TRUE)
  expect_true(all(file.exists(file.path(folder, "inception", "tables",
                                        paste0(c("answers", "water_balance", "behaviour"), ".csv")))))
})
