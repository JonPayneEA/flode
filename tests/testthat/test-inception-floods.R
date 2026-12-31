# =============================================================================
# Tool:         test-inception-floods
# Description:  The inception report's quality, flood and rating record checks, against made-up faults
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       none
# Outputs:      testthat expectations
# Dependencies: testthat, reach.utils, stats
# =============================================================================

quarters <- function(days, from = "2020-10-01 09:00") {
  as.POSIXct(from, tz = "UTC") + 900 * (seq_len(96 * days) - 1)
}

# A level that rises and falls over a week, and the flow a rating gives it.
weekly <- function(days = 200, rating = function(h) 5 * (h - 0.1)^1.6) {
  time <- quarters(days)
  level <- round(0.6 + 0.3 * sin(2 * pi * seq_along(time) / 672) +
                   0.1 * sin(2 * pi * seq_along(time) / 5000), 3)
  list(name = "Bridge", id = "0123", flow = list(data = data.frame(
    time = time, value = round(rating(level), 3), quality = "Good"), step = 900),
    level = list(data = data.frame(time = time, value = level, quality = "Good"), step = 900))
}

test_that("the worse of the EA's flag and the checks' is kept, and a spike is found", {
  g <- weekly(30)
  d <- g$flow$data
  d$value[1000] <- d$value[1000] * 5
  d$quality[1:10] <- "Estimated"
  d$quality[11] <- "Unchecked"
  d$value[20] <- NA
  q <- .quality_of(d, 900, "flow")
  expect_identical(q$flag[1:11], c(rep(2L, 10), 1L))
  expect_true(is.na(q$flag[20]))
  expect_identical(q$flag[1000], 3L)
  spells <- .quality_spells(q, "flow")
  expect_identical(spells$found, "Spike")
  expect_identical(spells$readings, 1L)
  expect_identical(spells$first, format(d$time[1000], "%Y-%m-%d"))
})

test_that("hourly and daily records are checked by the limits for their step", {
  every <- function(days, n) {
    g <- weekly(days)
    for (p in c("flow", "level")) {
      g[[p]]$data <- g[[p]]$data[seq(1, 96 * days, by = n), ]
      g[[p]]$step <- 900 * n
    }
    g
  }
  # One hourly flow five times too high is a spike. The EA's own flag is kept.
  g <- every(30, 4)
  g$flow$data$quality[5] <- "Suspect"
  g$flow$data$value[400] <- g$flow$data$value[400] * 5
  got <- .part_quality(g)
  expect_identical(which(got$flow$flag == 3L), c(5L, 400L))
  expect_identical(got$spells$found, "Spike")
  expect_null(got$left_out)
  # The same on one day looks like a flood. Ten days on one level are stuck, and the page says that
  # daily readings hide faults.
  g <- every(200, 96)
  g$flow$data$value[100] <- g$flow$data$value[100] * 5
  g$level$data$value[50:59] <- 0.7771
  got <- .part_quality(g)
  expect_identical(got$spells$found, "Stuck on one value for ten days")
  expect_identical(got$spells$readings, 10L)
  expect_match(got$blocks[[1]]$text, "flow and level are daily, which hides most faults")
  # A flood that rises 4 m in a day passes. A jump of 6 m and back is marked, in reach.io's own limit.
  g <- every(200, 96)["level"]
  g[c("name", "id")] <- c("Bridge", "0123")
  g$level$data$value[100] <- g$level$data$value[100] + 4
  expect_null(.part_quality(g)$spells)
  g$level$data$value[100] <- g$level$data$value[100] + 2
  expect_identical(.part_quality(g)$spells$found, "Change of over 5 m in one step")
})

test_that("a step longer than a day keeps the EA's flags and says so", {
  g <- weekly(200)
  g$flow$data <- g$flow$data[seq(1, 96 * 200, by = 192), ]
  g$flow$data$quality[5] <- "Suspect"
  g$flow$step <- 172800
  got <- .part_quality(g[c("name", "id", "flow")])
  expect_identical(which(got$flow$flag == 3L), 5L)
  expect_match(got$left_out[["Bridge flow checks"]], "at least daily")
})

test_that("doubts are flagged at the peaks, in one year or over a fifth of it, and not when few", {
  g <- weekly(100)
  found <- function(at) {
    g$flow$data$quality[at] <- "Suspect"
    .part_quality(g)$findings$text
  }
  expect_null(found(1:20))
  top <- which(g$flow$data$value >= stats::quantile(g$flow$data$value, 0.99))
  expect_match(found(top), "100% of its highest flows")
  expect_match(found(seq(1, 9600, by = 4)), "25% of its flow is marked")
})

test_that("a flow stuck at the top is flagged", {
  g <- weekly(30)
  g$flow$data$value <- pmin(g$flow$data$value, 2)
  expect_match(.part_quality(g)$findings$text, "stuck on one high value", all = FALSE)
})

test_that("a rain gauge's burst and its doubted readings are flagged, and a clean one is not", {
  time <- quarters(100)
  clean <- rep(c(0, 0, 0.2, 0.4, 0.2, 0, 0, 0), length.out = length(time))
  burst <- replace(rep(0, length(time)), 500, 40)
  rain <- list(recorded = cbind(Clean = clean, Burst = burst, Doubted = clean), time = time,
               step = 900, doubted = c(Clean = 0, Burst = 0, Doubted = 0.3))
  got <- .rain_quality(rain)
  expect_null(got$Clean$findings)
  expect_match(got$Burst$findings$text, "1 spell of a burst with no rain either side")
  expect_match(got$Doubted$findings$text, "30% of its readings")
})

# Ten floods of 1 to 10 m3/s, a day apart, on a steady 0.5 m3/s.
ten_floods <- function() {
  n <- 24 * 12
  peak <- 24 * (1:10)
  flow <- rep(0.5, n)
  for (k in 1:10) flow[peak[k] + (-2:2)] <- 0.5 + k * c(0.3, 0.6, 1, 0.5, 0.2)
  events <- data.frame(rain_start = peak - 6L, rain_end = peak - 3L, flow_start = peak - 4L,
                       flow_end = peak + 6L, peak_row = peak, peak_flow = flow[peak], rain_mm = 10,
                       rain_missing = 0)
  attr(events, "baseflow") <- rep(0.5, n)
  attr(events, "dt") <- 1
  list(events = events, r = list(
    time = as.POSIXct("2020-10-01", tz = "UTC") + 3600 * (seq_len(n) - 1), flow = flow))
}

test_that("a flood with a doubted peak is set aside, and half the largest is flagged", {
  x <- ten_floods()
  quality <- function(which) {
    flag <- rep(1L, length(x$r$time))
    flag[x$events$peak_row[which]] <- 3L
    data.frame(time = x$r$time, flag = flag)
  }
  one <- .floods_of(x$events, x$r, quality(10))
  expect_identical(one$use, c(FALSE, rep(TRUE, 9)))
  expect_equal(one$peak_cms, 0.5 + 10:1)
  expect_match(.flood_why(one$flags[1]), "a doubtful peak")
  expect_null(.flood_findings("Bridge", one))
  half <- .floods_of(x$events, x$r, quality(1:5))
  expect_match(.flood_findings("Bridge", half)$text, "5 of its 10 largest")
  # One above the highest gauging is kept.
  above <- .floods_of(x$events, x$r, quality(0), top_flow = 9)
  expect_true(all(above$use))
  expect_identical(above$flags[1:3], c("above_gauging", "above_gauging", ""))
})

# A daily record whose highest flow in each water year is `peaks`.
yearly <- function(peaks, from = 1980) {
  day <- seq(as.Date(sprintf("%d-10-01", from)), as.Date(sprintf("%d-09-30", from + length(peaks))),
             by = 1)
  value <- rep(1, length(day))
  value[match(as.Date(sprintf("%d-01-15", from + seq_along(peaks))), day)] <- peaks
  data.frame(day = day, highest = value)
}

test_that("QMED is the middle annual flood, and rarity stops at half the record", {
  peaks <- c(12, 7, 9, 15, 6, 10, 8, 11, 22, 5, 13, 9.5, 10.5, 18, 7.5, 8.5, 14, 6.5, 11.5, 9.8, 10.2)
  got <- .flood_frequency(yearly(peaks))
  expect_equal(got$qmed, 10)
  expect_true(got$low < 10 && got$high > 10)
  expect_identical(got$years, 21L)
  expect_equal(got$curve$return_period_yr, c(2, 5, 10))
  expect_equal(got$curve$flow[1], 10)
  expect_null(.flood_frequency(yearly(peaks[1:9]))$curve)
  expect_match(.flood_frequency(yearly(peaks[1:3]))$why, "3 full water years")
  # A year with 100 days gone is not counted.
  short <- yearly(peaks)
  expect_identical(.flood_frequency(short[-(200:299), ])$years, 20L)
})

test_that("a flow is placed between the return periods either side of it", {
  curve <- data.frame(return_period_yr = c(2, 5, 10), flow = c(10, 14, 17))
  expect_identical(.how_rare(c(5, 10, 15, 30), curve),
                   c("In most years", "1 year in 2 to 1 in 5", "1 year in 5 to 1 in 10",
                     "Rarer than 1 year in 10"))
})

test_that("a file's floods use every day it has, from 09:00, and not only the report's years", {
  time <- quarters(3, "2020-09-30 09:00")
  value <- rep(1, length(time))
  value[95] <- 7   # 08:30 on 1 October, which is still the day before's
  file <- withr::local_tempfile(fileext = ".csv")
  data.table::fwrite(data.frame(time = format(time, "%Y-%m-%d %H:%M:%S"), value = value), file)
  period <- list(start = time[97], end = time[288] + 900, finished = TRUE)
  got <- .inception_series("0123", file, "flow", period, tempdir())
  expect_identical(nrow(got$data), 192L)
  expect_equal(got$daily, data.frame(day = as.Date("2020-09-30") + 0:2, highest = c(7, 1, 1)))
})

test_that("the EA's daily highest flow is asked for once, and a failure is told", {
  asked <- 0
  local_mocked_bindings(download_hydrology = function(parameters, from_date, to_date, ...) {
    asked <<- asked + 1
    dots <- list(...)
    expect_identical(dots[c("period_name", "value_type")], list(period_name = "daily",
                                                                value_type = "max"))
    r <- data.frame(dateTime = as.POSIXct(c("2020-10-01", "2020-10-02"), tz = "UTC"), value = 3:4)
    list(flow = reach.utils::hydro_series(r, "flow"), summary = data.frame(ok = TRUE))
  }, .package = "reach.io")
  cache <- withr::local_tempdir()
  g <- list(id = "0123", flow = list(data = 1))
  period <- list(end = as.POSIXct("2021-10-01 09:00", tz = "UTC"), finished = TRUE)
  want <- data.frame(day = as.Date("2020-10-01") + 0:1, highest = c(3, 4))
  expect_equal(.daily_highest(g, period, cache), want)
  expect_equal(.daily_highest(g, period, cache), want, ignore_attr = TRUE)
  expect_identical(asked, 1)
  local_mocked_bindings(download_hydrology = function(...) stop("busy"), .package = "reach.io")
  expect_identical(.daily_highest(g, period, withr::local_tempdir())$why, "busy")
})

test_that("BFIHOST19 does not stand in for BFIHOST, and with it QMED is the 2008 equation's", {
  file <- withr::local_tempfile(fileext = ".csv")
  g <- list(descriptors_file = file)
  writeLines(c("AREA,60", "SAAR,905", "FARL,0.98", "BFIHOST19,0.46"), file)
  expect_match(.qmed_from_descriptors(g)$why, "BFIHOST19 cannot stand in")
  writeLines(c("AREA,60", "SAAR,905", "FARL,0.98", "BFIHOST,0.46"), file)
  # Kjeldsen and others (2008), equation 8.
  by_hand <- 8.3062 * 60^0.8510 * 0.1536^(1000 / 905) * 0.98^3.4451 * 0.0460^(0.46^2)
  expect_equal(.qmed_from_descriptors(g)$qmed, by_hand, tolerance = 1e-3)
})

test_that("one rating is read back as one, and a change is dated with its size", {
  same <- .rating_in_record(weekly(), NULL)
  expect_null(same$flags)
  expect_match(same$blocks[[2]]$text, "One rating made all")
  g <- weekly()
  late <- g$flow$data$time >= as.POSIXct("2021-01-10", tz = "UTC")
  g$flow$data$value[late] <- round(1.1 * g$flow$data$value[late], 3)
  got <- .rating_in_record(g, NULL)
  expect_match(got$flags, "changed on 10 January 2021")
  expect_equal(got$changes$flow_change_pct, 10, tolerance = 0.02)
})

test_that("three weeks of infilled flow are off the rating, and are no change of it", {
  g <- weekly()
  gone <- which(g$flow$data$time >= as.POSIXct("2021-01-10", tz = "UTC") &
                  g$flow$data$time < as.POSIXct("2021-01-31", tz = "UTC"))
  g$flow$data$value[gone] <- 1.5
  got <- .rating_in_record(g, NULL)
  expect_null(got$changes)
  expect_match(got$flags, "was not made from the level", all = FALSE)
  expect_false(any(grepl("changed|any one rating", got$flags)))
})

test_that("a flow that wanders from its level is said to have no one rating", {
  g <- weekly(60)
  g$flow$data$value <- round(g$flow$data$value *
                               (1 + 0.3 * sin(2 * pi * seq_len(nrow(g$flow$data)) / 700)), 3)
  expect_match(.rating_in_record(g, NULL)$flags, "any one rating")
})

test_that("flow above the highest gauging is flagged once it is over a twentieth", {
  g <- weekly()
  h <- g$level$data$value
  q <- g$flow$data$value
  share <- function(top) sum(q[h > top]) / sum(q)
  expect_gt(share(0.7), 0.05)
  expect_match(.rating_in_record(g, data.frame(stage_m = 0.7))$flags,
               sprintf("%.0f%% of its flow came at levels above", 100 * share(0.7)))
  expect_null(.rating_in_record(g, data.frame(stage_m = max(h)))$flags)
})

test_that("a gauging three times too high is flagged with its level, and a clean set is not", {
  stage <- seq(0.4, 3, length.out = 14)
  gaugings <- data.frame(stage_m = stage,
                         discharge_cms = 3.2 * stage^1.7 * rep(c(1.02, 0.98), 7),
                         observation_time = as.POSIXct("2020-01-01", tz = "UTC") + 86400 * 1:14)
  g <- weekly(30)
  expect_null(.gaugings_checked(g, gaugings)$flags)
  gaugings$discharge_cms[6] <- 3 * gaugings$discharge_cms[6]
  got <- .gaugings_checked(g, gaugings)
  expect_match(got$flags, "part of a stage-discharge inversion.* It is at 1.4 m.")
})
