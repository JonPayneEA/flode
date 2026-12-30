# =============================================================================
# Tool:         test-inception-checks
# Description:  The checks of the rain gauges and the decisions about them, against made-up records
#               with a fault of known size
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       temporary folders, made in each test
# Outputs:      testthat expectations
# Dependencies: testthat, withr, reach.utils
# =============================================================================

# Two water years by the hour. The same showers fall on every gauge, each with its own small error.
hours <- as.POSIXct("2010-10-01 09:00:00", tz = "UTC") + 3600 * (0:(731 * 24 - 1))
showers <- reach.utils::with_seed(1, {
  wet <- stats::runif(length(hours)) < 0.08
  ifelse(wet, round(stats::rexp(length(hours), 0.5), 1), 0)
})
catch <- function(seed) {
  reach.utils::with_seed(seed, showers * stats::runif(length(hours), 0.9, 1.1))
}
late <- function(v, k) c(rep(0, k), utils::head(v, -k))
is_summer <- as.POSIXlt(hours, tz = "Europe/London")$isdst > 0

# The gauges as .inception_rain() gives them. `...` are inception.yml's keys for gauge C.
gauges_of <- function(rain, ...) {
  ids <- lapply(colnames(rain), function(n) list(id = n, name = n))
  ids[[ncol(rain)]] <- c(ids[[ncol(rain)]], list(...))
  got <- .inception_gauges(ids)
  expect_length(got$problems, 0)
  .decide_rain(list(rain = rain, time = hours, step = 3600, gauges = got$table,
                    missing = character(0)))
}
found_of <- function(rain, which = "used") {
  do.call(rbind, lapply(.check_gauges(rain)[[which]], `[[`, "findings"))
}
abc <- function(c, ...) gauges_of(cbind(A = catch(2), B = catch(3), C = c), ...)

test_that("gauges with nothing wrong raise nothing", {
  expect_null(found_of(abc(catch(4))))
})

test_that("a late clock is found, its size and what to do, and no other gauge is blamed", {
  got <- found_of(abc(late(catch(4), 3)))
  expect_identical(got$gauge, "C")
  expect_identical(got$level, "fix")
  expect_identical(got$text, "C's clock is 3 hours late.")
  expect_identical(got$do, "shift_hours: -3")
  early <- found_of(abc(c(catch(4)[-(1:2)], 0, 0)))
  expect_identical(early$do, "shift_hours: 2")
})

test_that("two bad clocks in five are both found, and the three good ones are not blamed", {
  rain <- cbind(A = catch(2), B = catch(3), C = catch(4), D = late(catch(5), 3), E = late(catch(6), 3))
  expect_identical(found_of(gauges_of(rain))$gauge, c("D", "E"))
})

test_that("a logger on local time is told from a fixed offset, and local_time puts it right", {
  # In summer time the clock on the wall is an hour ahead of GMT.
  true <- catch(4)
  local <- ifelse(is_summer, late(true, 1), true)
  got <- found_of(abc(local))
  expect_identical(got$do, "local_time: true")
  put_right <- abc(local, local_time = TRUE, reason = "Logger keeps local time")
  expect_null(found_of(put_right))
  # The hours either side of a clock change cannot be told apart, so leave those out.
  steady <- which(is_summer & c(is_summer[-1], FALSE))
  expect_equal(put_right$rain[steady, "C"], true[steady])
  expect_equal(put_right$rain[!is_summer, "C"], local[!is_summer])
})

test_that("with two gauges neither is blamed", {
  got <- found_of(gauges_of(cbind(A = catch(2), B = late(catch(3), 3))))
  expect_identical(got$level, c("check", "check"))
  expect_true(all(is.na(got$do)))
  expect_match(got$text, "3 hours apart, and with two gauges to go on neither can be blamed")
})

test_that("a clock at a 15-minute step is checked by the hour", {
  quarter <- function(v) rep(v / 4, each = 4)
  rain <- cbind(A = quarter(catch(2)), B = quarter(catch(3)), C = quarter(late(catch(4), 2)))
  time <- hours[1] + 900 * (seq_len(nrow(rain)) - 1)
  got <- .hourly_rain(rain, time, 900)
  expect_equal(got$time, hours)
  expect_equal(got$rain[, "A"], catch(2), ignore_attr = TRUE)
  rain[2, "A"] <- NA
  expect_equal(which(is.na(.hourly_rain(rain, time, 900)$rain[, "A"])), 1L, ignore_attr = TRUE)
})

test_that("a shift moves the record and loses only its ends", {
  rain <- gauges_of(cbind(A = catch(2), B = late(catch(3), 3)), shift_hours = -3, reason = "Late")
  n <- length(hours)
  expect_equal(rain$rain[seq_len(n - 3), "B"], catch(3)[seq_len(n - 3)])
  expect_true(all(is.na(rain$rain[(n - 2):n, "B"])))
  expect_equal(rain$recorded[, "B"], late(catch(3), 3))
  expect_identical(rain$decisions$decision, "Moved 3 hours earlier")
})

test_that("a spell left out is blank from its first day to the end of its last", {
  rain <- abc(catch(4), leave_out = c("2011-02-01", "2011-02-03"), reason = "Blocked")
  expect_equal(range(hours[is.na(rain$rain[, "C"])]),
               as.POSIXct(c("2011-02-01 00:00", "2011-02-03 23:00"), tz = "UTC"))
  expect_equal(sum(is.na(rain$rain[, "C"])), 72)
  expect_identical(rain$decisions$decision, "Left out from 1 February 2011 to 3 February 2011")
})

test_that("a gauge left out is not used but is still checked", {
  rain <- abc(late(catch(4), 3), leave_out = TRUE, reason = "Late")
  expect_identical(colnames(rain$rain), c("A", "B"))
  checks <- .check_gauges(rain)
  expect_named(checks$used, c("A", "B"))
  expect_identical(checks$recorded$C$findings$text, "C's clock is 3 hours late.")
})

test_that("days that disagree are flagged by month, and not twice for a dry spell", {
  # Nothing for all of January 2012, when the others caught well over 50 mm.
  blocked <- catch(4)
  blocked[format(hours, "%Y-%m") == "2012-01"] <- 0
  rain <- abc(blocked)
  daily <- .inception_daily(rain)
  expect_gt(sum(daily$rain[format(daily$day, "%Y-%m") == "2012-01", "A"]), 50)
  runs <- .inception_dry_runs(daily)
  expect_identical(runs$gauge, "C")
  expect_null(found_of(rain))
  # A clogged funnel that lets some days through has no such run.
  day <- as.integer(format(hours, "%d"))
  blocked <- ifelse(format(hours, "%Y-%m") == "2012-01" & day %% 7 != 0, 0, catch(4))
  got <- found_of(abc(blocked))
  expect_match(got$text, "C recorded nothing on three days or more .*, in January 2012")
})

test_that("a step in the catch is found with ten years and not judged with two", {
  day <- as.Date("2005-10-01") + 0:(12 * 365 + 2)
  base <- reach.utils::with_seed(7, pmax(0, stats::rgamma(length(day), 0.6, 0.15) - 1))
  # From October 2011, 20% less.
  own <- base * ifelse(day >= as.Date("2011-10-01"), 0.8, 1)
  got <- .drift_findings("C", .drift_checks(own, cbind(A = base, B = base), day))
  expect_identical(got$text, "C caught 20% less against the others from 2011/12 on.")
  # It is not smeared on to the gauges it is averaged with.
  rain <- cbind(A = base, B = base, C = own)
  expect_gt(abs(.drift_checks(base, rain[, c("B", "C")], day)$value[5]), 5)
  expect_identical(.catches_agreeing(day, rain), c("A", "B"))
  few <- day < as.Date("2007-10-01")
  expect_null(.drift_findings("C", .drift_checks(own[few], cbind(A = base[few]), day[few])))
})

test_that("a gap in a wet gauge does not pass for a step in the others", {
  day <- as.Date("2005-10-01") + 0:(12 * 365 + 2)
  base <- reach.utils::with_seed(7, pmax(0, stats::rgamma(length(day), 0.6, 0.15) - 1))
  # B catches three times the rain, and stops in October 2011: the plain mean of B and C halves,
  # which would be a step of 100%. The limit is 5%.
  others <- cbind(B = ifelse(day >= as.Date("2011-10-01"), NA, 3 * base), C = base)
  got <- .drift_checks(base, others, day)
  expect_lt(abs(got$value[got$check == "change_point"]), 5)
})

test_that("a decision needs its reason and dates that make sense", {
  wrong <- function(...) .inception_gauges(list("A", list(id = "B", ...)))$problems
  expect_match(wrong(shift_hours = -3), "rain gauge B: give the reason for shift_hours")
  expect_match(wrong(shift_hours = 30, reason = "x"), "no more than 24")
  expect_match(wrong(shift_hours = 1, local_time = TRUE, reason = "x"), "not both")
  expect_match(wrong(leave_out = c("2012-02-01", "2012-01-01"), reason = "x"), "leave_out must be")
  expect_match(wrong(leave_out = c("2012-02-31", "2012-03-01"), reason = "x"), "leave_out must be")
  expect_match(wrong(leave_out = "autumn", reason = "x"), "leave_out must be")
  expect_length(wrong(leave_out = list(c("2012-01-01", "2012-01-02"), c("2012-03-01", "2012-03-01")),
                      reason = "x"), 0)
  expect_length(wrong(leave_out = FALSE), 0)
  expect_match(.inception_gauges(list(list(id = "B", leave_out = TRUE, reason = "x")))$problems,
               "leaves no rain gauge")
})

test_that("a gauge that nothing could be checked against is not called usable", {
  g <- data.frame(name = c("A", "B"), dropped = c(FALSE, TRUE), reason = c(NA, "Under trees"))
  rain <- list(missing = character(0), decisions = NULL)
  got <- .records_table(list(), list(), list(), .finding("", "", "")[0, ], rain, g, NULL)
  expect_identical(got$level, c("alone", "out"))
  expect_identical(got$why[1], "There is no other rain gauge to check it against.")
})

test_that("the report opens with the records, and a decision reaches the rain and the PDM file", {
  folder <- file.path(withr::local_tempdir(), "Practice")
  suppressMessages(new_catchment(folder, practice = TRUE))
  before <- suppressMessages(inception_report(folder))
  first <- before$records[1, ]
  expect_identical(first$record, "Hill Farm")
  expect_identical(first$level, "fix")
  expect_identical(first$why, "Clock is 3 hours late.")
  expect_identical(before$records$level[match(c("Mill Lane", "West Moor"), before$records$record)],
                   c("none", "none"))
  # The river answers 2 hours after the sound gauges, so an hour before one 3 hours late.
  response <- before$gauge_response
  expect_equal(response$hours_before_the_river[response$gauge == "Hill Farm"], -1)
  expect_null(before$decisions)

  file <- file.path(folder, "inception.yml")
  # Edited as text: a y: key read and written again would become "yes".
  lines <- readLines(file)
  at <- grep("- \\{id: \"hill_farm\"", lines)
  lines[at] <- sub("}$", ", shift_hours: -3, reason: Logger clock late}", lines[at])
  writeLines(lines, file)
  after <- suppressMessages(inception_report(folder))
  expect_false(any(grepl("Hill Farm", after$flags)))
  expect_identical(after$records$level[after$records$record == "Hill Farm"], "none")
  expect_equal(after$rain_change$as_recorded_mm[3], round(max(before$catchment_rain$rain_mm,
                                                              na.rm = TRUE), 1))
  expect_equal(after$rain_change$as_decided_mm[3], round(max(after$catchment_rain$rain_mm,
                                                             na.rm = TRUE), 1))
  expect_gt(max(after$catchment_rain$rain_mm, na.rm = TRUE),
            1.5 * max(before$catchment_rain$rain_mm, na.rm = TRUE))
  html <- paste(readLines(after$report, warn = FALSE), collapse = "")
  for (part in c("Which records can be used", "Moved 3 hours earlier", "Logger clock late",
                 "The catchment rain, before and after", "With that done, the checks find nothing")) {
    expect_match(html, part, fixed = TRUE)
  }
  expect_true(file.exists(file.path(folder, "inception", "tables", "rain_gauge_checks.csv")))
})
