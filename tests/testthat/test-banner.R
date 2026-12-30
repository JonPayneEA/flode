# =============================================================================
# Tool: test-banner
# Description: Tests of what library(flode) prints
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: none
# Outputs: testthat expectations
# Dependencies: testthat, withr
# =============================================================================

test_that("the banner is plain ASCII where the console is, and fits 80 columns", {
  withr::local_options(cli.unicode = FALSE, cli.num_colors = 1L)
  lines <- .startup_lines(TRUE)
  expect_false(any(grepl("[^ -~]", lines)))
  expect_true(all(nchar(lines) <= 80))
  expect_gt(length(.startup_lines(TRUE)), length(.startup_lines(FALSE)))
})

test_that("every drawing fits, in blocks the console's font has, and its words are not coloured", {
  # Dark blue and grey could not be read on a dark theme.
  withr::local_options(cli.num_colors = 256L)
  logos <- .flode_logos()
  expect_length(logos, 13L)
  for (k in seq_along(logos)) {
    art <- .flode_art(k, utf8 = TRUE)
    expect_true(all(cli::ansi_nchar(art, "width") <= 79), label = names(logos)[k])
    expect_false(any(grepl("[]{}@]", cli::ansi_strip(art))))
    tagline <- grep("Flood forecasting", art, value = TRUE)
    expect_length(tagline, 1L)
    # Colours take no room, so the plain drawing is as wide.
    expect_identical(cli::ansi_nchar(art, "width"),
                     nchar(cli::ansi_strip(.flode_art(k, utf8 = FALSE))))
    expect_match(tagline, "Flood forecasting, from raw gauge data to a calibrated model")
    # No colour is started and still on when the words begin.
    expect_no_match(tagline, "\033\\[(3[0-8]|9[0-7])[0-9;]*m[^\033]*Flood")
    expect_false(any(grepl("[^ -~]", cli::ansi_strip(.flode_art(k, utf8 = FALSE)))))
  }
})

test_that("each load shows any of the drawings, without touching R's random numbers", {
  at <- as.POSIXct(1e6, tz = "UTC") + (0:9) / 1000 + 5e-4
  expect_setequal(vapply(1:10, function(k) .logo_number(TRUE, 10L, at[k]), 1L), 1:10)
  expect_identical(.logo_number(3, 10L), 3L)
  expect_true(.logo_number(99, 10L) %in% 1:10)
  set.seed(1)
  before <- .Random.seed
  .startup_lines(TRUE)
  expect_identical(.Random.seed, before)
})

test_that("each package has a tick and its version, or a cross", {
  withr::local_options(cli.unicode = FALSE, cli.num_colors = 1L)
  lines <- .startup_lines(FALSE, c("stats", "utils", "no.such.package"))
  version <- as.character(getRversion())
  expect_match(lines[2], paste0("^v stats +", version, " +x no.such.package not installed$"))
  expect_match(lines[3], paste0("^v utils +", version, "$"))
})

test_that("a drawing is for a console, not for a script", {
  withr::local_options(cli.unicode = FALSE, cli.num_colors = 1L)
  expect_no_match(flode_startup_message(art = FALSE), "Flood forecasting", fixed = TRUE)
  expect_match(flode_startup_message(art = TRUE), "Flood forecasting", fixed = TRUE)
  skip_if(interactive())
  expect_no_match(flode_startup_message(), "Flood forecasting", fixed = TRUE)
})

test_that("only a package attached before is hidden, and only by a different function", {
  # stats stands in for a flode package. The stand-in for one of the user's has a
  # function of its own called sd() and passes on stats::var().
  mine <- new.env()
  mine$sd <- function(x) "mine"
  mine$var <- stats::var
  attach(mine, name = "package:notflode", pos = length(search()),
         warn.conflicts = FALSE)
  withr::defer(detach("package:notflode", character.only = TRUE))
  found <- .masking("stats", c(".GlobalEnv", "package:stats", "package:notflode"))
  expect_identical(found, data.frame(package = "stats", fn = "sd", hides = "notflode"))
  expect_null(.masking("stats", c(".GlobalEnv", "package:notflode", "package:stats")))
  expect_null(.masking_lines(NULL))
  withr::local_options(cli.unicode = FALSE, cli.num_colors = 1L)
  lines <- .masking_lines(found[c(1, 1, 1), ], most = 2L)
  expect_identical(lines[2:4], c(rep("x stats::sd() hides notflode::sd()", 2), "  and 1 more"))
})

test_that("flode_banner() prints what it returns", {
  expect_output(lines <- flode_banner(art = FALSE), "reach.hydro")
  expect_type(lines, "character")
  expect_error(flode_banner(art = "yes"), "TRUE, FALSE or a number from 1 to 13")
  expect_error(flode_banner(art = 14), "from 1 to 13")
})
