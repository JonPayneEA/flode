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
  expect_error(flode_banner(art = "yes"), "TRUE or FALSE")
})
