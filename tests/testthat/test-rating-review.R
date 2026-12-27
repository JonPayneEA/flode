# ============================================================ #
# Tool:         test_rating_review
# Description:  The rating review where the packages meet: the settings file new_catchment()
#               writes, and the review of the practice catchment
# Flode Module: flode
# Author:       Forecasting and Warning Team
# Created:      2026-12-27
# Tier:         1
# Inputs:       The practice catchment, made in a temporary folder
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

test_that("new_catchment() writes the rating settings reach.rate reads", {
  # reach.hydro keeps a copy of reach.rate's template until new_catchment() moves here.
  template <- function(package) readLines(system.file("examples", "rating.yml", package = package))
  expect_identical(template("reach.hydro"), template("reach.rate"))
  # rain.yml takes none of them.
  rain <- reach.forcing::read_rain_settings(
    system.file("examples", "rain.yml", package = "reach.forcing"))
  rain$top_stage_m <- 1.2
  expect_error(reach.forcing::read_rain_settings(rain), "move top_stage_m there")
})

test_that("the review of the practice catchment finds the gaugings above the rating", {
  skip_on_cran()
  folder <- tempfile("catchment-")
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  suppressMessages(reach.hydro::new_catchment(folder, practice = TRUE))
  s <- reach.rate::read_rating_settings(folder)
  expect_identical(s$stage_file, "stage.csv")
  expect_identical(s$flow_file, "flow_15min.csv")
  s$candidate_boot <- 100
  invisible(utils::capture.output(
    x <- suppressMessages(reach.rate::review_rating(s, report = FALSE))))
  # 15 gaugings over the upper limb, made up to 12% above it: off, and enough to fit from.
  expect_identical(x$follow_up$verdict, "fit a candidate rating")
  g <- utils::read.csv(file.path(folder, "data", "gaugings.csv"), check.names = FALSE)
  h <- reach.utils::read_rating_handoff(file.path(folder, "2_rating"))$handoff
  expect_identical(h$gauged$count, 40L)
  expect_identical(h$gauged$highest_m3s, max(g$Flow))
  # The calibration takes the highest gauging from the review.
  lines <- readLines(file.path(folder, "site.yml"))
  lines[grep("^  # rain: not given", lines)] <- "  rain: gauge_mill_lane.csv"
  writeLines(lines, file.path(folder, "site.yml"))
  site <- reach.hydro::read_site_settings(file.path(folder, "site.yml"))
  expect_identical(site$highest_gauged_m3s, max(g$Flow))
  expect_true(site$highest_gauged_from_rating)
})
