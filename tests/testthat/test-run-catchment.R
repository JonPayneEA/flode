# ============================================================ #
# Tool:         test_run_catchment
# Description:  run_catchment(): the module it runs next, the gates it stops at, the stops it
#               makes whatever proceed says, and the modules it leaves out
# Flode Module: flode
# Author:       reach.hydro contributors
# Created:      2026-12-08
# Tier:         1
# Inputs:       Temporary catchment folders, with the module functions stood in for
# Outputs:      testthat expectations
# Dependencies: testthat, yaml
# ============================================================ #

# A catchment folder holding the settings files, and a stand-in for each module that writes a
# hand-off the way the real one does, so catchment_status() sees it run.
fake_catchment <- function(rating = TRUE, rain = TRUE) {
  folder <- tempfile("run-catchment-")
  dir.create(folder)
  writeLines("site:\n  name: Fake", file.path(folder, "site.yml"))
  if (rating) writeLines("stage: x", file.path(folder, "rating.yml"))
  if (rain) writeLines("catchment: {}", file.path(folder, "rain.yml"))
  folder
}

stamp <- function(folder, module, read = character(0), headline = "done", extra = list()) {
  dir.create(file.path(folder, module), showWarnings = FALSE)
  yaml::write_yaml(c(list(module = reach.utils::module_record(module, headline, "reach.utils", folder,
                                                       read)), extra),
                   file.path(folder, module, "handoff.yml"))
}

# Replaces every module's function with one that stamps its hand-off and records the call.
mock_modules <- function(folder, calls, action_needed = FALSE, candidate = TRUE,
                         env = parent.frame()) {
  rec <- function(module, value, read = character(0)) {
    function(...) {
      calls$ran <- c(calls$ran, module)
      stamp(folder, module, read)
      value
    }
  }
  testthat::local_mocked_bindings(
    review_rating = rec("2_rating", structure(list(
      follow_up = list(action_needed = action_needed, verdict = "fit a candidate rating",
                       why = "the top is untested"), folder = file.path(folder, "2_rating")),
      class = "pdm_rating_review")),
    .package = "reach.rate", .env = env)
  testthat::local_mocked_bindings(
    check_record = function(...) {
      calls$ran <- c(calls$ran, "3_checks")
      stamp(folder, "3_checks", extra = list(stops = as.list(calls$stops),
                                             notes = as.list(calls$notes)))
      list(handoff = list(stops = as.list(calls$stops), notes = as.list(calls$notes)))
    },
    diagnose_site = rec("5_diagnostics", list(), "4_calibration"),
    input_uncertainty = rec("6_uncertainty", list(), "4_calibration"),
    postprocess_site = rec("7_postprocessing", list()),
    .package = "reach.hydro", .env = env)
  testthat::local_mocked_bindings(
    compare_rain = rec("1_rain", structure(list(
      recommended = data.frame(series = "thiessen"), handoff = list(warnings = "one warning"),
      folder = file.path(folder, "1_rain")), class = "pdm_rain_comparison"), "2_rating"),
    .package = "reach.forcing", .env = env)
  testthat::local_mocked_bindings(
    .run_calibration = rec("4_calibration", list(model = if (candidate) "m")),
    .calib_has_candidate = function(...) candidate,
    .package = "flode", .env = env)
}

test_that("it runs the rating, then stops at the rain gate and says what to read", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, postprocess = FALSE), "thiessen")
  expect_identical(calls$ran, c("2_rating", "1_rain"))
  expect_identical(out$stopped$module, "1_rain")
  expect_match(out$stopped$why, "one warning")
  expect_match(out$stopped$why, "proceed = \"rain\"")
})

test_that("a second call carries on from the gate, one gate at a time", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  suppressMessages(run_catchment(folder, postprocess = FALSE))
  calls$ran <- NULL
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(calls$ran, "3_checks")
  expect_identical(out$stopped$module, "3_checks")
  calls$ran <- NULL
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(calls$ran, c("4_calibration", "5_diagnostics", "6_uncertainty"))
  expect_null(out$stopped)
})

test_that("proceed = TRUE runs straight through, and a rerun does nothing", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(calls$ran, c("2_rating", "1_rain", "3_checks", "4_calibration",
                                "5_diagnostics", "6_uncertainty"))
  expect_null(out$stopped)
  calls$ran <- NULL
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_null(calls$ran)
})

test_that("the rating gate fires only when the rating needs work", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls, action_needed = TRUE)
  out <- suppressMessages(run_catchment(folder, postprocess = FALSE))
  expect_identical(out$stopped$module, "2_rating")
  expect_match(out$stopped$why, "fit a candidate rating")
  expect_identical(calls$ran, "2_rating")
})

test_that("a changed upstream module reruns what read it, and only that", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  stamp(folder, "4_calibration", headline = "run again")  # a new hand-off
  calls$ran <- NULL
  suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(calls$ran, c("5_diagnostics", "6_uncertainty"))
})

test_that("with no candidate it stops whatever proceed says", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls, candidate = FALSE)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "4_calibration")
  expect_match(out$stopped$why, "calibration_app")
  expect_false(any(c("5_diagnostics", "6_uncertainty") %in% calls$ran))
})

test_that("a module with no settings file is skipped, with why", {
  folder <- fake_catchment(rating = FALSE, rain = FALSE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_false(any(c("1_rain", "2_rating") %in% calls$ran))
  expect_match(out$skipped[["1_rain"]], "no rain.yml")
  expect_match(out$skipped[["2_rating"]], "no rating.yml")
  expect_true("3_checks" %in% out$ran)
})

test_that("a rain comparison that ended early stops the run", {
  folder <- fake_catchment(rating = FALSE)
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  mock_modules(folder, calls)
  testthat::local_mocked_bindings(
    compare_rain = function(...) {
      stamp(folder, "1_rain")
      structure(list(), class = "pdm_gauge_search")
    }, .package = "reach.forcing")
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "1_rain")
  expect_match(out$stopped$why, "ended early")
})

test_that("it checks its inputs", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  expect_error(run_catchment(file.path(folder, "nope")), "folder")
  expect_error(run_catchment(folder, proceed = "weather"), "proceed")
  empty <- tempfile("empty-"); dir.create(empty)
  on.exit(unlink(empty, recursive = TRUE), add = TRUE)
  expect_error(run_catchment(empty), "site.yml")
})

test_that("a record that fails the checks stops before calibration, and proceed = TRUE does not pass it", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  calls$stops <- "Flow is missing for 40.0% of the steps (the limit is 25%)."
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, proceed = TRUE, postprocess = FALSE), "fails the checks")
  expect_identical(out$stopped$module, "3_checks")
  expect_match(out$stopped$why, "40.0% of the steps")
  expect_false("4_calibration" %in% calls$ran)
  # Called again, with 3_checks now ok, it still stops: the record has not changed.
  out <- suppressMessages(run_catchment(folder, proceed = TRUE, postprocess = FALSE))
  expect_identical(out$stopped$module, "3_checks")
  expect_false("4_calibration" %in% calls$ran)
})

test_that("naming the checks gate calibrates a record that failed", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  calls <- new.env()
  calls$stops <- "Only 3 floods kept after screening (the least is 10)."
  mock_modules(folder, calls)
  # Naming only the checks still stops at the rain gate, which comes first.
  out <- suppressMessages(run_catchment(folder, proceed = "checks", postprocess = FALSE))
  expect_identical(out$stopped$module, "1_rain")
  expect_false("4_calibration" %in% calls$ran)
  out <- suppressMessages(run_catchment(folder, proceed = c("rain", "checks"), postprocess = FALSE))
  expect_null(out$stopped)
  expect_true(all(c("4_calibration", "6_uncertainty") %in% calls$ran))
})

test_that("with stop_after_checks false a sound record goes straight on, and notes are said", {
  folder <- fake_catchment()
  on.exit(unlink(folder, recursive = TRUE), add = TRUE)
  writeLines(c("site:", "  name: Fake", "stop_after_checks: false"), file.path(folder, "site.yml"))
  calls <- new.env()
  calls$notes <- "40% of the floods were set aside (the limit for a note is 25%): look at the rain."
  mock_modules(folder, calls)
  expect_message(out <- run_catchment(folder, proceed = "rain", postprocess = FALSE),
                 "set aside")
  expect_null(out$stopped)
  expect_true(all(c("3_checks", "4_calibration", "6_uncertainty") %in% calls$ran))
})

test_that("a folder that is not a project has no candidate", {
  expect_false(.calib_has_candidate(tempfile("project-")))
})
