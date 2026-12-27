# =============================================================================
# Tool: set_catchment
# Description: Changes settings in a catchment's rain.yml and site.yml by name, without
#              editing the files by hand
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-16
# Tier: 1
# Inputs: a catchment's folder and named settings
# Outputs: the settings files, changed in place
# Dependencies: reach.utils, reach.forcing, reach.hydro
# =============================================================================

#' Change a catchment's settings by name
#'
#' Writes settings into a catchment folder's `rain.yml` and `site.yml` without editing the
#' files by hand. A setting goes where it belongs: `gauge_ids` in `rain.yml`, `effort` in
#' `site.yml`, and `area_km2` and `step_hours` in both, as they are in both files. The line
#' in the file is replaced (its comment goes with it); a setting the short `site.yml` leaves
#' out is added at the end, where the file reads it at the top level.
#'
#' Two arguments stand for pairs: `period = c(from, to)` sets `period_from` and `period_to`
#' in `rain.yml`. A setting's name is the one in the files, listed with their defaults in
#' `system.file("examples", "site.yml", package = "reach.hydro")` and
#' `system.file("examples", "rain.yml", package = "reach.forcing")`.
#' A name in neither is refused. Values are checked when a module reads the file, as always.
#'
#' [new_catchment()] takes the same arguments, to set a catchment up in one call.
#'
#' @param folder A catchment's folder, from [new_catchment()].
#' @param ... Settings by name, such as `area_km2 = 52.3`, `gauge_ids = c("254336TP",
#'   "SS92F014")`, `calibration = c("2016-10-01", "2021-09-30 23:45")`, `effort = "quick"`
#'   or `flood_response = TRUE`. `NULL` writes `null`.
#' @return The names of the settings written, with the files, invisibly.
#' @seealso [new_catchment()], [run_catchment()], [reach.utils::set_yaml_setting()]
#' @export
#' @examples
#' folder <- new_catchment(file.path(tempdir(), "set_example"))
#' set_catchment(folder, area_km2 = 52.3, step_hours = 0.25,
#'               period = c("2015-10-01", "2024-10-01"), flood_response = TRUE)
#' readLines(file.path(folder, "site.yml"), n = 12)
set_catchment <- function(folder, ...) {
  .check(is.character(folder) && length(folder) == 1 && dir.exists(folder),
         "folder must be a catchment's folder that exists")
  args <- list(...)
  if (!length(args)) return(invisible(character(0)))
  .check(!is.null(names(args)) && all(nzchar(names(args))), "Every setting must be named")
  .check(!anyDuplicated(names(args)), "A setting is given twice")
  if ("period" %in% names(args)) {
    p <- args$period
    .check(length(p) == 2, "period must be c(from, to)")
    args$period <- NULL
    args <- c(args, list(period_from = as.character(p[1]), period_to = as.character(p[2])))
  }
  rain_keys <- reach.forcing::rain_setting_names()
  site_groups <- reach.hydro::site_setting_groups()
  site_keys <- names(site_groups)
  unknown <- setdiff(names(args), c(rain_keys, site_keys))
  .check(!length(unknown), paste0(
    "Not a setting of rain.yml or site.yml: ", paste(unknown, collapse = ", "),
    ". Check the spelling against the examples' files."))
  files <- c(rain = file.path(folder, "rain.yml"), site = file.path(folder, "site.yml"))
  written <- character(0)
  for (key in names(args)) {
    for (which in c("rain", "site")) {
      if (!key %in% if (which == "rain") rain_keys else site_keys) next
      .check(file.exists(files[[which]]), paste0("There is no ", basename(files[[which]]),
                                                 " in ", folder, " to set ", key, " in"))
      group <- if (which == "site" && nzchar(site_groups[[key]])) site_groups[[key]]
      reach.utils::set_yaml_setting(files[[which]], key, args[[key]], group = group)
      written <- c(written, stats::setNames(basename(files[[which]]), key))
    }
  }
  invisible(written)
}
