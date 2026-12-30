# =============================================================================
# Tool: new_catchment
# Description: Sets up a catchment's folder: the settings file of every module, from
#              its own package's template, and a data folder
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-05
# Tier: 1
# Inputs: a folder path; settings by name
# Outputs: rain.yml, rating.yml, site.yml, postproc.yml, inception.yml, run.R and data/
# Dependencies: reach.hydro, reach.forcing, reach.rate (their templates)
# =============================================================================

#' Set up a catchment's folder
#'
#' Makes the folder every module of a catchment works in: `data/` for the inputs, `rain.yml` for the
#' rain comparison ([reach.forcing::compare_rain()], the `1_rain` module), `rating.yml` for the
#' rating's review ([reach.rate::review_rating()], `2_rating`), `site.yml` for the calibration
#' ([reach.hydro::check_record()], [reach.hydro::calibrate_site()], [reach.hydro::diagnose_site()]
#' and [reach.hydro::input_uncertainty()], `3_checks` to `6_uncertainty`), and `postproc.yml` for
#' the error correction ([reach.hydro::postprocess_site()], `7_postprocessing`), each from its
#' template, which its own package keeps. `inception.yml` is for [inception_report()], the first
#' look at the gauges before any of it, and the inception report. `run.R` is a short script that
#' takes the folder from that report to a calibrated model, a part at a time. Each module writes
#' its own numbered folder beside them when it runs, and [reach.utils::catchment_status()] writes
#' `index.md`, which says what has been run and what is out of date. Existing files are never
#' overwritten.
#'
#' `data` starts with a folder for each kind of file, such as `river_gauges`, `ratings` and `hyrad`,
#' and a README that says what goes where. Settings name a file with its folder:
#' `radar_file: hyrad/radar.csv`.
#'
#' A module's folder always has the same shape: `report.html` and `summary.md` (its findings),
#' `handoff.yml` (all a later module reads of it), `settings_used.yml`, `tables/` and `plots/`.
#' `1_rain` adds `series/`, the catchment rain, and `cache/`, the downloads kept between runs.
#'
#' With `practice = TRUE` the folder is ready to run at once, on the practice catchment: two
#' years of hourly made-up data and four gauges, Hill Farm's clock three hours late and Church
#' Green's funnel blocked from October to December 2011. Its rating data are at 15 minutes
#' (`stage.csv`, `flow_15min.csv`, `gaugings.csv` and `ratings.csv`), with the gaugings above
#' 0.8 m up to 12% above the rating in force. Its catchment descriptors (`descriptors.csv`), a run of
#' a model in use that is 10% low and two hours late (`model_flow.csv`) and radar rain that reads 8%
#' low (`radar_hyrad.csv`) are made up too, as is daily evaporation (`evaporation_hyrad.csv`). `site.yml` is filled in for it, with no rain of
#' its own: it takes the rain `1_rain` recommends.
#'
#' ```r
#' library(flode)
#' new_catchment("My_River", practice = TRUE)
#' inception_report("My_River")      # the gauges, the records and the rating: a first look
#' run_catchment("My_River")         # each module in turn, stopping where you decide
#' review_rating("My_River")         # or one at a time: the rating, into My_River/2_rating
#' compare_rain("My_River")          # the rain comparison, into My_River/1_rain
#' check_record("My_River")          # the record checked, into My_River/3_checks
#' catchment_status("My_River")      # what has been run
#' ```
#'
#' @param folder The catchment's folder; made if it does not exist.
#' @param practice `TRUE` for made-up data and settings, ready to run.
#' @param ... Settings to write into the new files by name, as [set_catchment()] takes them:
#'   `area_km2`, `step_hours`, `period`, `calibration`, `validation`, `effort`,
#'   `flood_response` and any other setting. Saves editing the files for the usual ones.
#' @return The folder, invisibly.
#' @seealso [run_catchment()], which runs the modules in order; [set_catchment()];
#'   [reach.utils::catchment_status()]
#' @export
#' @examples
#' folder <- new_catchment(file.path(tempdir(), "My_River"))
#' list.files(folder, recursive = TRUE)
new_catchment <- function(folder, practice = FALSE, ...) {
  .check(is.character(folder) && length(folder) == 1 && nzchar(folder),
         "folder must be the path of one folder")
  .check(isTRUE(practice) || isFALSE(practice), "practice must be TRUE or FALSE")
  made <- .write_rain_settings(folder, practice)
  kept <- made$kept
  site_file <- file.path(folder, "site.yml")
  if (file.exists(site_file)) {
    kept <- c(kept, site_file)
  } else {
    writeLines(.catchment_site_yml(practice), site_file)
  }
  rating_file <- file.path(folder, "rating.yml")
  if (file.exists(rating_file)) {
    kept <- c(kept, rating_file)
  } else {
    writeLines(.catchment_rating_yml(practice), rating_file)
  }
  postproc_file <- file.path(folder, "postproc.yml")
  if (file.exists(postproc_file)) {
    kept <- c(kept, postproc_file)
  } else {
    file.copy(system.file("examples", "postproc.yml", package = "reach.hydro"), postproc_file)
  }
  inception_file <- file.path(folder, "inception.yml")
  if (file.exists(inception_file)) {
    kept <- c(kept, inception_file)
  } else {
    writeLines(.catchment_inception_yml(practice), inception_file)
  }
  run_file <- file.path(folder, "run.R")
  if (file.exists(run_file)) {
    kept <- c(kept, run_file)
  } else {
    writeLines(.catchment_run_script(folder), run_file, useBytes = TRUE)
  }
  if (practice) {
    kept <- c(kept, .write_rating_practice(file.path(folder, "data")),
              .write_descriptors_practice(file.path(folder, "data")),
              .write_models_practice(file.path(folder, "data")))
  }
  if (length(kept)) {
    message("Kept as they were (new_catchment() never overwrites): ",
            paste(basename(kept), collapse = ", "))
  }
  set_catchment(folder, ...)
  message("Set up ", normalizePath(folder), ". Next:\n",
          if (!practice) {
            paste0("  1. Put the data in ", file.path(folder, "data"),
                   " (README.txt there says what).\n",
                   "  2. Fill in section 1 of inception.yml and rain.yml, and of site.yml to ",
                   "calibrate.\n")
          },
          "Open run.R in the folder and run it a part at a time, or call:\n",
          "  inception_report(\"", folder, "\")\n",
          "  review_rating(\"", folder, "\")\n",
          "  compare_rain(\"", folder, "\")\n",
          "  reach.utils::catchment_status(\"", folder, "\")")
  invisible(folder)
}

# run.R for a catchment folder: its template with the folder's name and full path filled in, so that
# it runs from anywhere.
.catchment_run_script <- function(folder) {
  path <- enc2utf8(normalizePath(folder, winslash = "/"))
  lines <- readLines(system.file("examples", "run.R", package = "flode"), encoding = "UTF-8",
                     warn = FALSE)
  lines <- sub("{{NAME}}", basename(path), lines, fixed = TRUE)
  sub("{{FOLDER}}", encodeString(path, quote = "\""), lines, fixed = TRUE)
}

# site.yml for a catchment folder: the short template (the settings most people set), with the
# rain taken from 1_rain rather than a file; for practice, filled in for the practice catchment
# of the rain part. The full list, each with its comment, is inst/examples/site.yml.
.catchment_site_yml <- function(practice) {
  template <- readLines(system.file("examples", "site_short.yml", package = "reach.hydro"),
                        warn = FALSE)
  fill <- c("  rain: rain.csv" = paste(
    "  # rain: not given, so the rain comes from 1_rain/handoff.yml beside this file,",
    "once compare_rain() has run"))
  if (practice) {
    fill <- c(fill,
      "  name:" = "  name: Practice Brook          # made-up data from new_catchment()",
      "  gauge:" = "  gauge: \"PRACTICE\"",
      "  area_km2:" = "  area_km2: 60                  # catchment area in square kilometres",
      "  step_hours:" = "  step_hours: 1                 # hourly data",
      "calibration:" = "calibration: [\"2010-10-01\", \"2011-12-31 23:00\"]",
      "validation:" = "validation: [\"2012-01-01\", \"2012-09-28 23:00\"]",
      "effort:" = "effort: quick                    # two years of practice data: a first look",
      "choices:" = "choices: auto")
  }
  for (key in names(fill)) {
    at <- which(startsWith(template, key))
    .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
    template[at] <- fill[[key]]
  }
  c(if (practice) {
    c("# Practice settings, made by new_catchment(practice = TRUE): ready to run once",
      "# compare_rain() has written 1_rain. The two years are short, so the calibration and",
      "# validation windows are too; for a real site use whole water years.")
  }, template)
}

# The folders in a new catchment's data folder.
.data_folders <- c("river_gauges", "rain_gauges", "catchment", "ratings", "hyrad", "models",
                   "photos")

# Writes rain.yml and the data folder, for new_catchment(). Returns the settings file's path, and
# the files kept because they were there already.
.write_rain_settings <- function(folder, practice) {
  data_dir <- file.path(folder, "data")
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  settings_file <- file.path(folder, "rain.yml")
  kept <- character(0)
  write_new <- function(path, lines) {
    if (file.exists(path)) kept <<- c(kept, path) else writeLines(lines, path)
  }
  # The short form: the full list of settings, with their comments, is examples/rain.yml.
  template <- readLines(system.file("examples", "rain_short.yml", package = "reach.forcing"),
                        warn = FALSE)
  if (practice) {
    site <- .rain_practice_data()
    stamp <- format(site$time, "%Y-%m-%d %H:%M:%S", tz = "UTC")
    series <- function(name, value) {
      write_new(file.path(data_dir, name),
                c("time,value", paste(stamp, format(round(value, 4), trim = TRUE), sep = ",")))
    }
    series("flow.csv", site$flow)
    series("pet.csv", site$pet)
    for (k in seq_len(nrow(site$gauges))) series(site$gauges$file[k], site$rain[[k]])
    write_new(file.path(data_dir, "boundary.csv"),
              c("x,y", paste(site$boundary$x, site$boundary$y, sep = ",")))
    gauge_lines <- sprintf("    - {name: %s, file: %s, x: %d, y: %d}", site$gauges$name,
                           site$gauges$file, site$gauges$x, site$gauges$y)
    fill <- list(
      "  area_km2:" = "  area_km2: 60              # made up: a 60 km2 square",
      "  step_hours:" = "  step_hours: 1             # hourly data",
      "  catchment_boundary:" = "  catchment_boundary: boundary.csv",
      "  period_from:" = sprintf("  period_from: \"%s\"", format(min(site$time), "%Y-%m-%d")),
      "  period_to:" = sprintf("  period_to: \"%s\"", format(max(site$time), "%Y-%m-%d")),
      "  gauge_source:" = "  gauge_source: files",
      "  gauges:" = c("  gauges:", gauge_lines))
    for (key in names(fill)) {
      at <- which(startsWith(template, key))
      .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
      # The example's own entries under gauges give way.
      drop <- if (key == "  gauges:") {
        seq(at + 1, length.out = sum(cumprod(startsWith(template[-seq_len(at)], "    - "))))
      }
      template <- c(template[seq_len(at - 1)], fill[[key]],
                    template[setdiff(seq(at + 1, length(template)), drop)])
    }
    template <- c("# Practice settings, made by new_catchment(practice = TRUE): ready to run.",
                  "# The data are made up. On purpose, Hill Farm's clock is three hours late and",
                  "# Church Green's funnel is blocked from October to December 2011.",
                  template, "", "# The averages built (the default is all that the inputs allow).",
                  "rain_methods: [thiessen, equal, idw, multiquadric]")
  } else {
    # Only in a new data folder: one in use is laid out as its owner likes.
    if (!length(list.files(data_dir))) {
      for (d in .data_folders) dir.create(file.path(data_dir, d), showWarnings = FALSE)
    }
    write_new(file.path(data_dir, "README.txt"), c(
      "Put the catchment's data here, then name each file in section 1 of ../inception.yml, and",
      "of ../rain.yml to compare rain. Give a file in a folder with its folder: hyrad/radar.csv.",
      "",
      "  river_gauges/  flow and level for each river gauge, if not from the API",
      "  rain_gauges/   rain for each rain gauge, if not from the API",
      "  catchment/     boundaries, FEH descriptors, the SAAR grid and the hypsometric curve",
      "  ratings/       the ratings export and the spot gaugings",
      "  hyrad/         HYRAD's radar rain and evaporation",
      "  models/        flows and levels from the models in use, and the performance testing table",
      "  photos/        pictures of the gauges",
      "",
      "The folders are only for tidiness: files straight in here work too.",
      "",
      "Each series is a CSV file of two columns, a date-time and a value, with a header row,",
      "such as",
      "  time,value",
      "  2015-10-01 00:00:00,0.2",
      "A CSV exported from WISKI works as it is.",
      "Times in UTC, at the start of each step. The modules find the columns and the date format.",
      "",
      "  flow.csv       river flow, m3/s",
      "  pet.csv        potential evaporation, mm per step",
      "  catchment.shp  the boundary (with its .dbf, .shx and .prj), or a CSV of x and y",
      "",
      "The rain gauges are downloaded from the EA Hydrology API by default (rain.yml says how),",
      "or given as files of your own, one a gauge, mm per step."))
  }
  write_new(settings_file, template)
  list(file = settings_file, kept = kept)
}

# rating.yml for a catchment folder: the template, filled in for the practice data when asked.
.catchment_rating_yml <- function(practice) {
  template <- readLines(system.file("examples", "rating.yml", package = "reach.rate"), warn = FALSE)
  if (!practice) return(template)
  fill <- c("  flow_file:" = "  flow_file: flow_15min.csv  # the practice flow at 15 minutes",
            "  stage_file:" = "  stage_file: stage.csv",
            "  gaugings_file:" = "  gaugings_file: gaugings.csv",
            "  ratings_file:" = "  ratings_file: ratings.csv")
  for (key in names(fill)) {
    at <- which(startsWith(template, key))
    .check(length(at) == 1, paste("The example rating settings have changed; cannot fill:", key))
    template[at] <- fill[[key]]
  }
  c("# Practice settings, made by new_catchment(practice = TRUE): ready to run. The data are",
    "# made up. On purpose, the gaugings above 0.8 m sit up to 12% above the rating in force.",
    template)
}

# inception.yml for a catchment folder: the template, filled in for the practice data when asked.
.catchment_inception_yml <- function(practice) {
  template <- readLines(system.file("examples", "inception.yml", package = "flode"), warn = FALSE)
  if (!practice) return(template)
  g <- .rain_practice_data()$gauges
  title <- c("Mill Lane", "Church Green", "Hill Farm", "West Moor")
  fill <- list(
    "  from_year:" = "  from_year: 2010",
    "  to_year:" = "  to_year: 2011",
    "  river_gauges:" = c(
      "  river_gauges:", "    - id: \"PRACTICE\"", "      name: Practice Bridge",
      "      river: Practice Brook", "      type: Flat V weir", "      datum: 21.4",
      "      x: 404000", "      y: 200200", "      flow_file: flow_15min.csv",
      "      level_file: stage.csv", "      descriptors_file: descriptors.csv", "      thresholds:",
      "        - {name: Large flood, flow: 5}",
      "        - {name: Flood alert, level: 0.7, target_area: \"000WAF000\", lead_hours: 4}",
      "        - {name: Flood warning, level: 0.9, target_area: \"000FWF000\", lead_hours: 2}",
      "      wiski_limbs:", "        - {from: 0.1, to: 0.8, C: 8, a: 0.1, n: 1.6}",
      "        - {from: 0.8, to: 999, C: 10.269, a: 0.1, n: 2.3}",
      "      gaugings_file: gaugings.csv"),
    "  rain_gauges:" = c("  rain_gauges:", sprintf(
      "    - {id: \"%s\", name: %s, file: %s, x: %d, y: %d}", g$name, title, g$file, g$x, g$y)),
    "  boundary_file:" = "  boundary_file: boundary.csv",
    "  radar_file:" = "  radar_file: radar_hyrad.csv",
    "  evaporation_file:" = "  evaporation_file: evaporation_hyrad.csv",
    "  ratings_file:" = "  ratings_file: ratings.csv",
    "  models:" = c("  models:", "    - name: PRACTICE_PDM", "      type: PDM",
                    "      river: Practice Brook", "      gauge: \"PRACTICE\"",
                    "      flow_file: model_flow.csv"))
  for (key in names(fill)) {
    at <- which(startsWith(template, key))
    .check(length(at) == 1, paste("The example settings have changed; cannot fill:", key))
    template <- append(template[-at], fill[[key]], at - 1L)
  }
  c("# Practice settings, made by new_catchment(practice = TRUE): ready to run. The data are made",
    "# up. On purpose, Hill Farm's clock is three hours late and Church Green's funnel is blocked",
    "# from October to December 2011.", template)
}

# Made-up FEH descriptors for the practice catchment, for inception_report().
.write_descriptors_practice <- function(data_dir) {
  path <- file.path(data_dir, "descriptors.csv")
  if (file.exists(path)) return(path)
  data.table::fwrite(data.frame(
    descriptor = c("AREA", "ALTBAR", "ASPBAR", "ASPVAR", "BFIHOST19", "FARL", "LDP", "SAAR",
                   "SPRHOST", "URBEXT2000"),
    value = c(60, 112, 145, 0.21, 0.46, 0.98, 14.2, 905, 34.6, 0.012)), path)
  character(0)
}

# For inception_report(): a run of a made-up model in use, the hourly flow 10% low and two hours
# late, and the catchment's rain and its daily evaporation as HYRAD would export them, the rain from
# radar that reads 8% low.
.write_models_practice <- function(data_dir) {
  site <- .rain_practice_data()
  n <- length(site$time)
  put <- function(name, lines) {
    path <- file.path(data_dir, name)
    if (file.exists(path)) return(path)
    writeLines(lines, path)
    character(0)
  }
  flow <- signif(0.9 * c(rep(site$flow[1L], 2L), site$flow[seq_len(n - 2L)]), 4)
  # Each hour's radar rain is out by about a quarter, and by 8% over the whole.
  noise <- reach.utils::with_seed(3, stats::rlnorm(n, -0.25^2 / 2, 0.25))
  radar <- 0.92 * site$catchment * noise
  part <- function(f) as.integer(format(site$time, f, tz = "UTC"))
  # The practice catchment's hourly evaporation, added up by the day from midnight.
  day <- as.Date(site$time, tz = "UTC")
  pet <- tapply(site$pet, day, sum)
  # On to 1 October, repeating the last day, so that it covers the report's last water year.
  days <- seq(min(day), as.Date("2012-10-01"), by = "day")
  pet <- c(pet, rep(pet[length(pet)], length(days) - length(pet)))
  c(put("model_flow.csv", c("time,flow", paste(
      format(site$time, "%Y-%m-%d %H:%M:%S", tz = "UTC"), flow, sep = ","))),
    put("radar_hyrad.csv", c(
      "Made-up data in the layout HYRAD exports", "Catchment: Practice Brook",
      "Year,Month,Day,Minutes,Date,Time,rainfall(mm)",
      sprintf("%d,%d,%d,%d,%s,%s,%.3f", part("%Y"), part("%m"), part("%d"), 60L * part("%H"),
              format(site$time, "%d/%m/%Y", tz = "UTC"), format(site$time, "%H:%M", tz = "UTC"),
              radar))),
    put("evaporation_hyrad.csv", c(
      "Made-up data in the layout HYRAD exports", "Catchment: Practice Brook",
      "Year,Month,Day,Minutes,Date,Time,evaporation(mmpday)",
      paste0(as.integer(format(days, "%Y")), ",", as.integer(format(days, "%m")), ",",
             as.integer(format(days, "%d")), ",0,", format(days, "%d/%m/%Y"), ",00:00,",
             sprintf("%.3f", pet)))))
}
