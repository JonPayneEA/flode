# =============================================================================
# Tool: use_inception
# Description: Hands what the inception found to run_catchment(): the series as decided, and the
#              settings of rain.yml, rating.yml and site.yml that nobody has set yet
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: what inception_report() returned, or a catchment's folder
# Outputs: a table of what would change; when asked, the settings files and data/from_inception/
# Dependencies: reach.utils, reach.hydro, reach.forcing, reach.rate (their settings files)
# =============================================================================

#' Give the inception report's settings to `run_catchment()`
#'
#' Fills in `rain.yml`, `rating.yml` and `site.yml` from what [inception_report()] read and drafted, so
#' that [run_catchment()] starts where the inception stopped. It only shows what it would change
#' until you give `write = TRUE`.
#'
#' **What it sets.** The gauge, its area and the time step; the flow, level, evaporation, boundary,
#' gaugings and ratings files; the rain gauges and their positions; the period; the years to
#' calibrate and check on; thresholds given as a flow; and the highest flow gauged.
#'
#' **What it leaves.** A value that you have changed from the one [new_catchment()] wrote is kept, and
#' the table says so. A value that this function wrote is its own to change, so run it again
#' after a new report.
#'
#' **The series.** `rain.yml` has no place for a clock put right or a spell left out, so the rain is
#' written with inception.yml's decisions already made, one file a gauge, in `data/from_inception/`.
#' The flow there has the quality code the report gave each reading. The gauges' own files
#' are not touched. All are on one step: 15 minutes if the flow and rain both are, or else an hour.
#'
#' The SAAR factors that `saar_file` or `catchment_saar` gives the gauges are not handed over:
#' [reach.forcing::compare_rain()] has its own correction, `lta_correction`.
#'
#' @param x What [inception_report()] returned, or a catchment's folder, whose report is then run.
#' @param gauge The river gauge to calibrate, by its name or its ID. Needed only where the report has
#'   more than one: a folder's later modules are for one gauge.
#' @param write `TRUE` to write the files. `FALSE`, the default, changes nothing.
#' @return A `flode_hand_over`, invisibly when written: a data frame with a row for each setting: its
#'   `file`, `setting`, value `now` and `proposed`, and `action`, one of `"set"`, `"same"` or `"keep"`.
#' @seealso [inception_report()], [run_catchment()], [set_catchment()]
#' @export
#' @examples
#' \donttest{
#' folder <- file.path(tempdir(), "hand_over_example")
#' new_catchment(folder, practice = TRUE)
#' x <- inception_report(folder)
#' use_inception(x)   # the practice settings are filled in already, so most are kept
#' }
use_inception <- function(x, gauge = NULL, write = FALSE) {
  .check(isTRUE(write) || isFALSE(write), "write must be TRUE or FALSE")
  if (is.character(x)) x <- inception_report(x)
  .check(inherits(x, "flode_inception"), "x must be what inception_report() returned, or a folder")
  h <- .hand_over_of(x$approach$hand_over, gauge)
  folder <- attr(x, "folder")
  files <- file.path(folder, c("rain.yml", "rating.yml", "site.yml"))
  .check(all(file.exists(files)), paste0(
    "There is no ", .and(basename(files)[!file.exists(files)]), " in ", folder,
    ". new_catchment() on that folder adds what is missing."))
  data <- .hand_over_data(folder)
  into <- file.path(data, "from_inception")
  made <- .hand_over_files(h, data)
  wanted <- .hand_over_settings(h, made$names)
  templates <- .hand_over_templates(files[[3L]])
  record <- file.path(into, "settings.csv")
  before <- if (file.exists(record)) {
    as.data.frame(data.table::fread(record, colClasses = "character"))
  }
  table <- do.call(rbind, lapply(names(wanted), function(n) {
    .hand_over_compare(n, file.path(folder, paste0(n, ".yml")), wanted[[n]], templates[[n]],
                       if (!is.null(before)) before[before$file == paste0(n, ".yml"), ])
  }))
  if (write) {
    dir.create(into, recursive = TRUE, showWarnings = FALSE)
    for (n in names(made$write)) data.table::fwrite(made$write[[n]], file.path(into, n))
    for (n in names(made$copy)) file.copy(made$copy[[n]], file.path(into, n), overwrite = TRUE)
    for (n in names(wanted)) {
      set <- table$setting[table$file == paste0(n, ".yml") & table$action == "set"]
      .set_all(file.path(folder, paste0(n, ".yml")), wanted[[n]][set], n)
    }
    # What is this function's to change next time.
    own <- table$action == "set" | (table$action == "same" & paste(table$file, table$setting) %in%
                                      paste(before$file, before$setting))
    data.table::fwrite(data.frame(file = table$file, setting = table$setting,
                                  value = table$proposed)[own, ], record)
  }
  placed <- is.finite(made$names$gauges$x) & is.finite(made$names$gauges$y)
  out <- structure(table, class = c("flode_hand_over", "data.frame"), folder = folder,
                   written = write, no_position = made$names$gauges$name[!placed],
                   first = h$first)
  if (write) {
    print(out)
    invisible(out)
  } else {
    out
  }
}

.hand_over_of <- function(all, gauge) {
  .check(length(all) > 0L, paste("The report drafted no approach, so there is nothing to hand over.",
                                 "x$left_out says why"))
  if (is.null(gauge)) {
    .check(length(all) == 1L, paste0("Say which gauge to calibrate, gauge = one of: ",
                                     paste(names(all), collapse = ", ")))
    return(all[[1L]])
  }
  .check(is.character(gauge) && length(gauge) == 1L, "gauge must be one gauge's name or ID")
  ids <- vapply(all, function(h) h$gauge$id, "")
  k <- which(names(all) == gauge | ids == gauge)
  .check(length(k) == 1L, paste0("There is no draft for ", gauge, ". There is for: ",
                                 paste(names(all), collapse = ", ")))
  all[[k]]
}

# The one data folder that the three files share.
.hand_over_data <- function(folder) {
  given <- c(.settings_of(file.path(folder, "rain.yml"))$data_folder,
             .settings_of(file.path(folder, "rating.yml"))$data_folder,
             .settings_of(file.path(folder, "site.yml"))$folder)
  .check(length(unique(given)) == 1L,
         "rain.yml, rating.yml and site.yml must name one data folder between them")
  .inception_path(folder, given[1L])
}

# The files to write, by name; those to copy; and what each setting is to call them.
.hand_over_files <- function(h, data) {
  g <- h$gauge
  s <- h$series
  dated <- function(d, name = "value") {
    out <- data.frame(time = format(d$time, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    out[[name]] <- signif(d$value, 7)
    if (!is.null(d$quality)) out$quality <- d$quality
    out
  }
  gauge_file <- function(id) paste0("rain_", .file_id(id), ".csv")
  rain <- h$rain_gauges[match(names(s$gauges), h$rain_gauges$name), ]
  # The rating is checked on 15-minute data, whatever step the rain is at.
  finer <- g$flow$step < s$step
  write <- c(
    list("flow.csv" = dated(s$flow)),
    if (finer) list("flow_as_recorded.csv" = dated(g$flow$data)),
    if (!is.null(g$level$data)) list("level.csv" = dated(g$level$data)),
    if (!is.null(s$pet)) list("evaporation.csv" = dated(s$pet)),
    stats::setNames(lapply(s$gauges, dated), gauge_file(rain$id)))
  here <- function(n) file.path("from_inception", n)
  copy <- list()
  # A file in the data folder is named where it is; one from elsewhere is copied there.
  name_of <- function(path) {
    if (is.null(path)) return(NULL)
    full <- normalizePath(path, winslash = "/")
    root <- paste0(sub("/$", "", normalizePath(data, winslash = "/", mustWork = FALSE)), "/")
    if (startsWith(full, root)) return(substring(full, nchar(root) + 1L))
    parts <- if (grepl("[.]shp$", full, ignore.case = TRUE)) {
      list.files(dirname(full), full.names = TRUE)
    } else {
      full
    }
    stem <- function(p) sub("[.].*$", "", basename(p))
    parts <- parts[stem(parts) == stem(full)]
    copy[basename(parts)] <<- parts
    here(basename(full))
  }
  names <- list(
    flow = here("flow.csv"), flow_rating = here(if (finer) "flow_as_recorded.csv" else "flow.csv"),
    level = if (!is.null(g$level$data)) here("level.csv"),
    pet = if (!is.null(s$pet)) here("evaporation.csv"),
    boundary = name_of(h$boundary_file), gaugings = name_of(g$gaugings_file),
    ratings = name_of(h$ratings_file),
    gauges = data.frame(name = rain$name, file = here(gauge_file(rain$id)), x = rain$x, y = rain$y))
  list(write = write, copy = copy, names = names)
}

# The settings files as new_catchment() writes them, to tell a value someone has set from one it came
# with. The practice catchment comes with its own, which are nobody's choice either.
.hand_over_templates <- function(site_file) {
  practice <- startsWith(readLines(site_file, n = 1L, warn = FALSE), "# Practice settings")
  rain <- if (isTRUE(practice)) {
    folder <- tempfile("practice-")
    on.exit(unlink(folder, recursive = TRUE), add = TRUE)
    .write_rain_settings(folder, TRUE)
    file.path(folder, "rain.yml")
  } else {
    system.file("examples", "rain_short.yml", package = "reach.forcing")
  }
  list(rain = readLines(rain, warn = FALSE), rating = .catchment_rating_yml(isTRUE(practice)),
       site = .catchment_site_yml(isTRUE(practice)))
}

# What each settings file should say. A setting with nothing to say is left out.
.hand_over_settings <- function(h, files) {
  g <- h$gauge
  s <- h$series
  stamp <- function(t) format(t, "%Y-%m-%d %H:%M", tz = "UTC")
  period <- c(s$flow$time[1L], s$flow$time[nrow(s$flow)] + s$step)
  one <- function(pairs) if (length(pairs) == 1L) pairs[[1L]] else pairs
  flows <- if (!is.null(g$thresholds)) g$thresholds[g$thresholds$record == "flow", ]
  area <- signif(h$area_km2, 5)
  gauges <- files$gauges
  station <- if (!is.null(files$ratings)) .first_of(g$rating_station_id[!is.na(g$rating_station_id)],
                                                   NULL)
  given <- list(
    rain = list(
      area_km2 = area, step_hours = s$step / 3600, catchment_boundary = files$boundary,
      flow_file = files$flow, pet_file = files$pet, period_from = stamp(period[1L]),
      period_to = stamp(period[2L]), gauge_source = "files",
      gauges = lapply(seq_len(nrow(gauges)), function(k) as.list(gauges[k, ]))),
    rating = list(
      flow_file = files$flow_rating, step_hours = g$flow$step / 3600, stage_file = files$level,
      gaugings_file = files$gaugings, ratings_file = files$ratings,
      rating_station_id = if (length(station)) station),
    site = list(
      name = g$name, gauge = g$id, area_km2 = area, step_hours = s$step / 3600, flow = files$flow,
      pet = files$pet,
      calibration = if (!is.null(h$plan)) one(h$plan$calibration),
      validation = if (!is.null(h$plan)) one(h$plan$validation),
      thresholds = if (NROW(flows)) {
        lapply(seq_len(nrow(flows)), function(k) {
          list(name = flows$name[k], value = flows$value[k])
        })
      },
      highest_gauged_m3s = if (!is.null(h$top_flow)) signif(h$top_flow, 4)))
  lapply(given, function(v) Filter(Negate(is.null), v))
}

# A settings file, flat: a group's name is only a heading, as reach.utils::read_flat_yaml() has it.
.settings_of <- function(file) {
  # YAML 1.1 reads the y of a gauge's position as true.
  raw <- yaml::read_yaml(file, handlers = list("bool#yes" = function(v) {
    if (v %in% c("y", "Y")) v else TRUE
  }))
  heads <- vapply(raw, function(v) {
    is.list(v) && length(v) > 0L && !is.null(names(v)) && all(nzchar(names(v)))
  }, logical(1))
  c(raw[!heads], unlist(unname(raw[heads]), recursive = FALSE))
}

.set_all <- function(file, values, which) {
  groups <- if (which == "site") reach.hydro::site_setting_groups()
  for (key in names(values)) {
    group <- if (which == "site" && nzchar(groups[[key]])) groups[[key]]
    reach.utils::set_yaml_setting(file, key, values[[key]], group = group)
  }
}

# Each setting now, as proposed, and what to do: "set" it, "keep" what someone has changed, or
# nothing, as it is the "same". `ours` holds what this function wrote before.
.hand_over_compare <- function(which, file, wanted, template, ours) {
  # Each as the file would be read back, so that 1 and 1.0 are no change.
  try_out <- tempfile(fileext = ".yml")
  on.exit(unlink(try_out))
  said <- function(v) {
    vapply(names(wanted), function(k) trimws(yaml::as.yaml(v[[k]], indent.mapping.sequence = TRUE)), "")
  }
  now <- said(.settings_of(file))
  writeLines(template, try_out)
  was <- said(.settings_of(try_out))
  .set_all(try_out, wanted, which)
  new <- said(.settings_of(try_out))
  mine <- if (NROW(ours)) {
    ours$value[match(names(wanted), ours$setting)]
  } else {
    rep(NA_character_, length(wanted))
  }
  free <- now == was | (!is.na(mine) & now == mine)
  data.frame(file = paste0(which, ".yml"), setting = names(wanted), now = unname(now),
             proposed = unname(new),
             action = unname(ifelse(now == new, "same", ifelse(free, "set", "keep"))))
}

#' @export
print.flode_hand_over <- function(x, ...) {
  written <- attr(x, "written")
  short <- function(v) {
    # A list of gauges or thresholds is told by their names.
    v <- vapply(v, function(one) {
      named <- regmatches(one, gregexpr("(?<=name: )[^\n]+", one, perl = TRUE))[[1L]]
      if (length(named)) paste(named, collapse = ", ") else gsub("['\"]", "", gsub("\\s+", " ", one))
    }, "", USE.NAMES = FALSE)
    v[v %in% c("~", "null", "{}", "[]", "")] <- "nothing"
    ifelse(nchar(v) > 60L, paste0(substr(v, 1L, 57L), "..."), v)
  }
  say <- function(action, title, line) {
    rows <- x[x$action == action, ]
    if (!nrow(rows)) return()
    cat(title, "\n", sep = "")
    cat(paste0("  ", rows$file, "  ", rows$setting, ": ", line(rows), "\n"), sep = "")
  }
  say("set", if (written) "Set" else "Would set", function(r) short(r$proposed))
  say("keep", "Kept, as you have set it", function(r) {
    paste0(short(r$now), " (the inception has ", short(r$proposed), ")")
  })
  if (any(x$action == "same")) cat(sum(x$action == "same"), "already the same.\n")
  if (length(attr(x, "no_position"))) {
    cat("No position for ", .and(attr(x, "no_position")), ", so the rain can only be averaged ",
        "equally. Give each its x and y in inception.yml.\n", sep = "")
  }
  if (length(attr(x, "first"))) {
    cat("Before you calibrate: ", .lower(paste(attr(x, "first"), collapse = "; ")), ".\n", sep = "")
  }
  cat(if (written) {
    paste0("Next: run_catchment(\"", attr(x, "folder"), "\")\n")
  } else if (any(x$action == "set")) {
    "Nothing is written yet: add write = TRUE.\n"
  })
  invisible(x)
}
