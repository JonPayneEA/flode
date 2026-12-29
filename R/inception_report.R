# =============================================================================
# Tool: inception_report
# Description: The report that opens a model build: a catchment's gauges, their records,
#              the catchment rain, the rating and the largest floods, from one settings file
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: a catchment's folder (new_catchment()) with inception.yml
# Outputs: inception/: report.html, summary.md, tables/, pdm/ and cache/
# Dependencies: reach.io, reach.viz, reach.forcing, reach.basin, reach.rate, reach.utils
# =============================================================================

#' Write a catchment's inception report
#'
#' The first look at a catchment before its PDM is built: what its gauges hold and how full they
#' are, each water year of flow, level and rain, whether the rain gauges agree, how much each
#' stands for, whether the rating's limbs meet and give the flow in the archive, and the largest
#' floods. It reads `inception.yml` from the catchment's folder, which [new_catchment()] puts
#' there, and downloads what it needs from the EA Hydrology API.
#'
#' It covers rainfall-runoff models: one flow station, the rain on the catchment above it, and the
#' files PDM for PCs reads. It does not cover river network models.
#'
#' Nothing in the settings is required beyond the years and one gauge. A section with nothing to
#' work on is left out, and the report says which and why.
#'
#' **Flags.** They point at things to look into; none stops a run or changes the data. The report
#' flags a record with less than `min_coverage` of its readings; rain below zero; a rain gauge that
#' recorded none while the others averaged 50 mm or more, as a blocked one does; a gauge with no
#' full year, or no Thiessen weight; limbs that do not meet; levels outside the rating; and later
#' ratings in the export that could not be used.
#'
#' **Catchment rain.** With a boundary, the gauges are weighted by Thiessen polygon, and adjusted
#' for average annual rain (SAAR) if every gauge and the catchment have one. Without, they are
#' averaged equally. At a step where some gauges are missing the rest share the weight; where all
#' are missing the rain is missing.
#'
#' **What is left.** `inception/` holds `report.html`, one file with every chart in it;
#' `report.md` and `summary.md`; each table as a CSV in `tables/`; and, in `pdm/`, the flow, level
#' and catchment rain in the layout PDM for PCs reads, with the record around each of the largest
#' floods in `pdm/events/`. Downloads are kept in `cache/` once a period has ended, so running it
#' again is quick. Delete a file there to download it afresh.
#'
#' The performance testing table, the ratings export and SAAR values may be restricted. The report
#' shows some of what they hold, so share it as you would share them.
#'
#' @param folder A catchment's folder holding `inception.yml`.
#' @return A `flode_inception` list, invisibly: `coverage`, `annual_rain`, `weights` (a
#'   [reach.basin::FlodeGaugeWeights], or `NULL`), `catchment_rain` (a data frame of `time` and
#'   `rain_mm`), `limb_joins`, `comparison` ([reach.rate::compare_rated_flow()]'s result), `events`,
#'   `left_out` (the sections left out, each with why), `flags` and `report` (the report's path).
#'   Anything not worked out is `NULL`.
#' @seealso [new_catchment()]; [run_catchment()] for the modelling that follows.
#' @export
#' @examples
#' \donttest{
#' folder <- file.path(tempdir(), "inception_example")
#' new_catchment(folder, practice = TRUE)
#' x <- inception_report(folder)   # made-up data, so nothing is downloaded
#' x
#' }
inception_report <- function(folder) {
  .check(is.character(folder) && length(folder) == 1L && dir.exists(folder),
         "folder must be a catchment's folder that exists")
  s <- .inception_settings(folder)
  name <- basename(normalizePath(folder))
  period <- .inception_period(s$from_year, s$to_year)
  .check(period$start < period$end, "from_year has not started yet")
  dir.create(s$output_folder, recursive = TRUE, showWarnings = FALSE)
  cache <- file.path(s$output_folder, "cache")

  message("Reading the flow station")
  river <- .inception_river(s, period, cache)
  message("Reading the rain gauges")
  gauges <- s$rain_gauges
  rain <- if (!is.null(gauges)) .inception_rain(gauges, period, cache)
  from_api <- c(if (is.null(s$flow_file) || is.null(s$level_file)) s$river_station,
                gauges$id[is.na(gauges$file)])
  stations <- .inception_stations(from_api)

  message("Writing the report")
  parts <- list(
    coverage = .part_coverage(river, rain, stations, s),
    years = .part_years(river, rain, s),
    rain = .part_rain(rain, s),
    weights = .part_weights(rain, stations, s),
    rating = .part_rating(river, s),
    events = .part_events(s)
  )
  exported <- .inception_exports(river, rain, parts, s)

  flags <- as.character(unlist(lapply(parts, `[[`, "flags"), use.names = FALSE))
  left_out <- unlist(lapply(unname(parts), `[[`, "left_out"))
  years <- reach.utils::water_year_label(unique(c(s$from_year, s$to_year)))
  title <- paste("Inception report:", gsub("_", " ", name))
  blocks <- c(
    list(reach.utils::report_heading(title, 1L),
         reach.utils::in_summary(reach.utils::report_text(paste0(
           "Water years ", paste(years, collapse = " to "), ", each from 09:00 GMT on 1 October. ",
           if (!period$finished) "The last is still running. ",
           "Times are in GMT."))),
         reach.utils::report_heading("What to look into")),
    if (length(flags)) {
      lapply(flags, function(f) reach.utils::in_summary(reach.utils::report_alert(f, FALSE)))
    } else {
      list(reach.utils::in_summary(reach.utils::report_alert("Nothing was flagged.", TRUE)))
    },
    if (length(left_out)) {
      list(reach.utils::report_heading("What is left out"),
           reach.utils::in_summary(
             reach.utils::report_list(paste0(names(left_out), ": ", left_out))))
    },
    unlist(lapply(unname(parts), `[[`, "blocks"), recursive = FALSE),
    exported$blocks
  )
  report <- reach.utils::write_report(blocks, s$output_folder, title, summary = "summary.md")
  tables <- list(coverage = parts$coverage$coverage, annual_rain = parts$rain$annual,
                 gauge_weights = parts$weights$table, limb_joins = parts$rating$joins,
                 largest_events = parts$events$events)
  .inception_tables(tables, file.path(s$output_folder, "tables"))

  out <- structure(
    list(coverage = tables$coverage, annual_rain = tables$annual_rain,
         weights = parts$weights$weights, catchment_rain = exported$catchment_rain,
         limb_joins = tables$limb_joins, comparison = parts$rating$comparison,
         events = tables$largest_events, left_out = left_out, flags = flags, report = report),
    class = "flode_inception", name = name)
  message("Written: ", report)
  invisible(out)
}

#' @export
print.flode_inception <- function(x, ...) {
  cat("Inception report: ", attr(x, "name"), "\n", sep = "")
  if (length(x$flags)) {
    cat("To look into:\n", paste0("  - ", x$flags, "\n"), sep = "")
  } else {
    cat("Nothing was flagged.\n")
  }
  if (length(x$left_out)) {
    cat("Left out:\n", paste0("  - ", names(x$left_out), ": ", x$left_out, "\n"), sep = "")
  }
  cat("Report: ", x$report, "\n", sep = "")
  invisible(x)
}

# Each table as a CSV; one from an earlier run that this one did not make is removed.
.inception_tables <- function(tables, folder) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (n in names(tables)) {
    file <- file.path(folder, paste0(n, ".csv"))
    if (is.null(tables[[n]])) unlink(file) else data.table::fwrite(tables[[n]], file)
  }
}

# The flow and level: each a series, or NULL with why.
.inception_river <- function(s, period, cache) {
  read <- function(parameter, file) {
    if (is.null(file) && is.null(s$river_station)) return(list(why = "no river_station or file"))
    .inception_series(s$river_station, file, parameter, period, cache)
  }
  got <- list(flow = read("flow", s$flow_file), level = read("level", s$level_file))
  name <- if (is.null(s$river_station)) "Flow station" else s$river_station
  for (p in names(got)) {
    if (is.null(got[[p]]$data)) next
    got[[p]]$coverage <- .inception_coverage(name, p, got[[p]], period)
    readings <- data.frame(dateTime = got[[p]]$data$time, value = got[[p]]$data$value)
    got[[p]]$series <- reach.utils::hydro_series(readings, p)
  }
  got
}

# A chart block that prints a ggplot when the report is written.
.inception_chart <- function(name, make, caption, height = 4.5) {
  reach.utils::report_figure(name, function() print(make()), caption, width = 9, height = height)
}

# The height of a chart with a panel for each water year, three across.
.years_height <- function(s) 1.6 + 2.1 * ceiling((s$to_year - s$from_year + 1) / 3)

.part_coverage <- function(river, rain, stations, s) {
  table <- rbind(river$flow$coverage, river$level$coverage, rain$coverage)
  rownames(table) <- NULL
  low <- table[table$readings_pct < 100 * s$min_coverage, ]
  flags <- if (nrow(low)) {
    sprintf("%s %s has %.1f%% of its readings.", low$station, low$record, low$readings_pct)
  }
  below <- rain$below[rain$below > 0]
  if (length(below)) {
    flags <- c(flags, sprintf("%s has %d rain readings below zero, taken as missing.",
                              names(below), as.integer(below)))
  }
  left <- c(Flow = river$flow$why, Level = river$level$why)
  if (length(rain$missing)) {
    left <- c(left, stats::setNames(rain$missing, paste("Rain gauge", names(rain$missing))))
  }
  list(
    coverage = table, flags = flags, left_out = left,
    blocks = list(
      reach.utils::report_heading("Gauges and records"),
      if (!is.null(stations)) {
        reach.utils::report_table(stations, "The stations, as the EA Hydrology API has them",
                                  digits = 7L)
      },
      if (!is.null(table)) reach.utils::report_table(table, "How full each record is"),
      if (!is.null(table)) {
        reach.utils::report_note("Readings the supplier marks Suspect or Estimated are used. Run",
                                 "reach.io::promote_to_silver() for the full quality checks.")
      }))
}

.part_years <- function(river, rain, s) {
  charts <- list()
  labels <- c(flow = "Flow (m3/s)", level = "Level (m)")
  for (p in names(labels)) {
    if (is.null(river[[p]]$series)) next
    charts[[p]] <- local({
      which <- p
      .inception_chart(paste0("years_", which), function() {
        reach.viz::plot_water_years(river[[which]]$series, y_label = labels[[which]],
                                    thresholds = s[[paste0(which, "_thresholds")]],
                                    from_year = s$from_year, to_year = s$to_year)
      }, paste("Each water year's", which, "at the station"), .years_height(s))
    })
  }
  # A bar for each 15 minutes would be too fine to see, so rain is by day.
  daily <- .inception_daily(rain)
  for (g in colnames(daily$rain)) {
    charts[[paste0("rain_", g)]] <- local({
      gauge <- g
      .inception_chart(paste0("years_rain_", match(gauge, colnames(daily$rain))), function() {
        d <- data.frame(dateTime = daily$day, value = daily$rain[, gauge])
        reach.viz::plot_water_years(data.table::as.data.table(d), style = "bars",
                                    y_label = "Daily rain (mm)", from_year = s$from_year,
                                    to_year = s$to_year)
      }, paste("Each water year's daily rain at", gauge), .years_height(s))
    })
  }
  if (!length(charts)) return(list())
  list(blocks = c(list(reach.utils::report_heading("Water years"),
                       reach.utils::report_text(
                         "A line breaks where readings are missing. Rain is by the day, from",
                         "09:00; a day with any reading missing has no bar.")),
                  unname(charts)))
}

# Rain by the day from 09:00 GMT. A day with a step missing is missing.
.inception_daily <- function(rain) {
  if (is.null(rain$rain)) return(NULL)
  day <- as.integer((as.numeric(rain$time) - 9 * 3600) %/% 86400)
  days <- unique(day)
  daily <- rowsum(rain$rain, day, reorder = FALSE)
  full <- tabulate(match(day, days)) == 86400 / rain$step
  daily[!full, ] <- NA
  list(day = as.Date(days, origin = "1970-01-01"), rain = daily)
}

.part_rain <- function(rain, s) {
  if (is.null(rain$rain)) {
    why <- if (is.null(rain)) "no rain_gauges in inception.yml" else "no gauge could be read"
    return(list(left_out = c("Rain" = why)))
  }
  annual <- reach.forcing::average_annual_rain(rain$rain, rain$time, min_coverage = s$min_coverage)
  saar <- rain$gauges$saar[match(annual$gauge, rain$gauges$name)]
  if (any(!is.na(saar))) annual <- cbind(annual, saar_mm = saar, ratio = annual$average_mm / saar)
  none <- annual$gauge[annual$years == 0]
  flags <- if (length(none)) {
    sprintf("%s has no year with %g%% of its readings, so no average annual rain.", none,
            100 * s$min_coverage)
  }
  daily <- .inception_daily(rain)
  flags <- c(flags, .inception_dry_flags(daily))
  double <- if (ncol(rain$rain) > 1L) .inception_double_mass(daily, rain$gauges$name)
  list(
    annual = annual, flags = flags,
    left_out = if (is.null(double)) c("Double mass" = "it needs two rain gauges or more"),
    blocks = c(
      list(reach.utils::report_heading("Rain"),
           .inception_chart("cumulative_rain", function() {
             long <- data.table::data.table(
               dateTime = rep(daily$day, ncol(daily$rain)), value = as.vector(daily$rain),
               gauge = rep(colnames(daily$rain), each = nrow(daily$rain)))
             reach.viz::plot_cumulative_rain(long, site_col = "gauge", from_year = s$from_year,
                                             to_year = s$to_year)
           }, "Rain added up through each water year", .years_height(s)),
           reach.utils::report_note("Lines that part company show a gauge that catches more or",
                                    "less than the others, or one with readings missing."),
           reach.utils::report_table(annual, "Average annual rain, over the years full enough"),
           reach.utils::report_note(
             "The standard error is how far the average could be out because the record is short.",
             if (any(!is.na(saar))) {
               paste("ratio is the gauge's average over its SAAR: a short record can differ from",
                     "SAAR because the years were wet or dry, so compare the gauges with",
                     "each other.")
             })),
      if (!is.null(double)) {
        c(list(reach.utils::report_heading("Double mass", 3L)), double,
          list(reach.utils::report_note(
            "Each gauge against the mean of the others, over the days that all have. A straight",
            "line means they kept pace. A bend marks when one of them changed.")))
      }))
}

# A gauge that recorded nothing for a run of days while the others averaged `least_mm` or more. A
# day with readings missing ends the run.
.inception_dry_flags <- function(daily, least_mm = 50) {
  gauges <- colnames(daily$rain)
  if (length(gauges) < 2L) return(NULL)
  as_said <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
  unlist(lapply(gauges, function(g) {
    dry <- daily$rain[, g] %in% 0
    others <- rowMeans(daily$rain[, gauges != g, drop = FALSE], na.rm = TRUE)
    others[!is.finite(others)] <- 0
    run <- cumsum(c(TRUE, dry[-1] != dry[-length(dry)]))
    missed <- tapply(ifelse(dry, others, 0), run, sum)
    vapply(names(missed)[missed >= least_mm], function(r) {
      days <- daily$day[run == as.integer(r)]
      sprintf("%s recorded no rain from %s to %s, while the others averaged %.0f mm.", g,
              as_said(days[1]), as_said(days[length(days)]), missed[[r]])
    }, character(1), USE.NAMES = FALSE)
  }))
}

# Each gauge's daily rain against the mean of the others.
.inception_double_mass <- function(daily, gauges) {
  series <- lapply(stats::setNames(gauges, gauges), function(g) {
    d <- data.frame(dateTime = as.POSIXct(daily$day), value = daily$rain[, g])
    reach.utils::hydro_series(d, "rainfall", "daily")
  })
  # With two gauges, each against the other is one chart twice.
  lapply(if (length(gauges) == 2L) 1L else seq_along(gauges), function(k) {
    others <- if (length(gauges) == 2L) gauges[-k] else "Mean of the others"
    .inception_chart(paste0("double_mass_", k), function() {
      suppressMessages(reach.io::double_mass_plot(
        unname(series[-k]), series[[k]], output_units = "mm", weights_mode = "normalised",
        weights_x = rep(1, length(gauges) - 1L), title = gauges[k],
        label_x = paste(others, "(mm)"), label_y = paste(gauges[k], "(mm)")))
    }, paste("Double mass:", gauges[k]), 5)
  })
}

.part_weights <- function(rain, stations, s) {
  if (is.null(rain$rain)) return(list())
  blocks <- list(reach.utils::report_heading("Gauge weights"))
  left <- character(0)
  flags <- character(0)
  g <- rain$gauges
  at <- match(g$id, stations$id)
  easting <- ifelse(is.na(g$x) & !is.null(stations), stations$easting[at], g$x)
  northing <- ifelse(is.na(g$y) & !is.null(stations), stations$northing[at], g$y)
  weights <- NULL
  table <- NULL
  if (is.null(s$boundary_file)) {
    left <- c("Thiessen weights" = "no boundary_file, so the gauges are averaged equally")
  } else if (any(!is.finite(easting) | !is.finite(northing))) {
    left <- c("Thiessen weights" = paste("no position for", paste(
      g$name[!is.finite(easting) | !is.finite(northing)], collapse = ", ")))
  } else {
    boundary <- reach.forcing::read_boundary(s$boundary_file)
    weights <- suppressMessages(reach.basin::thiessen_weights(
      data.frame(notation = g$name, easting = easting, northing = northing), boundary))
    none <- names(weights)[as.numeric(weights) == 0]
    if (length(none)) {
      flags <- sprintf("%s has no weight: another gauge is nearer to all of the catchment.", none)
    }
    if (!is.null(s$catchment_saar) && !anyNA(g$saar)) {
      weights <- reach.basin::saar_adjusted_weights(
        weights, data.frame(notation = g$name, saar = g$saar), s$catchment_saar)
    } else {
      left <- c("SAAR adjustment" = "it needs catchment_saar and a saar for every gauge")
    }
    table <- data.frame(gauge = names(weights), weight = as.numeric(weights))
    if (length(weights@factors)) table$factor <- as.numeric(weights@factors)
    area <- attr(boundary, "area_km2")
    blocks <- c(blocks, list(
      reach.utils::report_table(table, sprintf("Thiessen weights over the catchment, %.1f km2",
                                               area)),
      if (length(weights@factors)) {
        reach.utils::report_note("factor multiplies a gauge's rain, for a gauge drier or wetter",
                                 "over the long term than the catchment.")
      }))
  }
  if (is.null(s$hypsometric_file) || anyNA(g$elevation)) {
    left <- c(left, "Hypsometric curve" = if (is.null(s$hypsometric_file)) {
      "no hypsometric_file"
    } else {
      "it needs an elevation for every gauge"
    })
  } else {
    curve <- as.data.frame(data.table::fread(s$hypsometric_file))
    at_height <- data.frame(notation = g$name, elevation = g$elevation)
    by_height <- reach.basin::elevation_weights(at_height, curve)
    by_height <- data.frame(gauge = names(by_height), weight_by_elevation = as.numeric(by_height))
    table <- if (is.null(table)) by_height else merge(table, by_height, by = "gauge", sort = FALSE)
    blocks <- c(blocks, list(
      .inception_chart("hypsometric_curve", function() {
        reach.basin::plot_hypsometric_curve(curve, at_height)
      }, "How the gauges sample the catchment's heights"),
      reach.utils::report_table(by_height, "Weights by elevation band, for comparison")))
  }
  if (length(blocks) == 1L) blocks <- list()
  list(weights = weights, table = table, flags = flags, left_out = left, blocks = blocks)
}

.part_rating <- function(river, s) {
  got <- tryCatch(.inception_rating(s), error = function(e) conditionMessage(e))
  if (is.null(got)) got <- "no ratings_file or rating_limbs"
  if (is.character(got)) return(list(left_out = c("Rating" = got)))
  rating <- got$rating
  table <- as.data.frame(rating@table)[c("lower_level", "upper_level", "C", "a", "n")]
  joins <- as.data.frame(reach.rate::check_limb_continuity(rating))
  apart <- joins[!joins$continuous, ]
  flags <- if (nrow(apart)) {
    sprintf("The rating's limbs do not meet at %.3g m: the flow steps by %+.3g m3/s (%+.1f%%).",
            apart$stage_m, apart$gap_cms, 100 * apart$gap_rel)
  }
  if (length(got$unused)) {
    flags <- c(flags, paste0("The rating may not be the latest. The export has others that could ",
                             "not be used: ", paste(got$unused, collapse = "; "), "."))
  }
  # An open top limb runs to 999 m: draw it a little past the highest level instead.
  drawn <- data.table::as.data.table(table)
  top <- nrow(drawn)
  highest <- max(river$level$data$value, drawn$lower_level[top], na.rm = TRUE)
  if (drawn$upper_level[top] >= 999) {
    data.table::set(drawn, i = top, j = "upper_level", value = 1.1 * highest + 0.1)
  }
  shown <- table
  shown$upper_level[shown$upper_level >= 999] <- NA
  blocks <- list(
    reach.utils::report_heading("Rating"),
    reach.utils::report_text(paste0("Q = C (h - a)^n, from ", got$from, ".")),
    reach.utils::report_table(shown, "The rating, limb by limb"),
    .inception_chart("rating_curve", function() {
      reach.rate::plot_rating_curves(Rating = reach.rate::FlodeRatingTable(table = drawn))
    }, "The rating", 5),
    if (nrow(joins)) {
      reach.utils::report_table(joins[c("stage_m", "q_below_cms", "q_above_cms", "gap_cms",
                                        "gap_rel", "stage_gap_m", "continuous")],
                                "Where the limbs join")
    })
  compared <- if (is.null(river$flow$series) || is.null(river$level$series)) {
    "it needs both flow and level"
  } else {
    tryCatch(reach.rate::compare_rated_flow(river$level$series, river$flow$series, rating),
             error = function(e) conditionMessage(e))
  }
  if (is.character(compared)) {
    return(list(joins = joins, flags = flags, left_out = c("Rated against observed" = compared),
                blocks = blocks))
  }
  above <- sum(compared$steps$extrapolated, na.rm = TRUE)
  if (above) {
    flags <- c(flags, sprintf("%.2f%% of levels are outside the rating.",
                              100 * above / sum(!is.na(compared$steps$level_m))))
  }
  blocks <- c(blocks, list(
    reach.utils::report_heading("Rated against observed", 3L),
    reach.utils::report_table(as.data.frame(compared$summary), "Observed less rated"),
    .inception_chart("rated_flow", function() {
      reach.rate::autoplot(compared, "flow", thresholds = s$flow_thresholds)
    }, "Flow from the rating and in the archive", 6),
    if (is.null(compared$no_level)) {
      .inception_chart("rated_level", function() {
        reach.rate::autoplot(compared, "level", thresholds = s$level_thresholds)
      }, "Level recorded, and the level the rating gives each flow", 6)
    },
    reach.utils::report_note("If the archive's flow came from this rating the differences are",
                             "rounding. A step in them marks a change of rating.")))
  list(joins = joins, comparison = compared, flags = flags, blocks = blocks,
       left_out = if (!is.null(compared$no_level)) {
         c("Rated against observed level" = compared$no_level)
       })
}

.part_events <- function(s) {
  if (is.null(s$performance_file)) {
    return(list(left_out = c("Largest events" = "no performance_file")))
  }
  events <- do.call(rbind, lapply(c("flow", "level"), function(type) {
    suppressWarnings(reach.io::read_performance_events(
      s$performance_file, s$river_station, type, n = s$performance_events))
  }))
  if (!nrow(events)) {
    return(list(left_out = c("Largest events" = paste("performance_file has none for",
                                                      s$river_station))))
  }
  units <- c(flow = "Flow (m3/s)", level = "Level (m)")
  charts <- lapply(intersect(names(units), events$type), function(kind) {
    chosen <- events[events$type == kind, ]
    .inception_chart(paste0("event_season_", kind), function() {
      reach.viz::plot_event_season(chosen, y_label = units[[kind]])
    }, paste("When in the year the largest", kind, "events came"), 6)
  })
  shown <- as.data.frame(events)
  shown$time <- format(shown$time, "%Y-%m-%d %H:%M", tz = "UTC")
  list(events = events, blocks = c(
    list(reach.utils::report_heading("Largest events"),
         reach.utils::report_table(shown, "The largest events in the performance testing table")),
    charts))
}

# The catchment rain, and the files for PDM for PCs.
.inception_exports <- function(river, rain, parts, s) {
  series <- list(flow = river$flow$data, level = river$level$data)
  catchment <- if (!is.null(rain$rain)) {
    weights <- parts$weights$weights
    data.frame(time = rain$time, rain_mm = if (is.null(weights)) {
      reach.forcing::areal_rainfall(rain$rain)
    } else {
      reach.forcing::areal_rainfall(rain$rain, weights)
    })
  }
  if (!s$pdm_files) return(list(catchment_rain = catchment))
  folder <- file.path(s$output_folder, "pdm")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(catchment)) {
    series$rainfall <- data.frame(time = catchment$time, value = catchment$rain_mm)
  }
  written <- do.call(rbind, lapply(names(series), function(p) {
    file <- file.path(folder, paste0(p, ".csv"))
    if (is.null(series[[p]])) {
      unlink(file)
      return(NULL)
    }
    d <- data.frame(dateTime = series[[p]]$time, value = series[[p]]$value)
    data.table::fwrite(reach.io::format_for_pdm(d, p), file)
    data.frame(file = paste0("pdm/", basename(file)), rows = nrow(d),
               missing = sum(!is.finite(d$value)))
  }))
  left <- .inception_event_files(parts$events$events, s, folder)
  list(catchment_rain = catchment, blocks = list(
    reach.utils::report_heading("Files for PDM for PCs"),
    reach.utils::report_table(written),
    if (length(left)) reach.utils::report_text(left),
    reach.utils::report_note("A missing reading is left blank. PDM for PCs takes no blanks, so",
                             "fill them before you use a file that has any.")))
}

# The record around each of the largest events. Returns what to say of it.
.inception_event_files <- function(events, s, folder) {
  if (is.null(events) || s$event_hours == 0) return(NULL)
  message("Reading the record around the largest events")
  notes <- character(0)
  out_dir <- file.path(folder, "events")
  got <- withCallingHandlers(
    tryCatch(reach.io::download_event_data(events, s$event_hours, out_dir),
             error = function(e) {
               notes <<- c(notes, conditionMessage(e))
               NULL
             }),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  files <- length(attr(got, "files"))
  c(sprintf("pdm/events holds the record around %d of the %d largest events.", files, nrow(events)),
    notes)
}
