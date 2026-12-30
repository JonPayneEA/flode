# =============================================================================
# Tool: inception_profiles
# Description: The inception report's part for each river gauge and rain gauge
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: the settings and the series read for each gauge
# Outputs: report blocks, and each gauge's tables, flags and what is left out
# Dependencies: reach.viz, reach.hydro, reach.utils, data.table
# =============================================================================

# One river gauge's flow and level: each a series, or why there is none.
.inception_river <- function(g, period, cache, spans = NULL) {
  got <- list(flow = .inception_series(g$id, g$flow_file, "flow", period, cache),
              level = .inception_series(g$id, g$level_file, "level", period, cache))
  for (p in names(got)) {
    if (is.null(got[[p]]$data)) next
    span <- if (is.null(got[[p]]$span)) .span_of(spans, g$id, p) else got[[p]]$span
    got[[p]]$gaps <- .inception_gaps(got[[p]], period)
    got[[p]]$coverage <- .inception_coverage(g$name, p, got[[p]], period, span, got[[p]]$gaps)
    readings <- data.frame(dateTime = got[[p]]$data$time, value = got[[p]]$data$value)
    got[[p]]$series <- reach.utils::hydro_series(readings, p)
  }
  c(g, got)
}

.record_units <- c(flow = "Flow (m3/s)", level = "Level (m)")

# What is wrong with how full the records are.
.coverage_flags <- function(coverage, s) {
  low <- coverage[coverage$readings_pct < 100 * s$min_coverage, ]
  if (NROW(low)) {
    sprintf("%s %s has %.1f%% of its readings.", low$station, low$record, low$readings_pct)
  }
}

# A table of what is known of a gauge, a line each.
.details <- function(..., title = "The gauge") {
  x <- list(...)
  value <- vapply(x, function(v) {
    if (is.na(v)) "not given" else if (is.numeric(v)) format(v, scientific = FALSE) else v
  }, character(1))
  reach.utils::report_table(data.frame(Item = names(x), Detail = unname(value)), title)
}

.photo_of <- function(g) {
  if (is.null(g$photo)) {
    return(reach.utils::report_prompt("Add a photograph of the gauge."))
  }
  reach.utils::report_image(g$photo, paste("The gauge at", g$name))
}

.river_profile <- function(g, events, s, period, quality = NULL) {
  title <- if (is.na(g$river)) g$name else paste0(g$name, ", ", g$river)
  descriptors <- .profile_descriptors(g)
  records <- .profile_records(g, s)
  limits <- .profile_thresholds(g)
  largest <- .profile_events(g, events, s)
  list(
    coverage = records$coverage, gaps = records$gaps, crossings = limits$table,
    descriptors = descriptors$table, events = largest$events,
    flags = .coverage_flags(records$coverage, s),
    left_out = c(records$left_out, descriptors$left_out, largest$left_out),
    blocks = c(
      list(reach.utils::report_heading(title, 4L),
           .details(Name = g$name, River = g$river, "WISKI ID" = g$id, Type = g$type,
                    "Datum (m AOD)" = g$datum, Easting = g$x, Northing = g$y),
           .photo_of(g)),
      descriptors$blocks,
      list(reach.utils::report_prompt(
        "Describe the gauge: what it is and how it works, what it was built for, and what upstream",
        "or downstream affects it.")),
      records$blocks, quality$blocks,
      list(reach.utils::report_prompt(
             "Give the spot flow gaugings: how many, over what years, and the highest."),
           reach.utils::report_prompt(
             "Give the data quality: what Hydrometry and Telemetry say of the gauge, the comments",
             "in WISKI, and anything that disturbs the flow, such as abstraction, gates or",
             "backwater. Say what the charts above show.")),
      limits$blocks, largest$blocks,
      list(reach.utils::report_prompt(
        "Say whether the gauge is fit to calibrate to, for flow, for level or for both, and over",
        "which years.")))
  )
}

# The descriptors the report shows, in its order. The CSV has every one in the file.
.shown_descriptors <- c("AREA", "ALTBAR", "ASPBAR", "ASPVAR", "BFIHOST19", "FARL", "LDP", "SAAR",
                        "SPRHOST", "URBEXT2000")

.profile_descriptors <- function(g) {
  prompt <- list(reach.utils::report_prompt(
    "Add the FEH catchment descriptors, or name their file in descriptors_file and run it again."))
  if (is.null(g$descriptors_file)) return(list(blocks = prompt))
  got <- tryCatch(.inception_descriptors(g$descriptors_file), error = conditionMessage)
  if (is.character(got)) {
    return(list(left_out = stats::setNames(got, paste(g$name, "descriptors")), blocks = prompt))
  }
  known <- reach.hydro::descriptor_catalogue()
  at <- match(names(got), known$name)
  table <- data.frame(station = g$name, descriptor = names(got), value = as.numeric(got),
                      unit = known$unit[at], description = known$description[at])
  shown <- table[match(.shown_descriptors, table$descriptor, nomatch = 0L), -1L]
  shown$value <- vapply(shown$value, function(v) format(signif(v, 5), scientific = FALSE), "")
  shown$unit[shown$unit == "1"] <- ""
  absent <- setdiff(.shown_descriptors, table$descriptor)
  where <- function(xy, what) if (!is.null(xy)) sprintf("%s %.0f, %.0f", what, xy[1], xy[2])
  places <- c(where(attr(got, "outlet"), "outlet"), where(attr(got, "centroid"), "centroid"))
  notes <- c(if (length(places)) {
    paste0("British National Grid: ", paste(places, collapse = "; "), ".")
  }, if (length(absent)) {
    paste0("Not in the file: ", paste(absent, collapse = ", "), ".")
  })
  list(table = table, blocks = list(
    .show(shown, "FEH catchment descriptors"),
    if (length(notes)) reach.utils::report_note(notes)))
}

.profile_records <- function(g, s) {
  coverage <- rbind(g$flow$coverage, g$level$coverage)
  why <- c(flow = g$flow$why, level = g$level$why)
  left <- if (length(why)) stats::setNames(why, paste(g$name, names(why)))
  gaps <- do.call(rbind, lapply(names(.record_units), function(p) {
    if (NROW(g[[p]]$gaps)) cbind(station = g$name, record = p, g[[p]]$gaps)
  }))
  charts <- lapply(names(.record_units), function(p) {
    if (is.null(g[[p]]$series)) return(NULL)
    mine <- g$thresholds[g$thresholds$record == p, ]
    .inception_chart(paste0("years_", p, "_", .file_id(g$id)), function() {
      reach.viz::plot_water_years(g[[p]]$series, y_label = .record_units[[p]],
                                  thresholds = if (NROW(mine)) {
                                    stats::setNames(mine$value, mine$name)
                                  },
                                  from_year = s$from_year, to_year = s$to_year)
    }, paste0("Each water year's ", p, " at ", g$name), .years_height(s))
  })
  list(coverage = coverage, gaps = gaps, left_out = left, blocks = c(
    .record_blocks(coverage, gaps), charts))
}

# How full the records are, and where they are broken.
.record_blocks <- function(coverage, gaps) {
  if (is.null(coverage)) return(NULL)
  list(
    .show(coverage[-1L], "The records"),
    if (anyNA(coverage$record_starts)) {
      reach.utils::report_prompt("Give when the record starts and ends.")
    },
    if (NROW(gaps)) {
      shown <- gaps[-1L]
      shown[c("from", "to")] <- lapply(shown[c("from", "to")], format, "%Y-%m-%d %H:%M")
      .show(shown, "Gaps of a day or more, longest first", max_rows = 10L, csv = "gaps")
    })
}

.profile_thresholds <- function(g) {
  if (is.null(g$thresholds)) {
    return(list(blocks = list(reach.utils::report_prompt(
      "Give the thresholds in IMFS, with the target area and lead time of each, and how often the",
      "record has crossed them. Where there are none, use QMED for flow and the median annual",
      "maximum for level. List them under the gauge's thresholds to have the crossings counted."))))
  }
  table <- cbind(station = g$name, .inception_crossings(g$thresholds, g[c("flow", "level")]))
  shown <- table[-1L]
  shown$unit <- c(flow = "m3/s", level = "m")[shown$record]
  shown <- shown[c("name", "value", "unit", "target_area", "lead_hours", "crossings",
                   "hours_above", "last")]
  names(shown)[names(shown) == "lead_hours"] <- "lead_time_hours"
  names(shown)[names(shown) == "hours_above"] <- "time_above_hours"
  names(shown)[names(shown) == "last"] <- "last_crossed"
  list(table = table, blocks = list(
    .show(shown, "Thresholds, and how often they were crossed"),
    reach.utils::report_note(
      "Counted over the years this report covers. Times above a threshold that are a day or more",
      "apart count as separate crossings.")))
}

# The gauge's largest events: from the performance testing table, or else its own record.
.profile_events <- function(g, events, s) {
  mine <- if (!is.null(events)) events[events$site_id == g$id, ]
  if (NROW(mine)) {
    source <- "The largest events in the performance testing table"
  } else {
    source <- "The highest peaks in these years, each at least 5 days from a higher one"
    mine <- do.call(rbind, lapply(names(.record_units), function(p) {
      if (is.null(g[[p]]$data)) return(NULL)
      peaks <- .inception_peaks(g[[p]], s$performance_events)
      data.frame(site_id = g$id, type = p, event = seq_len(nrow(peaks)), peaks)
    }))
  }
  left <- if (!is.null(s$performance_file) && !NROW(events[events$site_id == g$id, ])) {
    stats::setNames("performance_file has none for it", paste(g$name, "performance events"))
  }
  if (!NROW(mine)) return(list(left_out = left))
  mine <- as.data.frame(mine)[c("site_id", "type", "event", "time", "value")]
  shown <- mine[-1L]
  shown$time <- format(shown$time, "%Y-%m-%d %H:%M", tz = "UTC")
  names(shown)[names(shown) == "event"] <- "rank"
  charts <- lapply(intersect(names(.record_units), mine$type), function(kind) {
    chosen <- data.table::as.data.table(mine[mine$type == kind, ])
    .inception_chart(paste0("event_season_", kind, "_", .file_id(g$id)), function() {
      reach.viz::plot_event_season(chosen, y_label = .record_units[[kind]])
    }, paste("When in the year the largest", kind, "events came"), 6)
  })
  list(events = mine, left_out = left,
       blocks = c(list(.show(shown, source)), charts))
}

# The rain gauges, one after another, as they were recorded. `checks` is .check_gauges()'s result.
.rain_profiles <- function(gauges, rain, checks, s, quality = NULL) {
  daily <- if (!is.null(rain$rain)) {
    .inception_daily(list(rain = rain$recorded, time = rain$time, step = rain$step))
  }
  lapply(seq_len(nrow(gauges)), function(k) {
    g <- as.list(gauges[k, ])
    read <- g$name %in% colnames(rain$recorded)
    coverage <- if (read) rain$coverage[rain$coverage$station == g$name, ]
    gaps <- if (read && NROW(rain$gaps[[g$name]])) {
      cbind(station = g$name, record = "rainfall", rain$gaps[[g$name]])
    }
    # A bar for each 15 minutes would be too fine to see, so rain is by day.
    chart <- if (read) {
      .inception_chart(paste0("years_rain_", .file_id(g$id)), function() {
        d <- data.frame(dateTime = daily$day, value = daily$rain[, g$name])
        reach.viz::plot_water_years(data.table::as.data.table(d), style = "bars",
                                    y_label = "Daily rain (mm)", from_year = s$from_year,
                                    to_year = s$to_year)
      }, paste("Each water year's daily rain at", g$name), .years_height(s))
    }
    list(gaps = gaps, blocks = c(
      list(reach.utils::report_heading(g$name, 4L),
           .details(Name = g$name, "WISKI ID" = g$id, Type = g$type, Easting = g$x,
                    Northing = g$y, "Elevation (m AOD)" = g$elevation, "SAAR (mm)" = g$saar)),
      .record_blocks(coverage, gaps),
      list(chart), .rain_quality_blocks(quality[[g$name]]),
      .checks_blocks(g, checks, rain$decisions[rain$decisions$gauge == g$name, ]),
      list(reach.utils::report_prompt(
             "Give what Hydrometry and Telemetry say of the gauge, the comments in WISKI, and what",
             "the charts show."),
           reach.utils::report_prompt(
             "Say whether the gauge is fit to use, and over which years."))))
  })
}
