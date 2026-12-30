# =============================================================================
# Tool: inception_data
# Description: Gathers the inception report's data, from files or the EA Hydrology API
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: the settings from inception.yml
# Outputs: river series, gauges on one time step, gaps, threshold crossings, descriptors and ratings
# Dependencies: reach.io, reach.rate, reach.hydro, reach.utils, data.table
# =============================================================================

# The report's period, from 09:00 on 1 October. A year still running ends now.
.inception_period <- function(from_year, to_year) {
  start <- reach.utils::water_year_bounds(from_year)$start
  end <- reach.utils::water_year_bounds(to_year)$end + 1
  list(start = start, end = min(end, Sys.time()), finished = end <= Sys.time())
}

# One station's 15-minute series over the period from the API: time, value and quality. A download
# with nothing missing is kept in `cache` and read from there next time, unless the period is still
# running. Stops when there is nothing to give.
.inception_download <- function(id, parameter, period, cache) {
  days <- as.Date(c(period$start, period$end), tz = "UTC")
  file <- file.path(cache, sprintf("%s_%s_%s_%s.csv", gsub("[^A-Za-z0-9_-]", "_", id), parameter,
                                   days[1], days[2]))
  if (period$finished && file.exists(file)) {
    kept <- data.table::fread(file, colClasses = c(quality = "character"))
    return(data.frame(time = as.POSIXct(kept$time, origin = "1970-01-01", tz = "UTC"),
                      value = as.numeric(kept$value), quality = kept$quality))
  }
  got <- reach.io::download_hydrology(parameter, from_date = days[1], to_date = days[2] + 1,
                                      wiski_ids = id)
  series <- got[[parameter]]
  if (is.null(series) || !nrow(series@readings)) {
    stop("no 15-minute ", parameter, " on the EA Hydrology API in these years", call. = FALSE)
  }
  r <- series@readings
  # A station can hold two series of one kind: take the fuller.
  counts <- sort(table(r$measure_notation[!is.na(r$value)]), decreasing = TRUE)
  if (length(counts) > 1L) r <- r[r$measure_notation == names(counts)[1], ]
  out <- data.frame(time = r$dateTime, value = as.numeric(r$value),
                    quality = if ("quality" %in% names(r)) as.character(r$quality) else NA)
  out <- out[order(out$time), ]
  if (period$finished && all(got$summary$ok)) {
    dir.create(cache, recursive = TRUE, showWarnings = FALSE)
    data.table::fwrite(data.frame(time = as.numeric(out$time), out[c("value", "quality")]), file)
  }
  out
}

# One series, from its file or the API, cut to the period, or why there is none. `span` is the first
# and last reading of the whole file; a download holds the period only, so it has none.
.inception_series <- function(id, file, parameter, period, cache) {
  got <- tryCatch({
    if (!is.null(file) && !is.na(file)) {
      r <- reach.utils::read_hydro_series(file, parameter = parameter)@readings
      data.frame(time = r$dateTime, value = as.numeric(r$value),
                 quality = if ("quality" %in% names(r)) as.character(r$quality) else NA_character_)
    } else {
      .inception_download(id, parameter, period, cache)
    }
  }, error = function(e) conditionMessage(e))
  if (is.character(got)) return(list(why = got))
  span <- if (!is.null(file) && !is.na(file) && any(is.finite(got$value))) {
    range(got$time[is.finite(got$value)])
  }
  # A file may go back further than the report does, and floods want every year there is.
  daily <- if (parameter == "flow" && !is.null(span)) {
    .highest_by_day(.days_from_nine(got$time), got$value)
  }
  got <- got[got$time >= period$start & got$time < period$end, ]
  if (sum(is.finite(got$value)) < 2L) return(list(why = "no readings in these years"))
  step <- as.numeric(stats::median(diff(got$time)), units = "secs")
  if (!step %in% (60 * c(1, 5, 10, 15, 30, 60))) {
    return(list(why = sprintf("its step is %g minutes; it must be an hour or finer", step / 60)))
  }
  list(data = got, step = step, span = span, daily = daily)
}

# How full a series is, how its readings are flagged and how it is broken up. `span` is the first
# and last reading of the whole record, where known. `gaps` is .inception_gaps()'s table.
.inception_coverage <- function(name, parameter, s, period, span = s$span, gaps = NULL) {
  steps <- as.numeric(period$end - period$start, units = "secs") / s$step
  good <- is.finite(s$data$value)
  flagged <- sum(good & s$data$quality %in% c("Suspect", "Estimated"))
  day <- function(i) if (length(span) == 2L) format(span[i], "%Y-%m-%d") else NA_character_
  data.frame(station = name, record = parameter, record_starts = day(1L), record_ends = day(2L),
             readings_pct = round(100 * min(1, sum(good) / steps), 1),
             suspect_or_estimated_pct = round(100 * flagged / sum(good), 1),
             gaps_of_a_day = NROW(gaps), longest_gap_days = if (NROW(gaps)) max(gaps$days) else 0)
}

# The runs of missing readings of a day or more in the period, longest first: the first and last
# missing steps of each, and its length in days.
.inception_gaps <- function(s, period, least_days = 1) {
  have <- s$data$time[is.finite(s$data$value)]
  # The step before the period and the one after it count as read, so a gap at either end shows.
  have <- c(period$start - s$step, have, period$end)
  gap <- reach.utils::detect_gaps(have, by = paste(s$step, "sec"))
  days <- gap$n_missing * s$step / 86400
  keep <- days >= least_days
  out <- data.frame(from = gap$gap_start + s$step, to = gap$gap_end - s$step,
                    days = round(days, 1))[keep, ]
  out <- out[order(-out$days, out$from), ]
  rownames(out) <- NULL
  out
}

# How often a series came up to each threshold. Times at or above it that are a day or more apart
# are separate crossings, so a level that hovers about the line counts once.
.inception_crossings <- function(thresholds, series, apart_hours = 24) {
  if (is.null(thresholds)) return(NULL)
  each <- lapply(seq_len(nrow(thresholds)), function(i) {
    s <- series[[thresholds$record[i]]]
    if (is.null(s$data)) {
      return(data.frame(crossings = NA_integer_, hours_above = NA_real_, last = NA_character_))
    }
    above <- s$data$time[which(s$data$value >= thresholds$value[i])]
    new <- as.numeric(diff(above), units = "secs") >= 3600 * apart_hours
    data.frame(crossings = if (length(above)) 1L + sum(new) else 0L,
               hours_above = length(above) * s$step / 3600,
               last = if (length(above)) format(max(above), "%Y-%m-%d") else NA_character_)
  })
  cbind(thresholds, do.call(rbind, each))
}

# The highest peaks of a series, each at least `apart_days` from any higher one.
.inception_peaks <- function(s, n, apart_days = 5) {
  d <- s$data[is.finite(s$data$value), ]
  d <- d[order(-d$value, d$time), ]
  out <- d[0, c("time", "value")]
  while (nrow(d) && nrow(out) < n) {
    out <- rbind(out, d[1L, c("time", "value")])
    d <- d[abs(as.numeric(d$time - d$time[1L], units = "days")) >= apart_days, ]
  }
  rownames(out) <- NULL
  out
}

# The gauges on one time step: a matrix with a column for each, named as in the report. Readings
# below zero are taken as missing and counted.
.inception_rain <- function(gauges, period, cache, spans = NULL) {
  got <- lapply(seq_len(nrow(gauges)), function(k) {
    .inception_series(gauges$id[k], gauges$file[k], "rainfall", period, cache)
  })
  names(got) <- gauges$name
  bad <- vapply(got, function(s) is.null(s$data), logical(1))
  missing <- vapply(got[bad], `[[`, character(1), "why")
  got <- got[!bad]
  if (!length(got)) return(list(rain = NULL, missing = missing))
  steps <- vapply(got, `[[`, numeric(1), "step")
  .check(length(unique(steps)) == 1L, paste0(
    "The rain gauges must share one time step: ",
    paste(sprintf("%s %g min", names(steps), steps / 60), collapse = ", ")))
  time <- as.POSIXct(seq(as.numeric(period$start), as.numeric(period$end) - 1, by = steps[[1]]),
                     origin = "1970-01-01", tz = "UTC")
  below <- vapply(got, function(s) sum(s$data$value < 0, na.rm = TRUE), numeric(1))
  rain <- vapply(got, function(s) {
    v <- s$data$value[match(as.numeric(time), as.numeric(s$data$time))]
    ifelse(v < 0, NA_real_, v)
  }, numeric(length(time)))
  gaps <- lapply(got, .inception_gaps, period = period)
  kept <- gauges[!bad, ]
  coverage <- do.call(rbind, lapply(seq_along(got), function(k) {
    span <- if (is.null(got[[k]]$span)) .span_of(spans, kept$id[k], "rainfall") else got[[k]]$span
    .inception_coverage(names(got)[k], "rainfall", got[[k]], period, span, gaps[[k]])
  }))
  # The share of each gauge's readings that the EA marks as estimated or suspect.
  doubted <- vapply(got, function(s) {
    mean(s$data$quality[is.finite(s$data$value)] %in% c("Estimated", "Suspect"))
  }, numeric(1))
  list(rain = rain, time = time, step = steps[[1]], gauges = kept, missing = missing, doubted = doubted,
       below = below, coverage = coverage, gaps = gaps)
}

# What the API says of the stations: one row each, or NULL without a connection. The attribute
# `measures` lists their 15-minute records.
.inception_stations <- function(ids) {
  if (!length(ids)) return(NULL)
  found <- tryCatch(suppressWarnings(reach.io::find_stations(wiski_ids = ids)),
                    error = function(e) NULL)
  if (is.null(found) || !nrow(found)) return(NULL)
  found <- as.data.frame(found)
  found <- found[found$wiskiID %in% ids, ]
  if (!nrow(found)) return(NULL)
  one <- found[!duplicated(found$wiskiID), ]
  records <- vapply(one$wiskiID, function(i) {
    paste(unique(found$parameter[found$wiskiID == i]), collapse = ", ")
  }, character(1))
  river <- if ("riverName" %in% names(one)) as.character(one$riverName) else NA_character_
  out <- data.frame(id = one$wiskiID, station = as.character(one$label), river = river,
                    easting = as.numeric(one$easting), northing = as.numeric(one$northing),
                    records = unname(records))
  quarter <- found$period %in% "15min" & found$value_type %in% c("instantaneous", "total")
  attr(out, "measures") <- data.frame(id = found$wiskiID, parameter = found$parameter,
                                      notation = found$measure_notation)[quarter, ]
  out
}

# When each of the stations' 15-minute records starts and ends, or NULL without a connection. Where
# a station has two of one kind, the span runs from the first of them to the last.
.inception_spans <- function(stations) {
  measures <- attr(stations, "measures")
  if (!NROW(measures)) return(NULL)
  span <- tryCatch(reach.io::record_span(measures$notation), error = function(e) NULL)
  if (is.null(span)) return(NULL)
  cbind(measures, first = span$first, last = span$last)
}

.span_of <- function(spans, id, parameter) {
  mine <- spans[spans$id %in% id & spans$parameter %in% parameter & !is.na(spans$first), ]
  if (NROW(mine)) c(min(mine$first), max(mine$last))
}

# The FEH catchment descriptors in a file, checked: a named vector, with the grid references the
# file gives as attributes. Reads the .cd3 files of the NRFA and WINFAP, the FEH Web Service's CSV,
# or a plain CSV of names and values: lines of a name, a comma and a value. Other lines are passed
# over.
.inception_descriptors <- function(file) {
  lines <- readLines(file, warn = FALSE, encoding = "latin1")
  lines <- lines[grepl(",", lines, fixed = TRUE)]
  parts <- lapply(strsplit(lines, ","), function(p) trimws(gsub("\"", "", p, fixed = TRUE)))
  key <- toupper(vapply(parts, `[`, "", 1L))
  # A .cd3 calls the FEH's AREA "DTM AREA".
  key[key == "DTM AREA"] <- "AREA"
  key <- gsub("[-_ ]", "", key)
  number <- suppressWarnings(as.numeric(vapply(parts, `[`, "", 2L)))
  use <- key %in% reach.hydro::descriptor_catalogue()$name & is.finite(number) & number != -9999
  .check(any(use), paste("no FEH catchment descriptors in", basename(file)))
  got <- reach.hydro::catchment_descriptors(stats::setNames(number[use], key[use]))
  place <- function(names) {
    for (i in which(key %in% names)) {
      xy <- suppressWarnings(as.numeric(parts[[i]][-1L]))
      xy <- xy[is.finite(xy)]
      if (length(xy) >= 2L) return(xy[1:2])
    }
    NULL
  }
  structure(got@values, outlet = place(c("CATCHMENT", "IHDTMNGR")),
            centroid = place(c("CENTROID", "CENTROIDNGR")))
}

# A gauge's rating: from the limbs given, or the one that starts last in the export. An export of
# one station is the only gauge's; otherwise the gauge says which station is its own.
.inception_rating <- function(g, ratings_file, only = TRUE) {
  if (!is.null(g$limbs)) {
    table <- data.table::as.data.table(g$limbs)
    return(list(rating = reach.rate::FlodeRatingTable(table = table), from = "inception.yml"))
  }
  if (is.null(ratings_file)) return(NULL)
  own <- g$rating_station_id
  .check(only || !is.na(own), "give its rating_station_id to use ratings_file")
  limbs <- reach.rate::read_operational_ratings(ratings_file, quiet = TRUE)
  if (!is.na(own)) limbs <- limbs[limbs$station_id %in% own, ]
  .check(nrow(limbs) > 0, "ratings_file has no rating for rating_station_id")
  .check(length(unique(limbs$station_id)) == 1L,
         "ratings_file holds more than one station: say which with rating_station_id")
  got <- reach.rate::operational_rating_tables(limbs)
  .check(length(got$tables) > 0, paste("No rating in ratings_file could be used:",
                                       paste(unique(got$problems$reason), collapse = "; ")))
  usable <- limbs[limbs$rating_key %in% names(got$tables), ]
  usable <- usable[order(usable$start_date, na.last = FALSE), ]
  latest <- usable[nrow(usable), ]
  bad <- as.data.frame(limbs)[match(got$problems$rating_key, limbs$rating_key), ]
  bad$reason <- got$problems$reason
  later <- bad[is.na(bad$start_date) | is.na(latest$start_date) |
                 bad$start_date >= latest$start_date, ]
  list(rating = got$tables[[latest$rating_key]],
       # A later rating that would not read means this one may be out of date.
       unused = if (nrow(later)) sprintf("rating %s, %s", later$rating_id, later$reason),
       from = sprintf("the ratings export: rating %s, in force from %s", latest$rating_id,
                      format(latest$start_date, "%d %B %Y")))
}
