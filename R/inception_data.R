# =============================================================================
# Tool: inception_data
# Description: Gathers the inception report's data, from files or the EA Hydrology API
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: the settings from inception.yml
# Outputs: river series, gauges on one time step, the rating and the events
# Dependencies: reach.io, reach.rate, reach.utils, data.table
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

# One series, from its file or the API, cut to the period, or why there is none.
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
  got <- got[got$time >= period$start & got$time < period$end, ]
  if (sum(is.finite(got$value)) < 2L) return(list(why = "no readings in these years"))
  step <- as.numeric(stats::median(diff(got$time)), units = "secs")
  if (!step %in% (60 * c(1, 5, 10, 15, 30, 60))) {
    return(list(why = sprintf("its step is %g minutes; it must be an hour or finer", step / 60)))
  }
  list(data = got, step = step)
}

# How full a series is, and how its readings are flagged.
.inception_coverage <- function(name, parameter, s, period) {
  steps <- as.numeric(period$end - period$start, units = "secs") / s$step
  good <- is.finite(s$data$value)
  flagged <- sum(good & s$data$quality %in% c("Suspect", "Estimated"))
  data.frame(station = name, record = parameter, first = format(min(s$data$time[good]), "%Y-%m-%d"),
             last = format(max(s$data$time[good]), "%Y-%m-%d"),
             readings_pct = round(100 * min(1, sum(good) / steps), 1),
             suspect_or_estimated_pct = round(100 * flagged / sum(good), 1))
}

# The gauges on one time step: a matrix with a column for each, named as in the report. Readings
# below zero are taken as missing and counted.
.inception_rain <- function(gauges, period, cache) {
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
  coverage <- do.call(rbind, Map(function(n, s) .inception_coverage(n, "rainfall", s, period),
                                 names(got), got))
  list(rain = rain, time = time, step = steps[[1]], gauges = gauges[!bad, ], missing = missing,
       below = below, coverage = coverage)
}

# What the API says of the stations: one row each, or NULL without a connection.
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
  data.frame(id = one$wiskiID, station = as.character(one$label), river = river,
             easting = as.numeric(one$easting), northing = as.numeric(one$northing),
             records = unname(records))
}

# The rating: from the limbs given, or the one that starts last in the export.
.inception_rating <- function(s) {
  if (!is.null(s$rating_limbs)) {
    table <- data.table::as.data.table(s$rating_limbs)
    return(list(rating = reach.rate::FlodeRatingTable(table = table), from = "inception.yml"))
  }
  if (is.null(s$ratings_file)) return(NULL)
  limbs <- reach.rate::read_operational_ratings(s$ratings_file, quiet = TRUE)
  if (!is.null(s$rating_station_id)) {
    limbs <- limbs[limbs$station_id %in% as.character(s$rating_station_id), ]
  }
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
