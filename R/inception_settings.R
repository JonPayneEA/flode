# =============================================================================
# Tool: inception_settings
# Description: Reads and checks inception.yml
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: inception.yml
# Outputs: a list of settings
# Dependencies: reach.utils
# =============================================================================

.inception_defaults <- function() {
  list(from_year = NULL, to_year = NULL, river_gauges = NULL, rain_gauges = NULL,
       boundary_file = NULL, catchment_saar = NULL, saar_file = NULL,
       saar_dataset = "HadUK_1991_2020", hypsometric_file = NULL, ratings_file = NULL,
       performance_file = NULL, performance_events = 10, event_hours = 72, radar_file = NULL,
       radar_id = NULL, evaporation_file = NULL, evaporation_id = NULL,
       models = NULL, performance_standards = NULL, match_hours = 12, volume_hours = 36,
       data_folder = "data", output_folder = "inception", min_coverage = 0.9, pdm_files = TRUE,
       pdm_from = NULL, pdm_to = NULL, pdm_fill = FALSE,
       word_draft = FALSE, word_template = NULL)
}

# The settings in a catchment's folder, checked. Every problem is named at once. The files come back
# as full paths, the river gauges as a list and the rain gauges as a data frame.
.inception_settings <- function(folder) {
  file <- file.path(folder, "inception.yml")
  .check(file.exists(file), paste0("There is no inception.yml in ", folder,
                                   ". new_catchment() on that folder adds one."))
  defaults <- .inception_defaults()
  given <- reach.utils::read_flat_yaml(file, names(defaults), "inception.yml", "inception_report()")
  s <- defaults
  for (key in names(given)) if (length(given[[key]])) s[[key]] <- given[[key]]

  problems <- character(0)
  need <- function(ok, ...) if (!isTRUE(ok)) problems <<- c(problems, paste0(...))
  whole <- function(x) .one_number(x) && x == floor(x)

  need(whole(s$from_year) && whole(s$to_year) && s$from_year <= s$to_year,
       "from_year and to_year must be whole years, the first no later than the last")
  need(.one_number(s$min_coverage) && s$min_coverage > 0 && s$min_coverage <= 1,
       "min_coverage must be above 0 and no more than 1")
  need(whole(s$performance_events) && s$performance_events >= 1,
       "performance_events must be a whole number of 1 or more")
  need(.one_number(s$event_hours) && s$event_hours >= 0, "event_hours must be 0 or more")
  for (key in c("match_hours", "volume_hours")) {
    need(.one_number(s[[key]]) && s[[key]] > 0, key, " must be above 0")
  }
  for (key in c("pdm_files", "pdm_fill", "word_draft")) {
    need(isTRUE(s[[key]]) || isFALSE(s[[key]]), key, " must be true or false")
  }
  need(is.null(s$catchment_saar) || (.one_number(s$catchment_saar) && s$catchment_saar > 0),
       "catchment_saar must be a number above 0")
  for (key in c("radar_id", "evaporation_id")) {
    need(length(s[[key]]) <= 1L, key, " must be one catchment's")
    if (!is.null(s[[key]])) s[[key]] <- as.character(s[[key]])
  }
  need(.one_text(s$saar_dataset) && s$saar_dataset %in% names(.saar_columns),
       "saar_dataset must be one of ", paste(names(.saar_columns), collapse = ", "))
  need(.one_text(s$data_folder), "data_folder must be a folder's name")
  need(.one_text(s$output_folder), "output_folder must be a folder's name")
  dates <- .inception_pdm_dates(s)
  problems <- c(problems, dates$problems)
  s$pdm_from <- dates$from
  s$pdm_to <- dates$to
  need(length(s$river_gauges) || length(s$rain_gauges), "give some river_gauges or rain_gauges")

  in_data <- if (.one_text(s$data_folder)) .inception_path(folder, s$data_folder) else folder
  rivers <- .inception_rivers(s$river_gauges, in_data)
  gauges <- .inception_gauges(s$rain_gauges)
  problems <- c(problems, rivers$problems, gauges$problems)
  s$river_gauges <- rivers$gauges
  models <- .inception_models(s$models, vapply(rivers$gauges, `[[`, "", "id"), in_data)
  problems <- c(problems, models$problems)
  standards <- .inception_standards(s$performance_standards)
  problems <- c(problems, standards$problem)
  s$performance_standards <- standards$standards
  s$models <- models$models
  s$rain_gauges <- gauges$table
  for (key in c("boundary_file", "saar_file", "hypsometric_file", "ratings_file", "performance_file",
                "radar_file", "evaporation_file", "word_template")) {
    if (is.null(s[[key]])) next
    got <- .inception_file(s[[key]], in_data)
    s[[key]] <- got$path
    need(is.null(got$problem), key, got$problem)
  }
  for (g in s$river_gauges) {
    for (key in c("radar", "evaporation")) {
      file <- paste0(key, "_file")
      need(is.na(g[[paste0(key, "_id")]]) || !is.null(g[[file]]) || !is.null(s[[file]]),
           "river gauge ", g$id, ": ", key, "_id needs ",
           if (key == "radar") "a " else "an ", file, ", its own or the catchment's")
    }
  }
  if (!is.null(s$rain_gauges)) {
    has <- !is.na(s$rain_gauges$file)
    s$rain_gauges$file[has] <- .inception_path(in_data, s$rain_gauges$file[has])
    gone <- s$rain_gauges$file[has & !file.exists(s$rain_gauges$file)]
    need(!length(gone), "rain_gauges: there is no file at ", paste(gone, collapse = ", "))
  }
  .check(!length(problems), paste0("inception.yml needs putting right:\n  - ",
                                   paste(problems, collapse = "\n  - ")))
  s$output_folder <- .inception_path(folder, s$output_folder)
  s
}

# The first and last times wanted in the files for PDM, or NULL for all there is. A date alone is the
# whole of that day.
.inception_pdm_dates <- function(s) {
  problems <- character(0)
  read <- function(key, end) {
    x <- s[[key]]
    if (is.null(x)) return(NULL)
    x <- trimws(as.character(x))
    day <- length(x) == 1L && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
    time <- if (length(x) == 1L) {
      as.POSIXct(if (day) paste(x, "00:00") else x, format = "%Y-%m-%d %H:%M", tz = "UTC")
    }
    if (!length(time) || is.na(time)) {
      problems <<- c(problems, paste(key, "must be a date such as \"2015-10-01\", with a time if",
                                     "you like: \"2015-10-01 09:00\""))
      return(NULL)
    }
    if (day && end) time + 86399 else time
  }
  from <- read("pdm_from", FALSE)
  to <- read("pdm_to", TRUE)
  if (!is.null(from) && !is.null(to) && from >= to) {
    problems <- c(problems, "pdm_from must be before pdm_to")
  }
  if (.one_number(s$from_year) && .one_number(s$to_year)) {
    first <- reach.utils::water_year_bounds(s$from_year)$start
    last <- reach.utils::water_year_bounds(s$to_year)$end
    # The day a water year starts or ends on counts, though the year turns at 09:00.
    if (!is.null(from) && as.Date(from) < as.Date(first) ||
          !is.null(to) && as.Date(to) > as.Date(last)) {
      problems <- c(problems, "pdm_from and pdm_to must be within from_year to to_year")
    }
  }
  list(from = from, to = to, problems = problems)
}

.one_number <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)

.one_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)

# Paths as they are, if they are full ones, or in `folder`.
.inception_path <- function(folder, path) {
  full <- grepl("^([A-Za-z]:|[/\\\\~])", path)
  ifelse(full, path, file.path(sub("/$", "", folder), path))
}

# A named file's full path, and what is wrong with it if anything is.
.inception_file <- function(name, folder) {
  if (!.one_text(name)) return(list(path = NULL, problem = " must be a file's name"))
  path <- .inception_path(folder, name)
  list(path = path, problem = if (!file.exists(path)) paste0(": there is no file at ", path))
}

# The river gauges as a list with one entry each. Every entry has the same names: words and numbers
# not given are NA, files not given are NULL, and thresholds and limbs are data frames or NULL.
.inception_rivers <- function(x, folder) {
  problems <- character(0)
  say <- function(...) problems <<- c(problems, paste0(...))
  words <- c("name", "river", "type", "rating_station_id", "radar_id", "evaporation_id")
  numbers <- c("datum", "x", "y", "catchment_saar")
  files <- c("flow_file", "level_file", "descriptors_file", "gaugings_file",
             "boundary_file", "radar_file", "evaporation_file", "photo")
  known <- c("id", words, numbers, files, "thresholds", "rating_limbs", "wiski_limbs")
  gauges <- lapply(as.list(x), function(g) {
    if (!is.list(g)) g <- list(id = g)
    odd <- setdiff(names(g), known)
    if (length(odd)) say("river_gauges does not know: ", paste(odd, collapse = ", "))
    if (!.one_text(g$id)) {
      say("each of river_gauges needs an id, in quotes or a leading zero is lost")
      return(NULL)
    }
    who <- paste0("river gauge ", g$id, ": ")
    out <- list(id = g$id)
    for (key in words) {
      v <- g[[key]]
      if (length(v) > 1L) say(who, key, " must be one name")
      out[[key]] <- if (length(v) == 1L) as.character(v) else NA_character_
    }
    for (key in numbers) {
      v <- g[[key]]
      if (length(v) && !.one_number(v)) say(who, key, " must be a number")
      out[[key]] <- if (.one_number(v)) as.numeric(v) else NA_real_
    }
    if (!is.na(out$catchment_saar) && out$catchment_saar <= 0) {
      say(who, "catchment_saar must be above 0")
    }
    for (key in files) {
      if (is.null(g[[key]])) next
      got <- .inception_file(g[[key]], folder)
      if (!is.null(got$problem)) say(who, key, got$problem)
      out[[key]] <- got$path
    }
    if (!is.null(out$photo) && !grepl("\\.(png|jpe?g)$", tolower(out$photo))) {
      say(who, "photo must be a PNG or a JPEG")
    }
    limits <- .inception_thresholds(g$thresholds)
    limbs <- .inception_limbs(g$rating_limbs, "rating_limbs")
    wiski <- .inception_limbs(g$wiski_limbs, "wiski_limbs")
    for (p in c(limits$problems, limbs$problems, wiski$problems)) say(who, p)
    out$thresholds <- limits$table
    out$limbs <- limbs$table
    out$wiski <- wiski$table
    out
  })
  gauges <- Filter(Negate(is.null), gauges)
  ids <- vapply(gauges, `[[`, "", "id")
  names <- vapply(gauges, `[[`, "", "name")
  if (anyDuplicated(.file_id(ids))) say("two of river_gauges have the same id")
  if (anyDuplicated(names[!is.na(names)])) say("two of river_gauges have the same name")
  list(gauges = gauges, problems = unique(problems))
}

# The performance standards with the settings' changes, or what is wrong with those.
.inception_standards <- function(x) {
  known <- names(formals(reach.validate::performance_standards))
  odd <- setdiff(names(x), known)
  if (length(odd) || (length(x) && is.null(names(x)))) {
    return(list(problem = paste("performance_standards takes only", toString(known))))
  }
  tryCatch(list(standards = do.call(reach.validate::performance_standards, lapply(x, unlist))),
           error = function(e) list(problem = conditionMessage(e)))
}

# Periods to leave out of a model's scores, as a data frame of from, to and reason, or NULL. A date
# with no time takes in the whole day.
.inception_excluded <- function(x) {
  if (!length(x)) return(list())
  wrong <- list(problem = paste("each period of exclude needs from, to and reason, such as",
                                "{from: \"2015-12-05\", to: \"2015-12-07\", reason: snowmelt}"))
  if (!is.list(x) || !is.null(names(x))) return(wrong)
  read <- function(v, end) {
    day <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)
    time <- as.POSIXct(if (day) paste(v, "00:00") else v, format = "%Y-%m-%d %H:%M", tz = "UTC")
    if (day && end) time + 86399 else time
  }
  rows <- lapply(x, function(p) {
    if (!is.list(p) || !setequal(names(p), c("from", "to", "reason")) ||
          any(lengths(p) != 1L)) return(NULL)
    d <- data.frame(from = read(as.character(p$from), FALSE), to = read(as.character(p$to), TRUE),
                    reason = as.character(p$reason))
    if (!anyNA(d) && d$from <= d$to && nzchar(d$reason)) d
  })
  if (any(vapply(rows, is.null, TRUE))) return(wrong)
  list(table = do.call(rbind, rows))
}

# The models in use, as a list with one entry each: words not given are NA, files not given NULL.
.inception_models <- function(x, gauges, folder) {
  problems <- character(0)
  say <- function(...) problems <<- c(problems, paste0(...))
  words <- c("type", "river", "gauge", "description", "report", "score_from")
  files <- c("flow_file", "level_file")
  models <- lapply(as.list(x), function(m) {
    if (!is.list(m)) m <- list(name = m)
    odd <- setdiff(names(m), c("name", words, files, "exclude"))
    if (length(odd)) say("models does not know: ", paste(odd, collapse = ", "))
    if (!.one_text(m$name)) {
      say("each of models needs a name")
      return(NULL)
    }
    who <- paste0("model ", m$name, ": ")
    out <- list(name = m$name)
    for (key in words) {
      if (length(m[[key]]) > 1L) say(who, key, " must be one entry")
      out[[key]] <- if (length(m[[key]]) == 1L) as.character(m[[key]]) else NA_character_
    }
    for (key in files) {
      if (is.null(m[[key]])) next
      got <- .inception_file(m[[key]], folder)
      if (!is.null(got$problem)) say(who, key, got$problem)
      out[[key]] <- got$path
    }
    simulated <- sum(files %in% names(m))
    if (simulated == 2L) say(who, "give a flow_file or a level_file, not both")
    if (simulated && is.na(out$gauge)) say(who, "give the gauge its file is to be scored against")
    if (!is.na(out$gauge) && !out$gauge %in% gauges) {
      say(who, "gauge ", out$gauge, " is not one of river_gauges")
    }
    if (!is.na(out$score_from) && is.na(as.Date(out$score_from, format = "%Y-%m-%d"))) {
      say(who, "score_from must be a date such as \"2015-10-01\"")
    }
    left_out <- .inception_excluded(m$exclude)
    if (!is.null(left_out$problem)) say(who, left_out$problem)
    out$exclude <- left_out$table
    out
  })
  models <- Filter(Negate(is.null), models)
  if (anyDuplicated(.file_id(vapply(models, `[[`, "", "name")))) {
    say("two of models have the same name")
  }
  list(models = models, problems = unique(problems))
}

# An id as it can stand in a file's name.
.file_id <- function(id) gsub("[^A-Za-z0-9_-]", "_", id)

# Thresholds as a data frame: name, record (flow or level), value, target_area and lead_hours.
.inception_thresholds <- function(x) {
  if (!length(x)) return(list(table = NULL, problems = character(0)))
  wrong <- list(table = NULL, problems = paste(
    "each of thresholds needs a name and either a flow or a level, and may have a target_area and",
    "lead_hours, such as {name: Flood warning, level: 1.2}"))
  ok <- vapply(as.list(x), function(t) {
    is.list(t) && .one_text(t$name) &&
      !length(setdiff(names(t), c("name", "flow", "level", "target_area", "lead_hours"))) &&
      sum(c("flow", "level") %in% names(t)) == 1L && .one_number(c(t$flow, t$level)) &&
      (is.null(t$target_area) || length(t$target_area) == 1L) &&
      (is.null(t$lead_hours) || .one_number(t$lead_hours))
  }, logical(1))
  if (!all(ok)) return(wrong)
  table <- do.call(rbind, lapply(x, function(t) {
    data.frame(name = t$name, record = if (is.null(t$flow)) "level" else "flow",
               value = as.numeric(c(t$flow, t$level)),
               target_area = if (is.null(t$target_area)) "" else as.character(t$target_area),
               lead_hours = if (is.null(t$lead_hours)) NA_real_ else as.numeric(t$lead_hours))
  }))
  if (anyDuplicated(table[c("name", "record")])) {
    return(list(table = NULL, problems = "two thresholds have the same name"))
  }
  list(table = table, problems = character(0))
}

# What inception.yml says to do with one rain gauge's record: the hours to move it by, whether its
# logger keeps local time, whether to leave it out, or the spells to blank (a data frame of `from`
# and `to`, the days in full), and why.
.inception_decision <- function(g) {
  if (!is.list(g)) g <- list(id = g)
  who <- paste("rain gauge", if (length(g$id) == 1L) g$id else "")
  problems <- character(0)
  need <- function(ok, ...) if (!isTRUE(ok)) problems <<- c(problems, paste0(who, ": ", ...))
  shift <- g$shift_hours
  if (!is.null(shift)) {
    need(.one_number(shift) && shift != 0 && abs(shift) <= 24,
         "shift_hours must be a number of hours, no more than 24: -3 for a clock 3 hours late")
  }
  need(is.null(g$local_time) || isTRUE(g$local_time) || isFALSE(g$local_time),
       "local_time must be true or false")
  need(is.null(shift) || !isTRUE(g$local_time), "give shift_hours or local_time, not both")

  out <- g$leave_out
  blanked <- NULL
  if (!is.null(out) && !is.logical(out)) {
    # One spell may be given without a list round it.
    spells <- if (length(out) == 2L && all(lengths(out) == 1L)) list(out) else as.list(out)
    day <- function(v) {
      v <- as.character(v)
      if (length(v) == 1L && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", v)) {
        as.Date(v, optional = TRUE)
      } else {
        as.Date(NA)
      }
    }
    ends <- lapply(spells, function(p) if (length(p) == 2L) list(day(p[[1L]]), day(p[[2L]])))
    good <- vapply(ends, function(e) {
      length(e) == 2L && !is.na(e[[1L]]) && !is.na(e[[2L]]) && e[[1L]] <= e[[2L]]
    }, logical(1))
    need(length(spells) && all(good),
         "leave_out must be true, or spells such as [[\"2011-09-28\", \"2012-01-02\"]], each the ",
         "first day and the last")
    if (length(spells) && all(good)) {
      blanked <- data.frame(from = do.call(c, lapply(ends, `[[`, 1L)),
                            to = do.call(c, lapply(ends, `[[`, 2L)))
    }
  }
  need(!is.logical(out) || isTRUE(out) || isFALSE(out), "leave_out must be true, false or spells")
  decided <- !is.null(shift) || isTRUE(g$local_time) || isTRUE(out) || !is.null(blanked)
  need(!decided || (.one_text(g$reason)),
       "give the reason for ", paste(intersect(c("shift_hours", "local_time", "leave_out"), names(g)),
                                     collapse = " and "))
  list(problems = problems, shift_hours = if (.one_number(shift)) shift else 0,
       local_time = isTRUE(g$local_time), dropped = isTRUE(out), blanked = blanked,
       reason = if (decided && .one_text(g$reason)) g$reason else NA_character_)
}

# The gauges as a data frame, one row each. A gauge may be a WISKI ID alone.
.inception_gauges <- function(x) {
  if (!length(x)) return(list(table = NULL, problems = character(0)))
  problems <- character(0)
  known <- c("id", "name", "type", "saar", "elevation", "file", "x", "y", "shift_hours",
             "local_time", "leave_out", "reason")
  decided <- lapply(as.list(x), .inception_decision)
  problems <- unlist(lapply(decided, `[[`, "problems"))
  rows <- lapply(as.list(x), function(g) {
    if (!is.list(g)) g <- list(id = g)
    odd <- setdiff(names(g), known)
    if (length(odd)) {
      problems <<- c(problems, paste0("rain_gauges does not know: ", paste(odd, collapse = ", ")))
    }
    if (!is.character(g$id) || !nzchar(g$id)) {
      problems <<- c(problems, "each of rain_gauges needs an id, in quotes")
      g$id <- NA_character_
    }
    number <- function(v) if (is.numeric(v) && length(v) == 1L) as.numeric(v) else NA_real_
    word <- function(v) if (length(v) == 1L) as.character(v) else NA_character_
    data.frame(id = g$id, name = word(g$name), type = word(g$type), saar = number(g$saar),
               elevation = number(g$elevation), file = word(g$file), x = number(g$x),
               y = number(g$y))
  })
  out <- do.call(rbind, rows)
  for (key in c("shift_hours", "local_time", "dropped", "reason")) {
    out[[key]] <- unlist(lapply(decided, `[[`, key))
  }
  out$blanked <- lapply(decided, `[[`, "blanked")
  if (all(out$dropped)) problems <- c(problems, "leave_out leaves no rain gauge at all")
  for (key in c("id", "name")) {
    if (anyDuplicated(stats::na.omit(out[[key]]))) {
      problems <- c(problems, paste0("two of rain_gauges have the same ", key))
    }
  }
  list(table = out, problems = unique(problems))
}

.inception_limbs <- function(x, key) {
  if (!length(x)) return(list(table = NULL, problems = character(0)))
  keys <- c("from", "to", "C", "a", "n")
  ok <- vapply(x, function(l) {
    is.list(l) && setequal(names(l), keys) && all(vapply(l, is.numeric, logical(1)))
  }, logical(1))
  if (!all(ok)) {
    return(list(table = NULL,
                problems = paste("each of", key, "needs the numbers from, to, C, a and n")))
  }
  table <- do.call(rbind, lapply(x, function(l) as.data.frame(l[keys])))
  names(table) <- c("lower_level", "upper_level", "C", "a", "n")
  list(table = table, problems = character(0))
}
