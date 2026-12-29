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
  list(from_year = NULL, to_year = NULL, river_station = NULL, flow_file = NULL,
       level_file = NULL, rain_gauges = NULL, boundary_file = NULL, catchment_saar = NULL,
       hypsometric_file = NULL, ratings_file = NULL, rating_station_id = NULL,
       rating_limbs = NULL, flow_thresholds = NULL, level_thresholds = NULL,
       performance_file = NULL, performance_events = 10, event_hours = 72,
       data_folder = "data", output_folder = "inception", min_coverage = 0.9, pdm_files = TRUE)
}

# The settings in a catchment's folder, checked. Every problem is named at once. The files come back
# as full paths, the gauges as a data frame and the thresholds as named numbers.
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
  one <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  text <- function(x) is.character(x) && length(x) == 1L && nzchar(x)
  whole <- function(x) one(x) && x == floor(x)

  need(whole(s$from_year) && whole(s$to_year) && s$from_year <= s$to_year,
       "from_year and to_year must be whole years, the first no later than the last")
  need(is.null(s$river_station) || text(s$river_station),
       "river_station must be in quotes, or a leading zero is lost")
  need(one(s$min_coverage) && s$min_coverage > 0 && s$min_coverage <= 1,
       "min_coverage must be above 0 and no more than 1")
  need(whole(s$performance_events) && s$performance_events >= 1,
       "performance_events must be a whole number of 1 or more")
  need(one(s$event_hours) && s$event_hours >= 0, "event_hours must be 0 or more")
  need(isTRUE(s$pdm_files) || isFALSE(s$pdm_files), "pdm_files must be true or false")
  need(is.null(s$catchment_saar) || (one(s$catchment_saar) && s$catchment_saar > 0),
       "catchment_saar must be a number above 0")
  need(text(s$data_folder), "data_folder must be a folder's name")
  need(text(s$output_folder), "output_folder must be a folder's name")
  for (key in c("flow_thresholds", "level_thresholds")) {
    v <- s[[key]]
    if (is.null(v)) next
    ok <- !is.null(names(v)) && all(vapply(v, one, logical(1)))
    need(ok, key, " must be names and numbers, such as {QMED: 5.6}")
    if (ok) s[[key]] <- unlist(v)
  }
  gauges <- .inception_gauges(s$rain_gauges)
  problems <- c(problems, gauges$problems)
  s$rain_gauges <- gauges$table
  limbs <- .inception_limbs(s$rating_limbs)
  problems <- c(problems, limbs$problems)
  s$rating_limbs <- limbs$table
  need(is.null(s$ratings_file) || is.null(s$rating_limbs),
       "give ratings_file or rating_limbs, not both")
  need(is.null(s$performance_file) || !is.null(s$river_station),
       "performance_file needs river_station, to know whose events to list")
  need(!is.null(s$river_station) || !is.null(s$flow_file) || !is.null(s$level_file) ||
         !is.null(s$rain_gauges),
       "give a river_station, a flow or level file, or some rain_gauges")

  if (text(s$data_folder)) {
    in_data <- function(f) file.path(.inception_path(folder, s$data_folder), f)
    for (key in c("flow_file", "level_file", "boundary_file", "hypsometric_file", "ratings_file",
                  "performance_file")) {
      if (is.null(s[[key]])) next
      if (!text(s[[key]])) {
        need(FALSE, key, " must be a file's name")
        next
      }
      s[[key]] <- .inception_path(in_data(""), s[[key]])
      need(file.exists(s[[key]]), key, ": there is no file at ", s[[key]])
    }
    if (!is.null(s$rain_gauges)) {
      has <- !is.na(s$rain_gauges$file)
      s$rain_gauges$file[has] <- in_data(s$rain_gauges$file[has])
      gone <- s$rain_gauges$file[has & !file.exists(s$rain_gauges$file)]
      need(!length(gone), "rain_gauges: there is no file at ", paste(gone, collapse = ", "))
    }
  }
  .check(!length(problems), paste0("inception.yml needs putting right:\n  - ",
                                   paste(problems, collapse = "\n  - ")))
  s$output_folder <- .inception_path(folder, s$output_folder)
  s
}

# A path as it is, if it is a full one, or in `folder`.
.inception_path <- function(folder, path) {
  if (grepl("^([A-Za-z]:|[/\\\\~])", path)) path else file.path(sub("/$", "", folder), path)
}

# The gauges as a data frame, one row each. A gauge may be a WISKI ID alone.
.inception_gauges <- function(x) {
  if (is.null(x)) return(list(table = NULL, problems = character(0)))
  problems <- character(0)
  known <- c("id", "name", "saar", "elevation", "file", "x", "y")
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
    data.frame(id = g$id, name = if (is.null(g$name)) g$id else word(g$name), saar = number(g$saar),
               elevation = number(g$elevation), file = word(g$file), x = number(g$x),
               y = number(g$y))
  })
  out <- do.call(rbind, rows)
  for (key in c("id", "name")) {
    if (anyDuplicated(stats::na.omit(out[[key]]))) {
      problems <- c(problems, paste0("two of rain_gauges have the same ", key))
    }
  }
  list(table = out, problems = unique(problems))
}

.inception_limbs <- function(x) {
  if (is.null(x)) return(list(table = NULL, problems = character(0)))
  keys <- c("from", "to", "C", "a", "n")
  ok <- vapply(x, function(l) {
    is.list(l) && setequal(names(l), keys) && all(vapply(l, is.numeric, logical(1)))
  }, logical(1))
  if (!all(ok)) {
    return(list(table = NULL,
                problems = "each of rating_limbs needs the numbers from, to, C, a and n"))
  }
  table <- do.call(rbind, lapply(x, function(l) as.data.frame(l[keys])))
  names(table) <- c("lower_level", "upper_level", "C", "a", "n")
  list(table = table, problems = character(0))
}
