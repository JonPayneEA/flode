# ============================================================ #
# Tool:         inception_radar
# Description:  HYRAD catchment rain against the weighted gauges, for the catchment and for each
#               river gauge's own, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       HYRAD exports, and the rain from the gauges
# Outputs:      Report blocks, tables and flags
# Dependencies: reach.io, reach.utils, reach.viz, S7
# ============================================================ #

# The rain in a HYRAD export against the gauges' weighted rain over the same area, `catchment`, by
# the day from 09:00 GMT: `daily`, each day both have; `table`, by water year; and `overall`, the
# difference as a percentage. Or `why` they cannot be compared.
.compare_radar <- function(file, id, catchment, step, period) {
  left <- function(why) list(why = why)
  if (is.null(catchment)) return(left("no gauge rain to compare it with"))
  gauge_step <- step
  got <- tryCatch({
    x <- reach.io::read_hyrad(file, id)
    .check(!S7::S7_inherits(x, reach.utils::FlodePotEvapData),
           "radar_file holds evaporation, not rain")
    step <- 60 * reach.utils::series_step_minutes(x)
    .check(is.finite(step) && step <= 3600, "radar_file must have a step of an hour or finer")
    time <- as.POSIXct(seq(as.numeric(period$start), as.numeric(period$end) - 1, by = step),
                       origin = "1970-01-01", tz = "UTC")
    v <- x@readings$value[match(as.numeric(time), as.numeric(x@readings$dateTime))]
    .check(any(is.finite(v)), "radar_file has nothing in these years")
    list(rain = cbind(Radar = v), time = time, step = step)
  }, error = function(e) conditionMessage(e))
  if (is.character(got)) return(left(got))
  radar <- .inception_daily(got)
  gauges <- .inception_daily(list(rain = cbind(Gauges = catchment$rain_mm),
                                  time = catchment$time, step = gauge_step))
  day <- intersect(as.numeric(radar$day), as.numeric(gauges$day))
  both <- cbind(Gauges = gauges$rain[match(day, as.numeric(gauges$day)), 1L],
                Radar = radar$rain[match(day, as.numeric(radar$day)), 1L])
  # Only the days both have, or the one with more days would have more rain.
  both[!stats::complete.cases(both), ] <- NA
  if (all(is.na(both))) return(left("no day is whole in both the radar and the gauges"))
  daily <- list(day = as.Date(day, origin = "1970-01-01"), rain = both)
  year <- reach.utils::water_year(as.POSIXct(daily$day) + 9 * 3600)
  totals <- rowsum(both, year, na.rm = TRUE)
  days <- as.vector(rowsum(as.numeric(!is.na(both[, 1L])), year))
  table <- data.frame(
    water_year = c(reach.utils::water_year_label(as.integer(rownames(totals))), "All"),
    days = c(days, sum(days)), gauges_mm = c(totals[, 1L], sum(totals[, 1L])),
    radar_mm = c(totals[, 2L], sum(totals[, 2L])))
  table$difference_pct <- ifelse(table$gauges_mm > 0,
                                 100 * (table$radar_mm / table$gauges_mm - 1), NA)
  rownames(table) <- NULL
  list(daily = daily, table = table, overall = table$difference_pct[nrow(table)])
}

# More than `least_pct` apart, in words, or NULL.
.radar_flag <- function(overall, least_pct = 20) {
  if (is.na(overall) || abs(overall) <= least_pct) return(NULL)
  sprintf("The radar has %.0f%% %s rain than the weighted gauges.", abs(overall),
          if (overall > 0) "more" else "less")
}

.radar_note <- function() {
  reach.utils::report_note(
    "The gauges are weighted as above. A steady slope away from one to one is bias; a bend is",
    "a change in the radar or in a gauge.")
}

# The settings with one river gauge's own HYRAD export, `what` ("radar" or "evaporation"), standing
# for the whole catchment, where the catchment has none of its own and the gauge's area is the
# whole of it.
.hyrad_for_whole <- function(s, rivers, whole, what) {
  if (length(rivers) != 1L || !(whole || is.null(rivers[[1L]]$boundary))) return(s)
  g <- rivers[[1L]]
  file <- paste0(what, "_file")
  id <- paste0(what, "_id")
  if (is.null(s[[file]])) {
    s[[file]] <- g[[file]]
    s[[id]] <- if (!is.na(g[[id]])) g[[id]]
  } else if (is.null(g[[file]]) && is.null(s[[id]]) && !is.na(g[[id]])) {
    s[[id]] <- g[[id]]
  } else {
    return(s)
  }
  s[[paste0(what, "_moved")]] <- TRUE
  s
}

# The whole catchment's radar rain against its gauges' weighted rain.
.part_radar <- function(rain, catchment, s, period) {
  if (is.null(s$radar_file)) return(NULL)
  got <- .compare_radar(s$radar_file, s$radar_id, catchment, rain$step, period)
  if (!is.null(got$why)) return(list(left_out = c("Radar rain" = got$why)))
  list(
    table = got$table, flags = .radar_flag(got$overall),
    blocks = c(
      list(.h3("Radar against the gauges"),
           .show(.pct_round(got$table), "Rain on the days both have"),
           .inception_chart("cumulative_radar", function() .cumulative_chart(got$daily, s),
                            "Radar and gauge rain added up through each water year",
                            .years_height(s))),
      .inception_double_mass(got$daily, c("Radar", "Gauges"), "double_mass_radar"),
      list(.radar_note())))
}

# Each river gauge's radar rain against the weighted rain of its own catchment, `river_rain`, by the
# gauge's name. `headed` says that the whole catchment's has already put the heading in.
.part_river_radar <- function(rivers, rain, river_rain, catchment, s, period, headed) {
  has <- vapply(rivers, function(g) !is.null(g$radar_file) || !is.na(g$radar_id), logical(1))
  if (!any(has) || isTRUE(s$radar_moved)) return(NULL)
  rivers_with <- rivers[has]
  got <- lapply(rivers_with, function(g) {
    own <- river_rain[[g$name]]
    # One river gauge with no boundary of its own has the whole catchment.
    if (is.null(own) && length(rivers) == 1L && is.null(g$boundary)) own <- catchment
    if (is.null(own) && !is.null(rain$rain)) {
      return(list(why = if (is.null(g$boundary)) {
        "it needs the gauges' rain over the same area: give a boundary_file"
      } else {
        "the gauges could not be weighted over its boundary"
      }))
    }
    file <- if (is.null(g$radar_file)) s$radar_file else g$radar_file
    .compare_radar(file, if (!is.na(g$radar_id)) g$radar_id, own, rain$step, period)
  })
  names(got) <- vapply(rivers_with, `[[`, "", "name")
  bad <- vapply(got, function(r) !is.null(r$why), logical(1))
  left_out <- if (any(bad)) {
    stats::setNames(vapply(got[bad], `[[`, "", "why"), paste(names(got)[bad], "radar rain"))
  }
  got <- got[!bad]
  if (!length(got)) return(list(left_out = left_out))
  ids <- vapply(rivers_with[!bad], function(g) .file_id(g$id), "")
  table <- do.call(rbind, lapply(names(got), function(n) cbind(station = n, got[[n]]$table)))
  overall <- table[table$water_year == "All", names(table) != "water_year"]
  names(overall)[1L] <- "river_gauge"
  years <- unique(table$water_year)
  by_year <- data.frame(years, vapply(got, function(r) {
    round(r$table$difference_pct[match(years, r$table$water_year)], 1)
  }, numeric(length(years))))
  names(by_year) <- c("Water year", names(got))
  list(
    table = table, left_out = left_out,
    flags = unlist(lapply(names(got), function(n) {
      flag <- .radar_flag(got[[n]]$overall)
      if (length(flag)) paste0(n, ": ", sub("^The", "the", flag))
    })),
    blocks = c(
      list(if (!headed) .h3("Radar against the gauges"),
           reach.utils::report_heading("Over each river gauge's catchment", 4L),
           .show(.pct_round(overall), "Rain on the days both have"),
           reach.utils::report_table(by_year[c(by_year[[1L]] != "All"), , drop = FALSE],
                                     "The radar's difference from the gauges, %")),
      unlist(Map(function(r, n, id) {
        .inception_double_mass(r$daily, c("Radar", "Gauges"), paste0("double_mass_radar_", id),
                               titles = paste0(n, c(", radar", ", gauges")))
      }, got, names(got), ids), recursive = FALSE, use.names = FALSE),
      if (!headed) list(.radar_note())))
}
