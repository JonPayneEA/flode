# ============================================================ #
# Tool:         inception_evaporation
# Description:  HYRAD's potential evaporation by the year and for PDM, for the catchment and for
#               each river gauge's own, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       HYRAD exports, and the weighted rain from the gauges
# Outputs:      Report blocks, tables, flags and series
# Dependencies: ggplot2, reach.io, reach.utils, reach.viz, S7
# ============================================================ #

# The potential evaporation in a HYRAD export every 15 minutes over the period, as `time` and
# `evaporation_mm`. HYRAD's times are the start of each step, and a step is spread evenly.
.read_evaporation <- function(file, id, period) {
  x <- reach.io::read_hyrad(file, id)
  .check(S7::S7_inherits(x, reach.utils::FlodePotEvapData),
         "evaporation_file holds rain, not evaporation")
  step <- 60 * reach.utils::series_step_minutes(x)
  .check(is.finite(step) && step <= 86400 && step %% 900 == 0,
         "evaporation_file must have a step of a day or finer, in whole quarter hours")
  time <- seq(as.numeric(period$start), as.numeric(period$end) - 1, by = 900)
  from <- as.numeric(x@readings$dateTime)
  at <- findInterval(time, from)
  at[at == 0L] <- NA
  value <- x@readings$value[at] * 900 / step
  value[time - from[at] >= step] <- NA
  .check(any(is.finite(value)), "evaporation_file has nothing in these years")
  data.frame(time = as.POSIXct(time, origin = "1970-01-01", tz = "UTC"), evaporation_mm = value)
}

# One area's evaporation: its `series`; `daily`, from 09:00 GMT; `missing`, the days it lacks; and
# `table`, by water year. With `rain` over the same area, the table has only the days both have.
.area_evaporation <- function(file, id, rain, step, period) {
  series <- tryCatch(.read_evaporation(file, id, period), error = function(e) conditionMessage(e))
  if (is.character(series)) return(list(why = series))
  daily <- .inception_daily(list(rain = cbind(Evaporation = series$evaporation_mm),
                                 time = series$time, step = 900))
  missing <- sum(is.na(series$evaporation_mm)) / 96
  if (!is.null(rain)) {
    fallen <- .inception_daily(list(rain = cbind(Rain = rain$rain_mm), time = rain$time,
                                    step = step))
    both <- cbind(Rain = fallen$rain[match(daily$day, fallen$day), 1L],
                  Evaporation = daily$rain[, 1L])
    both[!stats::complete.cases(both), ] <- NA
    if (any(!is.na(both))) daily$rain <- both
  }
  depth <- daily$rain
  year <- reach.utils::water_year(as.POSIXct(daily$day) + 9 * 3600)
  totals <- rowsum(depth, year, na.rm = TRUE)
  days <- as.vector(rowsum(as.numeric(!is.na(depth[, 1L])), year))
  has_rain <- "Rain" %in% colnames(depth)
  table <- data.frame(
    water_year = c(reach.utils::water_year_label(as.integer(rownames(totals))), "All"),
    days = c(days, sum(days)),
    rain_mm = if (has_rain) c(totals[, "Rain"], sum(totals[, "Rain"])) else NA_real_,
    evaporation_mm = c(totals[, "Evaporation"], sum(totals[, "Evaporation"])), row.names = NULL)
  list(series = series, daily = daily, table = table, missing = missing)
}

# The evaporation over the whole catchment and over each river gauge's, with the rain on each. The
# river gauges' `river_rain` is by the gauge's name.
.part_evaporation <- function(rivers, river_rain, catchment, step, s, period) {
  areas <- list()
  if (!is.null(s$evaporation_file)) {
    areas <- list(list(name = "Whole catchment", id = NULL, file = s$evaporation_file,
                       key = s$evaporation_id, rain = catchment))
  }
  if (!isTRUE(s$evaporation_moved)) {
    for (g in rivers) {
      if (is.null(g$evaporation_file) && is.na(g$evaporation_id)) next
      areas <- c(areas, list(list(
        name = g$name, id = .file_id(g$id),
        file = if (is.null(g$evaporation_file)) s$evaporation_file else g$evaporation_file,
        key = if (!is.na(g$evaporation_id)) g$evaporation_id, rain = river_rain[[g$name]])))
    }
  }
  if (!length(areas)) return(NULL)
  names(areas) <- vapply(areas, `[[`, "", "name")
  got <- lapply(areas, function(a) .area_evaporation(a$file, a$key, a$rain, step, period))
  bad <- vapply(got, function(e) !is.null(e$why), logical(1))
  left_out <- if (any(bad)) {
    stats::setNames(vapply(got[bad], `[[`, "", "why"), paste(names(got)[bad], "evaporation"))
  }
  got <- got[!bad]
  if (!length(got)) return(list(left_out = left_out))
  missing <- vapply(got, `[[`, 0, "missing")
  flags <- sprintf("%s: the evaporation lacks %s %s. Fill what is missing before PDM uses it.",
                   names(got), format(round(missing, 1), trim = TRUE, drop0trailing = TRUE),
                   ifelse(missing == 1, "day", "days"))[missing > 0]
  table <- do.call(rbind, lapply(names(got), function(n) cbind(area = n, got[[n]]$table)))
  shown <- table
  shown[c("rain_mm", "evaporation_mm")] <- round(shown[c("rain_mm", "evaporation_mm")])
  if (all(is.na(shown$rain_mm))) shown$rain_mm <- NULL
  if (length(got) == 1L) shown$area <- NULL
  first <- got[[1L]]
  list(
    table = table, flags = flags, left_out = left_out, series = lapply(got, `[[`, "series"),
    files = lapply(names(got), function(n) {
      id <- areas[[n]]$id
      list(name = paste(c("evaporation", id), collapse = "_"), series = got[[n]]$series,
           holds = if (is.null(id)) "Potential evaporation" else {
             paste("Potential evaporation on the catchment of", n)
           })
    }),
    blocks = list(
      .h3("Potential evaporation"),
      .show(shown, if (is.null(shown$rain_mm)) "Evaporation" else {
        "Rain and potential evaporation, on the days both have"
      }),
      if ("Rain" %in% colnames(first$daily$rain)) {
        .inception_chart("cumulative_evaporation", function() {
          .cumulative_chart(first$daily, s) + ggplot2::labs(y = "Total since 1 October (mm)")
        }, paste("Rain and potential evaporation added up through each water year:",
                 tolower(names(got)[1L])), .years_height(s))
      },
      reach.utils::report_note(
        "HYRAD's time is taken as the start of each step, so a day's evaporation is for the 24",
        "hours from then. It is spread evenly over them, night included. It is what could",
        "evaporate, not what did.")))
}
