# ============================================================ #
# Tool:         inception_radar
# Description:  HYRAD catchment rain against the weighted gauges, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       A HYRAD export, and the rain from the gauges
# Outputs:      Report blocks, a table and flags
# Dependencies: reach.io, reach.utils, reach.viz, S7
# ============================================================ #

# The rain HYRAD gives the catchment against the gauges' weighted rain, by the day from 09:00 GMT.
# `least_pct` apart over the days both have is flagged.
.part_radar <- function(rain, catchment, s, period, least_pct = 20) {
  if (is.null(s$radar_file)) return(NULL)
  left <- function(why) list(left_out = c("Radar rain" = why))
  if (is.null(catchment)) return(left("no gauge rain to compare it with"))
  got <- tryCatch({
    x <- reach.io::read_hyrad(s$radar_file)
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
                                  time = catchment$time, step = rain$step))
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
  overall <- table$difference_pct[nrow(table)]
  list(
    table = table,
    flags = if (!is.na(overall) && abs(overall) > least_pct) {
      sprintf("The radar has %.0f%% %s rain than the weighted gauges.", abs(overall),
              if (overall > 0) "more" else "less")
    },
    blocks = c(
      list(.h3("Radar against the gauges"),
           .show(.pct_round(table), "Rain on the days both have"),
           .inception_chart("cumulative_radar", function() .cumulative_chart(daily, s),
                            "Radar and gauge rain added up through each water year",
                            .years_height(s))),
      .inception_double_mass(daily, c("Radar", "Gauges"), "double_mass_radar"),
      list(reach.utils::report_note(
        "The gauges are weighted as above. A steady slope away from one to one is bias; a bend is",
        "a change in the radar or in a gauge."))))
}
