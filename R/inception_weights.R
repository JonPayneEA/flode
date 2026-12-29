# ============================================================ #
# Tool:         inception_weights
# Description:  Rain gauge weights and rain for the catchment and for each river gauge's own, for
#               inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       The rain gauges as read, the boundaries and the settings
# Outputs:      Report blocks, weights, tables, flags and rain
# Dependencies: reach.basin, reach.forcing, reach.utils, data.table
# ============================================================ #

# The rain gauges `g` weighted over a boundary: `weights`, or NULL and `why` there are none; and
# `no_saar`, why they are not adjusted for average annual rain, or NULL if they are.
.weigh_gauges <- function(g, boundary, saar) {
  lost <- g$name[!is.finite(g$x) | !is.finite(g$y)]
  if (length(lost)) return(list(why = paste("no position for", paste(lost, collapse = ", "))))
  weights <- suppressMessages(reach.basin::thiessen_weights(
    data.frame(notation = g$name, easting = g$x, northing = g$y), boundary))
  if (is.null(saar) || is.na(saar) || anyNA(g$saar[as.numeric(weights) > 0])) {
    return(list(weights = weights,
                no_saar = "it needs catchment_saar and a saar for every gauge with a weight"))
  }
  list(weights = reach.basin::saar_adjusted_weights(
    weights, data.frame(notation = g$name, saar = g$saar), saar))
}

.factor_note <- function() {
  reach.utils::report_note("factor multiplies a gauge's rain, for a gauge drier or wetter over the",
                           "long term than the catchment.")
}

.part_weights <- function(rain, boundary, s) {
  if (is.null(rain$rain)) return(list())
  blocks <- list(.h3("Gauge weights"))
  left <- character(0)
  flags <- character(0)
  g <- rain$gauges
  table <- NULL
  got <- if (is.null(boundary)) {
    list(why = "no boundary_file, so the gauges are averaged equally")
  } else {
    .weigh_gauges(g, boundary, s$catchment_saar)
  }
  weights <- got$weights
  if (is.null(weights)) {
    left <- c("Thiessen weights" = got$why)
  } else {
    none <- names(weights)[as.numeric(weights) == 0]
    if (length(none)) {
      flags <- sprintf("%s has no weight: another gauge is nearer to all of the catchment.", none)
    }
    if (!is.null(got$no_saar)) left <- c("SAAR adjustment" = got$no_saar)
    table <- data.frame(gauge = names(weights), weight = as.numeric(weights))
    if (length(weights@factors)) table$factor <- as.numeric(weights@factors)
    area <- attr(boundary, "area_km2")
    blocks <- c(blocks, list(
      .show(table, sprintf("Thiessen weights over the catchment, %.1f km2", area)),
      if (length(weights@factors)) .factor_note()))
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
      .show(by_height, "Weights by elevation band, for comparison")))
  }
  if (length(blocks) == 1L) blocks <- list()
  list(weights = weights, table = table, flags = flags, left_out = left, blocks = blocks)
}

.catchment_rain <- function(rain, weights) {
  if (is.null(rain$rain)) return(NULL)
  data.frame(time = rain$time, rain_mm = if (is.null(weights)) {
    reach.forcing::areal_rainfall(rain$rain)
  } else {
    reach.forcing::areal_rainfall(rain$rain, weights)
  })
}

# Each river gauge with its `boundary` read, or `boundary_why` it could not be, and its
# `catchment_saar` taken from its FEH descriptors where inception.yml gives none.
.with_boundary <- function(g) {
  if (is.null(g$boundary_file)) return(g)
  got <- tryCatch(reach.forcing::read_boundary(g$boundary_file), error = conditionMessage)
  if (is.character(got)) g$boundary_why <- got else g$boundary <- got
  about <- if (!is.null(g$descriptors_file)) {
    tryCatch(.inception_descriptors(g$descriptors_file), error = function(e) NULL)
  }
  if (is.na(g$catchment_saar) && "SAAR" %in% names(about)) g$catchment_saar <- about[["SAAR"]]
  if ("AREA" %in% names(about)) g$feh_area <- about[["AREA"]]
  g
}

# The weights and rain of each river gauge's own catchment. A gauge without a boundary of its own
# has none here: the whole catchment's rain is all there is for it. `least_pct` between a
# boundary's area and the descriptors' is flagged.
.part_river_rain <- function(rivers, rain, s, least_pct = 10) {
  has <- vapply(rivers, function(g) !is.null(g$boundary), logical(1))
  names <- vapply(rivers, `[[`, "", "name")
  left <- function(who, why) stats::setNames(why, paste(who, "own rain"))
  left_out <- unlist(lapply(rivers[!has], function(g) {
    if (!is.null(g$boundary_why)) return(left(g$name, g$boundary_why))
    if (length(rivers) > 1L && !is.null(rain$rain)) {
      left(g$name, "no boundary_file of its own, so there is only the whole catchment's rain")
    }
  }))
  flags <- unlist(lapply(rivers[has], function(g) {
    area <- attr(g$boundary, "area_km2")
    if (!is.null(g$feh_area) && abs(area / g$feh_area - 1) > least_pct / 100) {
      sprintf("%s: its boundary encloses %.1f km2, but its descriptors give an AREA of %.1f km2.",
              g$name, area, g$feh_area)
    }
  }))
  if (!any(has) || is.null(rain$rain)) return(list(left_out = left_out, flags = flags))
  got <- lapply(rivers[has], function(g) .weigh_gauges(rain$gauges, g$boundary, g$catchment_saar))
  names(got) <- names[has]
  bad <- vapply(got, function(w) is.null(w$weights), logical(1))
  for (n in names(got)[bad]) left_out <- c(left_out, left(n, got[[n]]$why))
  got <- got[!bad]
  if (!length(got)) return(list(left_out = left_out, flags = flags))
  adjusted <- vapply(got, function(w) is.null(w$no_saar), logical(1))
  if (any(!adjusted)) {
    left_out <- c(left_out, stats::setNames(
      vapply(got[!adjusted], `[[`, "", "no_saar"), paste(names(got)[!adjusted], "SAAR adjustment")))
  }
  river_rain <- lapply(got, function(w) .catchment_rain(rain, w$weights))
  table <- do.call(rbind, lapply(names(got), function(n) {
    w <- got[[n]]$weights
    data.frame(station = n, gauge = names(w), weight = as.numeric(w),
               factor = if (length(w@factors)) as.numeric(w@factors) else 1)
  }))
  list(rain = river_rain, table = table, flags = flags, left_out = left_out,
       blocks = .river_rain_blocks(rivers[match(names(got), names)], got, river_rain, table,
                                   adjusted, rain, s))
}

.river_rain_blocks <- function(rivers, got, river_rain, table, adjusted, rain, s) {
  wide <- function(what) {
    # An index and not a name: a river gauge and a rain gauge may share one.
    out <- data.frame(rain$gauges$name, matrix(table[[what]], ncol = length(got)))
    names(out) <- c("Rain gauge", names(got))
    out
  }
  annual <- reach.forcing::average_annual_rain(
    vapply(river_rain, `[[`, numeric(length(rain$time)), "rain_mm"), rain$time,
    min_coverage = s$min_coverage)
  annual <- annual[match(names(got), annual$gauge), ]
  size <- data.frame(
    river_gauge = names(got),
    area_km2 = vapply(rivers, function(g) attr(g$boundary, "area_km2"), 0),
    catchment_saar_mm = vapply(rivers, `[[`, 0, "catchment_saar"),
    average_rain_mm = annual$average_mm, years = annual$years, row.names = NULL)
  names(size)[2:3] <- c("area (km2)", "catchment SAAR (mm)")
  list(
    reach.utils::report_heading("For each river gauge", 4L),
    reach.utils::report_table(wide("weight"), "Thiessen weights over each river gauge's catchment"),
    if (any(adjusted)) {
      reach.utils::report_table(wide("factor"), "The factor on each gauge's rain, for its SAAR")
    },
    if (any(adjusted)) .factor_note(),
    .show(size, "Each catchment, and its average annual rain over the years full enough"),
    if (s$pdm_files) {
      reach.utils::report_note("Each river gauge's rain is a file of its own for PDM for PCs.")
    })
}
