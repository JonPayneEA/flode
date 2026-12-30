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
# Dependencies: reach.basin, reach.forcing, reach.utils, data.table, sf
# ============================================================ #

# The column that holds each dataset in the team's shapefiles of average annual rain.
.saar_columns <- c(HadUK_1991_2020 = "1991to2020", HadUK_1961_1990 = "1961to1990",
                   FEH_1961_1990 = "1961to90")

# A grid of average annual rain round the points `x` and `y`, as `cells` (a square and its `saar`
# each) and the `dataset` it is: from NetCDF, or from a shapefile or a GeoPackage of points or of
# squares.
.read_saar <- function(path, dataset, x, y, margin = 2000) {
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  .check(length(x) > 0L, "saar_file needs a boundary or the gauges' positions")
  extent <- c(min(x) - margin, max(x) + margin, min(y) - margin, max(y) + margin)
  if (grepl("[.]nc$", path, ignore.case = TRUE)) {
    grid <- reach.forcing::read_lta_grid(path, extent)
    at <- expand.grid(x = grid$x, y = grid$y)
    cells <- sf::st_as_sf(cbind(at, saar = as.vector(grid$values)), coords = c("x", "y"),
                          crs = 27700)
  } else {
    # Not read_sf(), which needs tibble; `optional` keeps a name such as 1991to2020 as it is.
    cells <- sf::st_read(path, quiet = TRUE, optional = TRUE)
    .check(!is.na(sf::st_crs(cells)),
           paste("saar_file does not say what its coordinates are:", path))
    column <- intersect(c(.saar_columns[[dataset]], "saar"), names(cells))
    .check(length(column) > 0L, paste0(
      "saar_file has no column ", .saar_columns[[dataset]], " or saar, for ", dataset,
      ". It has: ", paste(setdiff(names(cells), attr(cells, "sf_column")), collapse = ", ")))
    cells <- sf::st_sf(saar = as.numeric(cells[[column[1L]]]), geometry = sf::st_geometry(cells))
    cells <- sf::st_transform(cells, 27700)
    centre <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(cells))))
    cells <- cells[centre[, 1L] >= extent[1L] & centre[, 1L] <= extent[2L] &
                     centre[, 2L] >= extent[3L] & centre[, 2L] <= extent[4L], ]
    .check(nrow(cells) > 0L, "saar_file has no cells near the catchment")
  }
  if (all(sf::st_geometry_type(cells) == "POINT")) {
    apart <- diff(sort(unique(round(sf::st_coordinates(cells)[, 1L]))))
    .check(length(apart) > 0L && min(apart) >= 100,
           "the points in saar_file are not a grid on British National Grid")
    cells <- sf::st_buffer(cells, min(apart) / 2, endCapStyle = "SQUARE", joinStyle = "MITRE")
  }
  list(cells = cells, dataset = dataset)
}

# The grid's average annual rain at each rain gauge; NA where it has none or the gauge no position.
.saar_of_gauges <- function(g, grid) {
  saar <- rep(NA_real_, nrow(g))
  has <- is.finite(g$x) & is.finite(g$y)
  if (any(has)) {
    at <- data.frame(notation = g$name, easting = g$x, northing = g$y)[has, ]
    saar[has] <- suppressWarnings(reach.basin::saar_at_gauges(at, grid$cells, grid$dataset))$saar
  }
  saar
}

# The weights adjusted by the grid, as .weigh_gauges() gives them.
.adjust_by_grid <- function(weights, g, boundary, grid) {
  said <- character(0)
  got <- tryCatch(withCallingHandlers({
    areas <- reach.basin::saar_at_areas(weights, boundary, grid$cells, grid$dataset)
    reach.basin::saar_adjusted_weights(
      weights, data.frame(notation = g$name, saar = g$saar, dataset = grid$dataset), areas)
  }, warning = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  }), error = conditionMessage)
  if (is.character(got)) return(list(weights = weights, no_saar = got, flags = said))
  share <- as.numeric(got)
  list(weights = got, flags = said, saar = sum((share * got@gauges$area_saar)[share > 0]))
}

# What the factors come to for PDM: its rainfac, and weights that sum to 1 to go with it.
.pdm_weights <- function(weights) {
  scaled <- as.numeric(weights) * as.numeric(weights@factors)
  list(rainfac = sum(scaled), weight = scaled / sum(scaled))
}

# The rain gauges `g` weighted over a boundary: `weights`, or NULL and `why` there are none;
# `no_saar`, why they are not adjusted for average annual rain, or NULL if they are; and the
# catchment's `saar`. The adjustment is by `grid` if there is one, or else by one figure, `saar`.
.weigh_gauges <- function(g, boundary, saar, grid = NULL) {
  lost <- g$name[!is.finite(g$x) | !is.finite(g$y)]
  if (length(lost)) return(list(why = paste("no position for", paste(lost, collapse = ", "))))
  weights <- suppressMessages(reach.basin::thiessen_weights(
    data.frame(notation = g$name, easting = g$x, northing = g$y), boundary))
  if (!is.null(grid)) return(.adjust_by_grid(weights, g, boundary, grid))
  if (is.null(saar) || is.na(saar) || anyNA(g$saar[as.numeric(weights) > 0])) {
    return(list(weights = weights,
                no_saar = paste("it needs saar_file, or catchment_saar and a saar for every gauge",
                                "with a weight")))
  }
  list(saar = saar, weights = reach.basin::saar_adjusted_weights(
    weights, data.frame(notation = g$name, saar = g$saar), saar))
}

.factor_note <- function(grid = NULL) {
  reach.utils::report_note(
    if (is.null(grid)) {
      paste("factor multiplies a gauge's rain, for a gauge drier or wetter over the long term than",
            "the catchment.")
    } else {
      paste0("factor multiplies a gauge's rain: the SAAR of the area it stands for over the SAAR ",
             "at the gauge, both from ", grid$dataset, ".")
    },
    "The rain files already have it, so give PDM a rainfac of 1 with them. To weight the gauges in",
    "PDM, use the PDM weights and their rainfac.")
}

.part_weights <- function(rain, boundary, s, grid = NULL) {
  if (is.null(rain$rain)) return(list())
  blocks <- list(.h3("Gauge weights"))
  left <- character(0)
  flags <- character(0)
  g <- rain$gauges
  table <- NULL
  got <- if (is.null(boundary)) {
    list(why = "no boundary_file, so the gauges are averaged equally")
  } else {
    .weigh_gauges(g, boundary, s$catchment_saar, grid)
  }
  weights <- got$weights
  if (is.null(weights)) {
    left <- c("Thiessen weights" = got$why)
  } else {
    none <- names(weights)[as.numeric(weights) == 0]
    if (length(none)) {
      flags <- sprintf("%s has no weight: another gauge is nearer to all of the catchment.", none)
    }
    flags <- c(flags, got$flags)
    if (!is.null(got$no_saar)) left <- c("SAAR adjustment" = got$no_saar)
    table <- data.frame(gauge = names(weights), weight = as.numeric(weights))
    if (length(weights@factors)) {
      pdm <- .pdm_weights(weights)
      table <- cbind(table, saar_at_gauge = weights@gauges$saar,
                     saar_of_area = weights@gauges$area_saar,
                     factor = as.numeric(weights@factors), pdm_weight = pdm$weight)
    }
    area <- attr(boundary, "area_km2")
    shown <- table
    names(shown) <- c("gauge", "weight", "SAAR at gauge (mm)", "SAAR of its area (mm)", "factor",
                      "PDM weight")[seq_along(shown)]
    blocks <- c(blocks, list(
      .show(shown, sprintf("Thiessen weights over the catchment, %.1f km2", area)),
      if (length(weights@factors)) {
        reach.utils::report_text(sprintf(
          "The catchment's SAAR is %.0f mm. The rainfac that goes with the PDM weights is %.3f.",
          got$saar, pdm$rainfac))
      },
      if (length(weights@factors)) .factor_note(grid)))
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
.part_river_rain <- function(rivers, rain, s, grid = NULL, least_pct = 10) {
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
  got <- lapply(rivers[has], function(g) {
    .weigh_gauges(rain$gauges, g$boundary, g$catchment_saar, grid)
  })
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
  flags <- c(flags, unlist(lapply(names(got), function(n) {
    if (length(got[[n]]$flags)) paste0(n, ": ", got[[n]]$flags)
  })))
  river_rain <- lapply(got, function(w) .catchment_rain(rain, w$weights))
  table <- do.call(rbind, lapply(names(got), function(n) {
    w <- got[[n]]$weights
    if (!length(w@factors)) {
      return(data.frame(station = n, gauge = names(w), weight = as.numeric(w), factor = 1,
                        pdm_weight = as.numeric(w), rainfac = 1))
    }
    pdm <- .pdm_weights(w)
    data.frame(station = n, gauge = names(w), weight = as.numeric(w),
               factor = as.numeric(w@factors), pdm_weight = pdm$weight, rainfac = pdm$rainfac)
  }))
  list(rain = river_rain, table = table, flags = flags, left_out = left_out,
       blocks = .river_rain_blocks(rivers[match(names(got), names)], got, river_rain, table,
                                   adjusted, rain, s, grid))
}

.river_rain_blocks <- function(rivers, got, river_rain, table, adjusted, rain, s, grid) {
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
    catchment_saar_mm = vapply(got, function(w) if (is.null(w$saar)) NA_real_ else w$saar, 0),
    average_rain_mm = annual$average_mm, years = annual$years,
    rainfac = table$rainfac[match(names(got), table$station)], row.names = NULL)
  names(size)[2:3] <- c("area (km2)", "catchment SAAR (mm)")
  list(
    reach.utils::report_heading("For each river gauge", 4L),
    reach.utils::report_table(wide("weight"), "Thiessen weights over each river gauge's catchment"),
    if (any(adjusted)) {
      reach.utils::report_table(wide("factor"), "The factor on each gauge's rain, for its SAAR")
    },
    if (any(adjusted)) {
      reach.utils::report_table(wide("pdm_weight"), "PDM weights, to go with the rainfac below")
    },
    if (any(adjusted)) .factor_note(grid),
    .show(size, "Each catchment, and its average annual rain over the years full enough"),
    if (s$pdm_files) {
      reach.utils::report_note("Each river gauge's rain is a file of its own for PDM for PCs.")
    })
}

# The areas behind the Thiessen weights as shapefiles, one for the whole catchment and one for each
# river gauge with a boundary of its own.
.part_polygons <- function(g, rivers, boundary, whole, s) {
  folder <- file.path(s$output_folder, "gis")
  unlink(list.files(folder, "^thiessen(_.*)?[.](shp|shx|dbf|prj|cpg)$", full.names = TRUE))
  if (is.null(g) || any(!is.finite(c(g$x, g$y)))) return(NULL)
  has <- rivers[!whole & !vapply(rivers, function(r) is.null(r$boundary), logical(1))]
  areas <- c(if (!is.null(boundary)) list(list(id = NULL, of = "the catchment", edge = boundary)),
             lapply(has, function(r) list(id = .file_id(r$id), of = r$name, edge = r$boundary)))
  if (!length(areas)) return(NULL)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  at <- data.frame(notation = g$name, easting = g$x, northing = g$y)
  wrote <- lapply(areas, function(a) {
    file <- paste0(paste(c("thiessen", a$id), collapse = "_"), ".shp")
    tryCatch({
      shape <- suppressMessages(reach.basin::thiessen_polygons(at, a$edge))
      names(shape)[names(shape) == "notation"] <- "gauge"
      sf::st_write(shape, file.path(folder, file), quiet = TRUE)
      list(text = sprintf("gis/%s has the area each gauge stands for over %s.", file, a$of))
    }, error = function(e) {
      list(left_out = stats::setNames(conditionMessage(e), paste("Thiessen shapefile:", a$of)))
    })
  })
  text <- unlist(lapply(wrote, `[[`, "text"))
  list(left_out = unlist(lapply(wrote, `[[`, "left_out")),
       blocks = if (length(text)) list(do.call(reach.utils::report_note, as.list(text))))
}
