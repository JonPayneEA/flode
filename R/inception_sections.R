# =============================================================================
# Tool: inception_sections
# Description: The inception report's sections that a person writes: headings, prompts and tables to
#              fill in, with whatever the data can answer already in them
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: the settings, the gauges and what the other parts found
# Outputs: report blocks
# Dependencies: reach.utils, reach.viz, reach.forcing, graphics
# =============================================================================

.h2 <- function(text) reach.utils::report_heading(text, 2L)
.h3 <- function(text) reach.utils::report_heading(text, 3L)
.prompt <- function(...) reach.utils::report_prompt(...)

# A table to show, its column names turned to words and units: gap_cms to Gap (m3/s).
.show <- function(table, caption, ...) {
  units <- c(pct = "%", mm = "mm", m = "m", cms = "m3/s", days = "days", hours = "hours",
             rel = "as a share")
  words <- names(table)
  for (u in names(units)) words <- sub(paste0("_", u, "$"), paste0(" (", units[[u]], ")"), words)
  words <- gsub("_", " ", words)
  names(table) <- paste0(toupper(substr(words, 1L, 1L)), substring(words, 2L))
  reach.utils::report_table(table, caption, ...)
}

# A table with its percentages to one decimal place.
.pct_round <- function(table) {
  pct <- grep("_pct$", names(table))
  table[pct] <- lapply(table[pct], round, 1)
  table
}

# A table with nothing in it but its headings, for a person to fill in. `first` fills its first
# column. It goes in inception_words.md and the Word draft, after its prompt.
.to_fill <- function(columns, caption, first = character(0), rows = max(4L, length(first))) {
  table <- as.data.frame(matrix("", rows, length(columns), dimnames = list(NULL, columns)))
  table[seq_along(first), 1L] <- first
  c(reach.utils::report_table(table, caption), list(to_fill = TRUE))
}

# `records` is .section_records()'s blocks and `said` the flags its table gives already.
.section_summary <- function(flags, left_out, s, period, records = NULL, said = character(0)) {
  years <- reach.utils::water_year_label(unique(c(s$from_year, s$to_year)))
  c(
    list(.h2("Executive summary"),
         reach.utils::in_summary(reach.utils::report_text(paste0(
           "Water years ", paste(years, collapse = " to "), ", each from 09:00 GMT on 1 October. ",
           if (!period$finished) "The last is still running. ",
           "Times are in GMT.")))),
    records,
    list(.prompt("Keep this section to a page. Write it last."),
         .h3("Data quality and availability"),
         .prompt("Sum up which gauges can be used and for what, and say what became of each thing",
                 "the checks flagged.")),
    if (length(flags) && all(flags %in% said)) {
      list(reach.utils::report_text("Everything the checks flagged is in the table above."))
    } else if (length(flags)) {
      lapply(setdiff(flags, said), function(f) reach.utils::in_summary(reach.utils::report_alert(f, FALSE)))
    } else {
      list(reach.utils::in_summary(reach.utils::report_alert("Nothing was flagged.", TRUE)))
    },
    if (length(left_out)) {
      list(.h3("What is left out"),
           reach.utils::in_summary(
             reach.utils::report_list(paste0(names(left_out), ": ", left_out))))
    },
    list(.h3("Current model performance"),
         .prompt("Sum up how the models in use perform, and where they fall short."),
         .h3("Proposed improvements"),
         .prompt("List what you propose to build or change."),
         .h3("Technical risks"),
         .prompt("Give the main risks to the work and what you would do about each."),
         .h3("Recommendation"),
         .prompt("Say whether to go on to the next stage or not, and why."))
  )
}

.section_introduction <- function() {
  list(.h2("Introduction"),
       .h3("Background"),
       .prompt("Say why this catchment was chosen: what has flooded, what the forecasts get wrong,",
               "and who asked for the work."),
       .h3("Approach"),
       .prompt("Say which guidance the work follows, what the inception stage covers, and what the",
               "later stages will do."))
}

.section_catchment <- function(rivers, rain_gauges, boundary, whole = FALSE) {
  named <- unique(stats::na.omit(vapply(rivers, `[[`, "", "river")))
  map <- .gauge_map(rivers, rain_gauges, boundary, whole)
  c(list(.h2("Catchment overview"),
         .h3("Description"),
         if (!is.null(boundary)) {
           reach.utils::report_text(sprintf("The boundary encloses %.1f km2.",
                                            attr(boundary, "area_km2")))
         },
         map,
         if (is.null(map)) .prompt("Add a map of the catchment and its gauges."),
         .prompt("Add maps of elevation, geology and flood defences.")),
    unlist(lapply(if (length(named)) named else "Each river", function(r) {
      at <- vapply(rivers, function(g) g$river %in% r, logical(1))
      list(reach.utils::report_heading(r, 4L),
           if (any(at)) {
             reach.utils::report_text("Gauges:", paste0(paste(vapply(rivers[at], `[[`, "", "name"),
                                                              collapse = ", "), "."))
           },
           .prompt("Describe the river from its source: its length and fall, its tributaries, the",
                   "ground it runs over, its reservoirs and defences, and where it floods."))
    }), recursive = FALSE),
    list(.h3("Flood history"),
         .prompt("List the floods on record and what caused them."),
         .to_fill(c("Date", "River", "Area flooded", "Description", "Source"), "Flood history"),
         .h3("Earlier studies"),
         .prompt("List the modelling studies there have been."),
         .to_fill(c("Study", "Year", "Summary"), "Earlier studies"),
         .h3("Flood warning")),
    .warning_areas(rivers))
}

# The target areas named with the thresholds, or a table to fill in.
.warning_areas <- function(rivers) {
  areas <- do.call(rbind, lapply(rivers, function(g) {
    t <- g$thresholds[g$thresholds$target_area != "", ]
    if (NROW(t)) {
      data.frame(River = if (is.na(g$river)) "" else g$river, Code = t$target_area,
                 "Target area" = "", Threshold = t$name, "Forecast location" = g$name,
                 check.names = FALSE)
    }
  }))
  if (is.null(areas)) {
    return(list(.prompt("List the flood warning and flood alert areas the catchment serves."),
                .to_fill(c("River", "Code", "Target area", "Forecast location"),
                         "Flood warning areas")))
  }
  list(reach.utils::report_table(unique(areas), "Flood warning areas"),
       .prompt("Name each target area, and add any that no threshold here serves."))
}

# The boundaries and the gauges, or NULL with neither a boundary nor two gauges to place. `whole`
# says that the boundary is the one river gauge's own, so it is not drawn twice.
.gauge_map <- function(rivers, rain_gauges, boundary, whole = FALSE) {
  own <- if (!whole) Filter(Negate(is.null), lapply(rivers, `[[`, "boundary"))
  xy <- rbind(
    if (length(rivers)) {
      data.frame(kind = "River gauge", name = vapply(rivers, `[[`, "", "name"),
                 x = vapply(rivers, `[[`, 0, "x"), y = vapply(rivers, `[[`, 0, "y"))
    },
    if (NROW(rain_gauges)) {
      data.frame(kind = "Rain gauge", rain_gauges[c("name", "x", "y")])
    })
  xy <- xy[is.finite(xy$x) & is.finite(xy$y), ]
  if (nrow(xy) < 2L && is.null(boundary) && !length(own)) return(NULL)
  river <- xy$kind == "River gauge"
  colours <- reach.viz::flood_colours()
  reach.utils::report_figure("gauge_map", function() {
    reach.viz::flood_par()
    x <- c(boundary$x, unlist(lapply(own, `[[`, "x")), xy$x) / 1000
    y <- c(boundary$y, unlist(lapply(own, `[[`, "y")), xy$y) / 1000
    # Room at the sides for the names.
    reach.viz::flood_plot(NA, xlim = grDevices::extendrange(x, f = 0.12),
                          ylim = grDevices::extendrange(y, f = 0.06), asp = 1, grid = "none",
                          xlab = "Easting (km)", ylab = "Northing (km)")
    for (b in own) {
      graphics::polygon(b$x / 1000, b$y / 1000, border = colours[["alternative"]], lwd = 1.5,
                        lty = 2)
    }
    if (!is.null(boundary)) {
      graphics::polygon(boundary$x / 1000, boundary$y / 1000, border = colours[["ink"]], lwd = 2)
    }
    graphics::points(xy$x / 1000, xy$y / 1000, pch = ifelse(river, 17, 19), cex = 1.4,
                     col = ifelse(river, colours[["alternative"]], colours[["simulated"]]))
    if (nrow(xy)) {
      graphics::text(xy$x / 1000, xy$y / 1000, xy$name, pos = 3, cex = 0.8, col = colours[["ink"]])
    }
    here <- c(!is.null(boundary), length(own) > 0L, any(river), any(!river))
    reach.viz::flood_key(c("Catchment", "Catchment to a river gauge", "River gauge", "Rain gauge")[here],
                         col = colours[c("ink", "alternative", "alternative", "simulated")][here],
                         lty = c(1, 2, NA, NA)[here], pch = c(NA, NA, 17, 19)[here])
  }, "The catchment and its gauges, on British National Grid", width = 7, height = 6.5)
}

# The gauges as tables: a row each.
.section_network <- function(rivers, rain_gauges, coverage) {
  records <- function(name) {
    paste(coverage$record[coverage$station == name], collapse = ", ")
  }
  text <- function(key) {
    v <- vapply(rivers, `[[`, "", key)
    ifelse(is.na(v), "", v)
  }
  number <- function(key) vapply(rivers, `[[`, 0, key)
  river_table <- if (length(rivers)) {
    data.frame(Station = text("name"), River = text("river"), Type = text("type"),
               "WISKI ID" = text("id"), Easting = number("x"), Northing = number("y"),
               Records = vapply(text("name"), records, "", USE.NAMES = FALSE), check.names = FALSE)
  }
  rain_table <- if (NROW(rain_gauges)) {
    data.frame(Station = rain_gauges$name, "WISKI ID" = rain_gauges$id, Easting = rain_gauges$x,
               Northing = rain_gauges$y, "Elevation (m)" = rain_gauges$elevation,
               check.names = FALSE)
  }
  list(.h2("Hydrometric data"),
       .h3("Gauge network"),
       if (!is.null(river_table)) {
         reach.utils::report_table(river_table, "River gauges", digits = 7L)
       },
       if (!is.null(rain_table)) {
         reach.utils::report_table(rain_table, "Rain gauges", digits = 7L)
       },
       if (!is.null(coverage)) {
         .show(coverage, "How full each record is")
       },
       if (!is.null(coverage)) {
         reach.utils::report_note(
           "Record starts and record ends are for the whole record; the rest is for the years this",
           "report covers. Readings the supplier marks Suspect or Estimated are used. Run",
           "reach.io::promote_to_silver() for the full quality checks.")
       },
       .prompt("Name the gauges near the catchment that are not used, and why."))
}

# `parts` is .part_model()'s result for each of `models`, the settings' own.
.section_models <- function(parts, models) {
  if (length(parts)) {
    each <- do.call(rbind, lapply(models, function(m) {
      data.frame(name_in_IMFS = m$name, type = m$type, river = m$river, gauge = m$gauge,
                 report = m$report)
    }))
    return(c(list(.h2("Existing forecast models"),
                  .h3("The network"),
                  .prompt("Describe how the models in IMFS feed one another, and add a schematic."),
                  .show(each, "Models in use")),
             .blocks_of(parts)))
  }
  list(.h2("Existing forecast models"),
       .h3("The network"),
       .prompt("Describe how the models in IMFS feed one another, and add a schematic."),
       .to_fill(c("Name in IMFS", "Type", "River", "Forecast location", "Reports"),
                "Models in use"),
       .h3("Performance"),
       .prompt("For each model, give what it is, when it was calibrated and to what, and how it",
               "performs: the scores from performance testing, the forecast improvement records",
               "and what the duty officers say."))
}

.section_ratings <- function(parts) {
  shown <- Filter(function(p) length(p$blocks) > 0L, parts)
  c(list(.h2("Rating review"),
         if (!length(shown)) .prompt("Add a review of each rating.")),
    unlist(lapply(shown, function(p) {
      c(p$blocks, list(
        .prompt("Compare the rating in IMFS with the one in WISKI: limbs, dates in force, datum,",
                "and how each was developed."),
        .prompt("Give what bears on the hydraulics: roughness, hysteresis, changes with the",
                "season, structures and blockage, and flow that bypasses the gauge."),
        .prompt("Say whether its flow agrees with the gauges up and downstream and with the water",
                "balance.")))
    }), recursive = FALSE))
}

.section_approach <- function(rivers, draft = NULL) {
  names <- vapply(rivers, `[[`, "", "name")
  part <- function(title, ask, first = character(0), above = NULL) {
    c(list(.h3(title)), above, list(.prompt(ask), .to_fill(
      c("Item", "What to do", "Risks"), title, first, max(3L, length(first)))))
  }
  c(list(.h2("Proposed approach")),
    part("Model network", "Say which models to build, keep or retire, and how they join up."),
    part("Rating curves", "Say what each rating needs.", names),
    part("Rainfall-runoff models", "Say what each PDM needs: its rain, its years and its events.",
         names, draft),
    part("Flow routing and hydraulic models",
         "Say what the routing and flood modeller models need."))
}
