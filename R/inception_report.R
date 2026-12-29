# =============================================================================
# Tool: inception_report
# Description: The report that opens a model build, as a web page: a sub-basin's gauges, their
#              records, the catchment rain, the ratings and the largest floods, with your words
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-29
# Tier: 1
# Inputs: a catchment's folder (new_catchment()) with inception.yml, and inception_words.md
# Outputs: inception_words.md, if there is none; inception/: report.html, summary.md, tables/, pdm/
#          and cache/, and inception_draft.docx if asked for
# Dependencies: reach.io, reach.viz, reach.forcing, reach.basin, reach.rate, reach.utils
# =============================================================================

#' Write a catchment's inception report
#'
#' The first look at a sub-basin before its PDMs are built. It reads `inception.yml` from the
#' catchment's folder, which [new_catchment()] puts there, downloads what it needs from the EA
#' Hydrology API, and writes the inception report as a web page.
#'
#' It covers rainfall-runoff models: any number of river gauges, and the rain on the catchment.
#' River network models have a place in the report, but nothing here runs or tests them.
#'
#' Nothing in the settings is required beyond the years and one gauge. What has nothing to work on
#' is left out, and the report says which and why.
#'
#' **For each river gauge** it gives a profile: its details and FEH descriptors, when its records
#' start and end, how full they are and where the gaps are, each water year of flow and level, how
#' often each threshold was crossed, its largest events, and its rating: whether the limbs meet and
#' give the flow in the archive. **For each rain gauge** it gives the same but for thresholds,
#' events and a rating, and then compares the gauges and weights them.
#'
#' **The report** has the sections of an inception report, from the executive summary to the proposed
#' approach. What the data can answer is filled in. The rest is a prompt on a yellow ground.
#'
#' **Your words** go in `inception_words.md`, a text file in the catchment's folder. The first run
#' makes it, with the report's headings and prompts. Write under a prompt and run this again: what
#' you write takes the prompt's place. It can hold paragraphs, lists, tables and pictures. What is
#' there is never changed. A new gauge's prompts are added at the end, and words whose heading or
#' prompt has gone from the report are flagged.
#'
#' **In Word.** `word_draft: true` also writes the report as `inception_draft.docx`, to edit by hand.
#' It never touches an earlier draft: the next is `inception_draft_2.docx`. It needs pandoc, which
#' RStudio has; without it the rest is written and a message says so. `word_template` names a Word
#' document to take the styles from.
#'
#' **Flags.** They point at things to look into; none stops a run or changes the data. The report
#' flags a record with less than `min_coverage` of its readings; rain below zero; a rain gauge that
#' recorded none while the others averaged 50 mm or more, as a blocked one does; a gauge with no
#' full year, or no Thiessen weight; limbs that do not meet; levels outside the rating; and later
#' ratings in the export that could not be used.
#'
#' **Crossings.** Times at or above a threshold that are a day or more apart count as separate
#' crossings, over the years the report covers.
#'
#' **Largest events** come from the performance testing table. A gauge it does not have gets the
#' highest peaks of its own record instead, each at least 5 days from a higher one.
#'
#' **Catchment rain.** With a boundary, the gauges are weighted by Thiessen polygon, and adjusted
#' for average annual rain (SAAR) if every gauge and the catchment have one. Without, they are
#' averaged equally. At a step where some gauges are missing the rest share the weight; where all
#' are missing the rain is missing.
#'
#' **What is left.** `inception/` holds `report.html`, one file with every chart in it, made afresh
#' each time; any Word drafts; `report.md` and `summary.md`; each table as a CSV in `tables/`; and,
#' in `pdm/`, each gauge's flow and level and the catchment rain in the layout PDM for PCs reads,
#' with the record around each performance testing event in `pdm/events/`. Downloads are kept in
#' `cache/` once a period has ended, so running it again is quick. Delete a file there to download
#' it afresh.
#'
#' The performance testing table, the ratings export, FEH descriptors and SAAR values may be
#' restricted. The report shows some of what they hold, so share it as you would share them.
#'
#' @param folder A catchment's folder holding `inception.yml`.
#' @return A `flode_inception` list, invisibly: `coverage`, `gaps`, `crossings`, `descriptors`,
#'   `annual_rain`, `weights` (a [reach.basin::FlodeGaugeWeights], or `NULL`), `catchment_rain` (a
#'   data frame of `time` and `rain_mm`), `limb_joins`, `comparison` (a list by gauge of
#'   [reach.rate::compare_rated_flow()]'s results), `events`, `left_out` (what is left out, each
#'   with why), `flags`, and `report`, `words` and `draft` (the paths of the
#'   web page, your words and the Word draft). Anything not worked out is `NULL`.
#' @seealso [new_catchment()]; [run_catchment()] for the modelling that follows.
#' @export
#' @examples
#' \donttest{
#' folder <- file.path(tempdir(), "inception_example")
#' new_catchment(folder, practice = TRUE)
#' x <- inception_report(folder)   # made-up data, so nothing is downloaded
#' x
#' }
inception_report <- function(folder) {
  .check(is.character(folder) && length(folder) == 1L && dir.exists(folder),
         "folder must be a catchment's folder that exists")
  s <- .inception_settings(folder)
  name <- basename(normalizePath(folder))
  period <- .inception_period(s$from_year, s$to_year)
  .check(period$start < period$end, "from_year has not started yet")
  dir.create(s$output_folder, recursive = TRUE, showWarnings = FALSE)
  cache <- file.path(s$output_folder, "cache")

  message("Looking up the gauges")
  s <- .inception_look_up(s)
  message("Reading the river gauges")
  rivers <- lapply(s$river_gauges, .inception_river, period = period, cache = cache,
                   spans = s$spans)
  message("Reading the rain gauges")
  gauges <- s$rain_gauges
  rain <- if (!is.null(gauges)) .inception_rain(gauges, period, cache, s$spans)
  boundary <- if (!is.null(s$boundary_file)) reach.forcing::read_boundary(s$boundary_file)

  message("Writing the report")
  events <- .inception_events(s)
  profiles <- lapply(rivers, .river_profile, events = events, s = s, period = period)
  parts <- list(rain = .part_rain(rain, s), weights = .part_weights(rain, boundary, s))
  daily <- .inception_daily(rain)
  rain_profiles <- if (!is.null(gauges)) .rain_profiles(gauges, rain, daily, s)
  only <- length(rivers) == 1L
  ratings <- lapply(rivers, .part_rating, s = s, only = only)
  coverage <- rbind(.bind(profiles, "coverage"), rain$coverage)
  rownames(coverage) <- NULL
  tables <- list(
    coverage = coverage, gaps = rbind(.bind(profiles, "gaps"), .bind(rain_profiles, "gaps")),
    threshold_crossings = .bind(profiles, "crossings"),
    descriptors = .bind(profiles, "descriptors"), annual_rain = parts$rain$annual,
    gauge_weights = parts$weights$table, limb_joins = .bind(ratings, "joins"),
    largest_events = .bind(profiles, "events"))
  exported <- .inception_exports(rivers, rain, parts$weights$weights, events, s)

  found <- c(profiles, list(.rain_gaps(rain, s)), unname(parts), ratings)
  flags <- as.character(unlist(lapply(found, `[[`, "flags"), use.names = FALSE))
  left_out <- unlist(lapply(found, `[[`, "left_out"))
  title <- paste("Inception report:", gsub("_", " ", name))
  # What has been written can itself be flagged, so the report is put together again if it is.
  assemble <- function(flags) {
    sections <- list(
      list(reach.utils::report_heading(title, 1L)),
      .section_summary(flags, left_out, s, period),
      .section_introduction(),
      .section_catchment(rivers, gauges, boundary),
      .section_network(rivers, gauges, coverage),
      if (length(rivers)) list(.h3("River gauges")),
      .blocks_of(profiles),
      if (!is.null(gauges)) list(.h3("Rain gauges")),
      .blocks_of(rain_profiles),
      parts$rain$blocks, parts$weights$blocks,
      .section_models(),
      .section_ratings(ratings),
      .section_approach(rivers),
      exported$blocks)
    Filter(Negate(is.null), unlist(sections, recursive = FALSE))
  }
  blocks <- assemble(flags)
  words_file <- file.path(folder, "inception_words.md")
  words <- .inception_words(blocks, words_file)
  if (length(words$problems)) {
    flags <- c(flags, words$problems)
    blocks <- assemble(flags)
  }
  blocks <- .with_words(blocks, words$words, folder)
  # A table to fill in is no use on a page: its prompt says enough.
  page <- Filter(function(b) !isTRUE(b$to_fill), blocks)
  report <- reach.utils::write_report(page, s$output_folder, title, summary = "summary.md")
  .inception_tables(tables, file.path(s$output_folder, "tables"))
  draft <- .inception_draft(blocks, title, s)

  out <- structure(
    list(coverage = coverage, gaps = tables$gaps, crossings = tables$threshold_crossings,
         descriptors = tables$descriptors, annual_rain = tables$annual_rain,
         weights = parts$weights$weights, catchment_rain = exported$catchment_rain,
         limb_joins = tables$limb_joins, comparison = .comparisons(rivers, ratings),
         events = tables$largest_events, left_out = left_out, flags = flags, report = report,
         words = words_file, draft = draft),
    class = "flode_inception", name = name)
  message("Written: ", paste(c(report, draft), collapse = "\n         "))
  invisible(out)
}

# One table from the same table of each part, or NULL.
.bind <- function(parts, what) do.call(rbind, lapply(parts, `[[`, what))

.blocks_of <- function(parts) unlist(lapply(parts, `[[`, "blocks"), recursive = FALSE)

# Each gauge's rated and observed flow compared, by the gauge's name, or NULL for none.
.comparisons <- function(rivers, ratings) {
  got <- stats::setNames(lapply(ratings, `[[`, "comparison"), vapply(rivers, `[[`, "", "name"))
  got <- Filter(Negate(is.null), got)
  if (length(got)) got
}

# The Word draft, or NULL when none is wanted or it cannot be made. It is never written over.
.inception_draft <- function(blocks, title, s) {
  if (!s$word_draft) return(NULL)
  if (!reach.utils::has_pandoc()) {
    message("No Word draft: it needs pandoc, which RStudio has. Run this there, or install it ",
            "from https://pandoc.org. The report and its tables are written.")
    return(NULL)
  }
  # The web page has drawn the charts already.
  blocks <- lapply(blocks, function(b) {
    if (b$kind != "figure") return(b)
    drawn <- file.path(s$output_folder, "figures", paste0(b$name, ".png"))
    reach.utils::report_image(drawn, b$caption)
  })
  reach.utils::write_word(blocks, file.path(s$output_folder, "inception_draft.docx"), title,
                          template = s$word_template)
}

# What the API knows of the gauges it is to supply: a name, river and position where inception.yml
# gives none, and when their records start and end (`spans`).
.inception_look_up <- function(s) {
  whole <- vapply(s$river_gauges, function(g) {
    !is.null(g$flow_file) && !is.null(g$level_file)
  }, logical(1))
  ids <- c(vapply(s$river_gauges[!whole], `[[`, "", "id"),
           s$rain_gauges$id[is.na(s$rain_gauges$file)])
  stations <- .inception_stations(unique(ids))
  or <- function(given, found) if (is.na(given) && length(found) == 1L) found else given
  look <- function(g) {
    at <- stations[stations$id %in% g$id, ]
    g$x <- or(g$x, at$easting)
    g$y <- or(g$y, at$northing)
    if ("river" %in% names(g)) g$river <- or(g$river, at$river)
    g$name <- or(g$name, at$station)
    if (is.na(g$name)) g$name <- g$id
    g
  }
  # Two gauges of one name take their ids too, to tell them apart.
  apart <- function(name, id) {
    ifelse(name %in% name[duplicated(name)], paste0(name, " (", id, ")"), name)
  }
  s$river_gauges <- lapply(s$river_gauges, look)
  names <- apart(vapply(s$river_gauges, `[[`, "", "name"), vapply(s$river_gauges, `[[`, "", "id"))
  for (k in seq_along(names)) s$river_gauges[[k]]$name <- names[k]
  if (!is.null(s$rain_gauges)) {
    rows <- lapply(seq_len(nrow(s$rain_gauges)), function(k) look(s$rain_gauges[k, ]))
    s$rain_gauges <- do.call(rbind, rows)
    s$rain_gauges$name <- apart(s$rain_gauges$name, s$rain_gauges$id)
  }
  s$spans <- .inception_spans(stations)
  s
}

#' @export
print.flode_inception <- function(x, ...) {
  cat("Inception report: ", attr(x, "name"), "\n", sep = "")
  if (length(x$flags)) {
    cat("To look into:\n", paste0("  - ", x$flags, "\n"), sep = "")
  } else {
    cat("Nothing was flagged.\n")
  }
  if (length(x$left_out)) {
    cat("Left out:\n", paste0("  - ", names(x$left_out), ": ", x$left_out, "\n"), sep = "")
  }
  cat("Report: ", x$report, "\nYour words: ", x$words, "\n", sep = "")
  if (!is.null(x$draft)) cat("Word draft: ", x$draft, "\n", sep = "")
  invisible(x)
}

# Each table as a CSV; one from an earlier run that this one did not make is removed.
.inception_tables <- function(tables, folder) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (n in names(tables)) {
    file <- file.path(folder, paste0(n, ".csv"))
    if (is.null(tables[[n]])) unlink(file) else data.table::fwrite(tables[[n]], file)
  }
}

# A chart block that prints a ggplot when the report is written.
.inception_chart <- function(name, make, caption, height = 4.5) {
  reach.utils::report_figure(name, function() print(make()), caption, width = 9, height = height)
}

# The height of a chart with a panel for each water year, three across.
.years_height <- function(s) 1.6 + 2.1 * ceiling((s$to_year - s$from_year + 1) / 3)

# What the rain gauges' records lack.
.rain_gaps <- function(rain, s) {
  if (is.null(rain)) return(NULL)
  flags <- .coverage_flags(rain$coverage, s)
  below <- rain$below[rain$below > 0]
  if (length(below)) {
    flags <- c(flags, sprintf("%s has %d rain readings below zero, taken as missing.",
                              names(below), as.integer(below)))
  }
  list(flags = flags, left_out = if (length(rain$missing)) {
    stats::setNames(rain$missing, paste("Rain gauge", names(rain$missing)))
  })
}

# Rain by the day from 09:00 GMT. A day with a step missing is missing.
.inception_daily <- function(rain) {
  if (is.null(rain$rain)) return(NULL)
  day <- as.integer((as.numeric(rain$time) - 9 * 3600) %/% 86400)
  days <- unique(day)
  daily <- rowsum(rain$rain, day, reorder = FALSE)
  full <- tabulate(match(day, days)) == 86400 / rain$step
  daily[!full, ] <- NA
  list(day = as.Date(days, origin = "1970-01-01"), rain = daily)
}

.part_rain <- function(rain, s) {
  if (is.null(rain$rain)) {
    why <- if (is.null(rain)) "no rain_gauges in inception.yml" else "no gauge could be read"
    return(list(left_out = c("Rain" = why)))
  }
  annual <- reach.forcing::average_annual_rain(rain$rain, rain$time, min_coverage = s$min_coverage)
  saar <- rain$gauges$saar[match(annual$gauge, rain$gauges$name)]
  if (any(!is.na(saar))) annual <- cbind(annual, saar_mm = saar, ratio = annual$average_mm / saar)
  none <- annual$gauge[annual$years == 0]
  flags <- if (length(none)) {
    sprintf("%s has no year with %g%% of its readings, so no average annual rain.", none,
            100 * s$min_coverage)
  }
  daily <- .inception_daily(rain)
  flags <- c(flags, .inception_dry_flags(daily))
  double <- if (ncol(rain$rain) > 1L) .inception_double_mass(daily, rain$gauges$name)
  list(
    annual = annual, flags = flags,
    left_out = if (is.null(double)) c("Double mass" = "it needs two rain gauges or more"),
    blocks = c(
      list(.h3("The rain gauges compared"),
           .inception_chart("cumulative_rain", function() {
             long <- data.table::data.table(
               dateTime = rep(daily$day, ncol(daily$rain)), value = as.vector(daily$rain),
               gauge = rep(colnames(daily$rain), each = nrow(daily$rain)))
             reach.viz::plot_cumulative_rain(long, site_col = "gauge", from_year = s$from_year,
                                             to_year = s$to_year)
           }, "Rain added up through each water year", .years_height(s)),
           reach.utils::report_note("Lines that part company show a gauge that catches more or",
                                    "less than the others, or one with readings missing."),
           .show(annual, "Average annual rain, over the years full enough"),
           reach.utils::report_note(
             "The standard error is how far the average could be out because the record is short.",
             if (any(!is.na(saar))) {
               paste("ratio is the gauge's average over its SAAR: a short record can differ from",
                     "SAAR because the years were wet or dry, so compare the gauges with",
                     "each other.")
             })),
      if (!is.null(double)) {
        c(list(reach.utils::report_heading("Double mass", 4L)), double,
          list(reach.utils::report_note(
            "Each gauge against the mean of the others, over the days that all have. A straight",
            "line means they kept pace. A bend marks when one of them changed.")))
      }))
}

# A gauge that recorded nothing for a run of days while the others averaged `least_mm` or more. A
# day with readings missing ends the run.
.inception_dry_flags <- function(daily, least_mm = 50) {
  gauges <- colnames(daily$rain)
  if (length(gauges) < 2L) return(NULL)
  as_said <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
  unlist(lapply(gauges, function(g) {
    dry <- daily$rain[, g] %in% 0
    others <- rowMeans(daily$rain[, gauges != g, drop = FALSE], na.rm = TRUE)
    others[!is.finite(others)] <- 0
    run <- cumsum(c(TRUE, dry[-1] != dry[-length(dry)]))
    missed <- tapply(ifelse(dry, others, 0), run, sum)
    vapply(names(missed)[missed >= least_mm], function(r) {
      days <- daily$day[run == as.integer(r)]
      sprintf("%s recorded no rain from %s to %s, while the others averaged %.0f mm.", g,
              as_said(days[1]), as_said(days[length(days)]), missed[[r]])
    }, character(1), USE.NAMES = FALSE)
  }))
}

# Each gauge's daily rain against the mean of the others.
.inception_double_mass <- function(daily, gauges) {
  series <- lapply(stats::setNames(gauges, gauges), function(g) {
    d <- data.frame(dateTime = as.POSIXct(daily$day), value = daily$rain[, g])
    reach.utils::hydro_series(d, "rainfall", "daily")
  })
  # With two gauges, each against the other is one chart twice.
  lapply(if (length(gauges) == 2L) 1L else seq_along(gauges), function(k) {
    others <- if (length(gauges) == 2L) gauges[-k] else "Mean of the others"
    .inception_chart(paste0("double_mass_", k), function() {
      suppressMessages(reach.io::double_mass_plot(
        unname(series[-k]), series[[k]], output_units = "mm", weights_mode = "normalised",
        weights_x = rep(1, length(gauges) - 1L), title = gauges[k],
        label_x = paste(others, "(mm)"), label_y = paste(gauges[k], "(mm)")))
    }, paste("Double mass:", gauges[k]), 5)
  })
}

.part_weights <- function(rain, boundary, s) {
  if (is.null(rain$rain)) return(list())
  blocks <- list(.h3("Gauge weights"))
  left <- character(0)
  flags <- character(0)
  g <- rain$gauges
  easting <- g$x
  northing <- g$y
  weights <- NULL
  table <- NULL
  if (is.null(boundary)) {
    left <- c("Thiessen weights" = "no boundary_file, so the gauges are averaged equally")
  } else if (any(!is.finite(easting) | !is.finite(northing))) {
    left <- c("Thiessen weights" = paste("no position for", paste(
      g$name[!is.finite(easting) | !is.finite(northing)], collapse = ", ")))
  } else {
    weights <- suppressMessages(reach.basin::thiessen_weights(
      data.frame(notation = g$name, easting = easting, northing = northing), boundary))
    none <- names(weights)[as.numeric(weights) == 0]
    if (length(none)) {
      flags <- sprintf("%s has no weight: another gauge is nearer to all of the catchment.", none)
    }
    if (!is.null(s$catchment_saar) && !anyNA(g$saar)) {
      weights <- reach.basin::saar_adjusted_weights(
        weights, data.frame(notation = g$name, saar = g$saar), s$catchment_saar)
    } else {
      left <- c("SAAR adjustment" = "it needs catchment_saar and a saar for every gauge")
    }
    table <- data.frame(gauge = names(weights), weight = as.numeric(weights))
    if (length(weights@factors)) table$factor <- as.numeric(weights@factors)
    area <- attr(boundary, "area_km2")
    blocks <- c(blocks, list(
      .show(table, sprintf("Thiessen weights over the catchment, %.1f km2", area)),
      if (length(weights@factors)) {
        reach.utils::report_note("factor multiplies a gauge's rain, for a gauge drier or wetter",
                                 "over the long term than the catchment.")
      }))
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

.part_rating <- function(river, s, only) {
  got <- tryCatch(.inception_rating(river, s$ratings_file, only), error = conditionMessage)
  if (is.null(got)) got <- "no ratings_file or rating_limbs"
  left <- function(what, why) stats::setNames(why, paste(river$name, what))
  if (is.character(got)) return(list(left_out = left("rating", got)))
  chart <- function(what) paste0(what, "_", .file_id(river$id))
  rating <- got$rating
  table <- as.data.frame(rating@table)[c("lower_level", "upper_level", "C", "a", "n")]
  joins <- as.data.frame(reach.rate::check_limb_continuity(rating))
  apart <- joins[!joins$continuous, ]
  if (nrow(joins)) joins <- cbind(station = river$name, joins) else joins <- NULL
  flags <- if (nrow(apart)) {
    sprintf("%s: the rating's limbs do not meet at %.3g m: the flow steps by %+.3g m3/s (%+.1f%%).",
            river$name, apart$stage_m, apart$gap_cms, 100 * apart$gap_rel)
  }
  if (length(got$unused)) {
    flags <- c(flags, paste0(river$name, ": the rating may not be the latest. The export has ",
                             "others that could not be used: ", paste(got$unused, collapse = "; "),
                             "."))
  }
  # An open top limb runs to 999 m: draw it a little past the highest level instead.
  drawn <- data.table::as.data.table(table)
  top <- nrow(drawn)
  highest <- max(river$level$data$value, drawn$lower_level[top], na.rm = TRUE)
  if (drawn$upper_level[top] >= 999) {
    data.table::set(drawn, i = top, j = "upper_level", value = 1.1 * highest + 0.1)
  }
  shown <- table
  shown$upper_level[shown$upper_level >= 999] <- NA
  names(shown)[1:2] <- c("From (m)", "To (m)")
  blocks <- list(
    .h3(river$name),
    reach.utils::report_text(paste0("Q = C (h - a)^n, from ", got$from, ".")),
    reach.utils::report_table(shown, "The rating, limb by limb"),
    .inception_chart(chart("rating_curve"), function() {
      reach.rate::plot_rating_curves(Rating = reach.rate::FlodeRatingTable(table = drawn))
    }, "The rating", 5),
    if (!is.null(joins)) {
      .show(joins[c("stage_m", "q_below_cms", "q_above_cms", "gap_cms", "gap_rel", "stage_gap_m",
                    "continuous")], "Where the limbs join")
    })
  compared <- if (is.null(river$flow$series) || is.null(river$level$series)) {
    "it needs both flow and level"
  } else {
    tryCatch(reach.rate::compare_rated_flow(river$level$series, river$flow$series, rating),
             error = function(e) conditionMessage(e))
  }
  if (is.character(compared)) {
    return(list(joins = joins, flags = flags, left_out = left("rated against observed", compared),
                blocks = blocks))
  }
  above <- sum(compared$steps$extrapolated, na.rm = TRUE)
  if (above) {
    flags <- c(flags, sprintf("%s: %.2f%% of levels are outside the rating.", river$name,
                              100 * above / sum(!is.na(compared$steps$level_m))))
  }
  lines_for <- function(record) {
    mine <- river$thresholds[river$thresholds$record == record, ]
    if (NROW(mine)) stats::setNames(mine$value, mine$name)
  }
  blocks <- c(blocks, list(
    reach.utils::report_heading("Rated against observed", 4L),
    .show(as.data.frame(compared$summary), "Observed less rated"),
    .inception_chart(chart("rated_flow"), function() {
      reach.rate::autoplot(compared, "flow", thresholds = lines_for("flow"))
    }, "Flow from the rating and in the archive", 6),
    if (is.null(compared$no_level)) {
      .inception_chart(chart("rated_level"), function() {
        reach.rate::autoplot(compared, "level", thresholds = lines_for("level"))
      }, "Level recorded, and the level the rating gives each flow", 6)
    },
    reach.utils::report_note("If the archive's flow came from this rating the differences are",
                             "rounding. A step in them marks a change of rating.")))
  list(joins = joins, comparison = compared, flags = flags, blocks = blocks,
       left_out = if (!is.null(compared$no_level)) {
         left("rated against observed level", compared$no_level)
       })
}

# The performance testing table's events for the river gauges, or NULL.
.inception_events <- function(s) {
  if (is.null(s$performance_file) || !length(s$river_gauges)) return(NULL)
  ids <- vapply(s$river_gauges, `[[`, "", "id")
  events <- do.call(rbind, lapply(c("flow", "level"), function(type) {
    # Each gauge without any is named in what is left out.
    suppressWarnings(reach.io::read_performance_events(
      s$performance_file, ids, type, n = s$performance_events))
  }))
  if (nrow(events)) as.data.frame(events)
}

# The catchment rain, and the files for PDM for PCs.
.inception_exports <- function(rivers, rain, weights, events, s) {
  catchment <- if (!is.null(rain$rain)) {
    data.frame(time = rain$time, rain_mm = if (is.null(weights)) {
      reach.forcing::areal_rainfall(rain$rain)
    } else {
      reach.forcing::areal_rainfall(rain$rain, weights)
    })
  }
  if (!s$pdm_files) return(list(catchment_rain = catchment))
  folder <- file.path(s$output_folder, "pdm")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  write_one <- function(d, parameter, name, of) {
    file <- file.path(folder, paste0(name, ".csv"))
    if (is.null(d)) {
      unlink(file)
      return(NULL)
    }
    names(d) <- c("dateTime", "value")
    data.table::fwrite(reach.io::format_for_pdm(d, parameter), file)
    data.frame(file = paste0("pdm/", basename(file)), holds = of, rows = nrow(d),
               missing = sum(!is.finite(d$value)))
  }
  written <- do.call(rbind, c(
    unlist(lapply(rivers, function(g) {
      lapply(c("flow", "level"), function(p) {
        write_one(g[[p]]$data[c("time", "value")], p, paste0(p, "_", .file_id(g$id)),
                  paste(g$name, p))
      })
    }), recursive = FALSE),
    list(write_one(catchment, "rainfall", "rainfall", "Catchment rain"))))
  if (is.null(written)) return(list(catchment_rain = catchment))
  left <- .inception_event_files(events, s, folder)
  list(catchment_rain = catchment, blocks = list(
    .h2("Files for PDM for PCs"),
    .show(written, "Files in the PDM layout"),
    if (length(left)) reach.utils::report_text(left),
    reach.utils::report_note("A missing reading is left blank. PDM for PCs takes no blanks, so",
                             "fill them before you use a file that has any.")))
}

# The record around each of the largest events. Returns what to say of it.
.inception_event_files <- function(events, s, folder) {
  if (is.null(events) || s$event_hours == 0) return(NULL)
  message("Reading the record around the largest events")
  notes <- character(0)
  out_dir <- file.path(folder, "events")
  got <- withCallingHandlers(
    tryCatch(reach.io::download_event_data(events, s$event_hours, out_dir),
             error = function(e) {
               notes <<- c(notes, conditionMessage(e))
               NULL
             }),
    warning = function(w) {
      notes <<- c(notes, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  files <- length(attr(got, "files"))
  c(sprintf("pdm/events holds the record around %d of the %d largest events.", files, nrow(events)),
    notes)
}
