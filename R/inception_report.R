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
#' **Its rating** is set against the one in WISKI, if `inception.yml` gives its limbs, and against
#' the spot gaugings. **For each model in use** it gives what is known of it and, with a file of what it
#' simulated, its NSE and KGE, and the error in the size, time and volume of the largest peaks. No
#' score is called good or bad. **Radar rain** exported from HYRAD is compared with the gauges, on
#' the days both have. HYRAD's times are used as they stand.
#'
#' **Potential evaporation** from HYRAD, such as MOSES, is totalled by water year beside the rain and
#' written for PDM every 15 minutes. HYRAD's time is taken as the start of each step, and a day is
#' spread evenly over its 24 hours. Days without any are flagged and left blank, never filled.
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
#' full year, or no Thiessen weight; radar more than 20% above or below the gauges; limbs that do not
#' meet; levels outside the rating; later ratings in the export that could not be used; a WISKI
#' rating more than 5% from the one in use at a threshold or the highest level; and a limb whose
#' gaugings, three or more, sit more than 5% to one side of it.
#'
#' **Each rain gauge is checked against the others** and against the river. Its clock is tried up to 6
#' hours either way ([reach.forcing::clock_check()]); its wet and dry days are compared with the
#' others' ([reach.forcing::daily_agreement()]); its monthly rain is looked at for a lasting step,
#' given 10 years ([reach.forcing::ratio_checks()]); and its rain is set against the rises in flow
#' ([reach.forcing::gauge_response()]). The report opens with every record and a suggestion: fix
#' first, check first or usable. Usable means that the checks found nothing.
#'
#' **Your decisions.** A rain gauge in `inception.yml` may have `shift_hours`, to move its record;
#' `local_time: true`, for a logger that keeps summer time; and `leave_out`, `true` or a list of
#' spells. Each needs a `reason`, which the report prints. They are made before the gauges are
#' weighted, so all that follows uses them, the files for PDM included. The report shows the
#' catchment rain before and after. Without them nothing is changed.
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
#' **SAAR from a grid.** `saar_file` is a grid of average annual rain, such as HadUK-Grid's for
#' 1991 to 2020. Each gauge's factor is then the grid over its Thiessen area, over the grid at the gauge
#' ([reach.basin::saar_at_areas()], [reach.basin::saar_at_gauges()]), and any SAAR typed in is not
#' used, so two datasets never mix. The report also gives the weights and rainfac for PDM.
#'
#' **Each river gauge's rain.** A river gauge with a `boundary_file` of its own has its own weights
#' and its own rain, which is what its PDM needs. Its SAAR is `catchment_saar`, or else the one in
#' its FEH descriptors. A gauge without a boundary has only the whole catchment's rain, and the
#' report says so. With one river gauge, its boundary serves for the whole catchment if no other
#' is given. A boundary more than 10% from the descriptors' AREA is flagged.
#'
#' **Balance and behaviour.** Each river gauge with rain, evaporation and an area has a water balance, by
#' [reach.forcing::balance_diagnosis()], and one that does not close is flagged with what could be
#' behind it. Each with hourly rain and flow has its response time, baseflow, flow duration curve and
#' recessions.
#'
#' **Quality, floods and the rating.** Flow, level and rain at steps up to a day go through
#' [reach.io::promote_to_silver()], beside the EA's own quality codes. A flood whose peak or rise is
#' doubted is set aside by [reach.forcing::screen_events()]. QMED and how rare each flood is come from
#' every year of flow there is: `flow_file`'s, or the EA's daily highest flow. The rating behind the
#' archive's flow is read back by [reach.rate::check_flow_record()], and the spot gaugings are checked
#' by [reach.rate::validate_gaugings()]. Nothing is changed or left out of the PDM files for a flag.
#'
#' **The approach.** For each river gauge the report drafts the rain gauges and weights to use, the years to
#' calibrate and check on, by [reach.hydro::plan_windows()], the floods, and what the PDM's stores
#' should do. [use_inception()] gives the same settings to [run_catchment()].
#'
#' **What is left.** `inception/` holds `report.html`, one file with every chart in it, made afresh
#' each time; any Word drafts; `report.md` and `summary.md`; each table as a CSV in `tables/`; and,
#' in `pdm/`, each gauge's flow and level, the catchment rain and the evaporation in the layout PDM for PCs reads,
#' with the record around each performance testing event in `pdm/events/`. Downloads are kept in
#' `cache/` once a period has ended, so running it again is quick. Delete a file there to download
#' it afresh.
#'
#' The performance testing table, the ratings export, FEH descriptors and SAAR values may be
#' restricted. The report shows some of what they hold, so share it as you would share them.
#'
#' @param folder A catchment's folder holding `inception.yml`.
#' @return A `flode_inception` list, invisibly: `verdict` and `answers` (what the report opens with),
#'   `records` (every record, with what the checks suggest
#'   and why), `checks` (each rain gauge's, as recorded and as used), `decisions`, `rain_change` (the
#'   catchment rain before and after them), `gauge_response`, `coverage`, `gaps`, `crossings`, `descriptors`,
#'   `annual_rain`, `weights` (a [reach.basin::FlodeGaugeWeights], or `NULL`), `catchment_rain` (a
#'   data frame of `time` and `rain_mm`), `river_weights` and `river_rain` (the same for each river
#'   gauge with a boundary of its own: a table, and a list by gauge), `limb_joins`,
#'   `comparison` (a list by gauge of
#'   [reach.rate::compare_rated_flow()]'s results), `rating_differences`, `gauged`, `radar`,
#'   `river_radar`, `evaporation` (a table by area and water year), `evaporation_series` (a list by
#'   area, each a data frame of `time` and `evaporation_mm`), `water_balance` (by river gauge and water
#'   year), `behaviour` (a row for each river gauge: response, baseflow, flow duration and recessions),
#'   `marked` (what the checks marked in each record), `floods` (each flood, whether to calibrate on it,
#'   and what [reach.forcing::screen_events()] flagged), `annual_floods`, `flood_frequency`,
#'   `rating_changes`, `gauging_checks`, `approach` (the drafted approach: `table`, `windows`, and what
#'   [use_inception()] hands over),
#'   `model_scores`, `model_peaks` (with the grade of each), `model_grades` (the share of each model's peaks
#'   that meet the performance standards), `model_crossings` and `model_crossing_grades` (the same for the
#'   time each threshold was crossed), `events`, `left_out` (what is left out, each
#'   with why), `flags`, and `report`, `words` and `draft` (the paths of the
#'   web page, your words and the Word draft). Anything not worked out is `NULL`.
#' @seealso [new_catchment()]; [use_inception()] and [run_catchment()] for the modelling that follows.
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
  rain <- if (!is.null(gauges)) .decide_rain(.inception_rain(gauges, period, cache, s$spans))
  boundary <- if (!is.null(s$boundary_file)) reach.forcing::read_boundary(s$boundary_file)
  rivers <- lapply(rivers, .with_boundary)
  # One river gauge's catchment is the whole catchment, unless another is given.
  whole <- is.null(boundary) && length(rivers) == 1L && !is.null(rivers[[1L]]$boundary)
  if (whole) {
    boundary <- rivers[[1L]]$boundary
    if (is.null(s$catchment_saar)) s$catchment_saar <- rivers[[1L]]$catchment_saar
  }
  grid <- if (!is.null(s$saar_file) && !is.null(gauges)) {
    edges <- c(list(boundary), lapply(rivers, `[[`, "boundary"))
    .read_saar(s$saar_file, s$saar_dataset, c(gauges$x, unlist(lapply(edges, `[[`, "x"))),
               c(gauges$y, unlist(lapply(edges, `[[`, "y"))))
  }
  if (!is.null(grid)) {
    gauges$saar <- .saar_of_gauges(gauges, grid)
    rain$gauges$saar <- gauges$saar[match(rain$gauges$name, gauges$name)]
    if (!is.null(rain$read)) {
      rain$read$saar <- gauges$saar[match(rain$read$name, gauges$name)]
    }
  }

  message("Checking the rain gauges")
  checks <- .check_gauges(rain)
  message("Writing the report")
  events <- .inception_events(s)
  quality <- lapply(rivers, .part_quality)
  rain_quality <- .rain_quality(rain)
  profiles <- Map(function(g, q) .river_profile(g, events, s, period, q), rivers, quality)
  parts <- list(rain = .part_rain(rain, s), weights = .part_weights(rain, boundary, s, grid))
  catchment <- .catchment_rain(rain, parts$weights$weights)
  own <- .part_river_rain(rivers, if (!whole) rain, s, grid)
  parts$own <- own
  for (what in c("radar", "evaporation")) s <- .hyrad_for_whole(s, rivers, whole, what)
  parts$radar <- .part_radar(rain, catchment, s, period)
  parts$river_radar <- .part_river_radar(rivers, rain, own$rain, catchment, s, period,
                                         headed = !is.null(parts$radar$table))
  parts$evaporation <- .part_evaporation(rivers, own$rain, catchment, rain$step, s, period)
  used <- if (is.null(rain$rain)) gauges else gauges[!gauges$dropped, ]
  parts$polygons <- .part_polygons(used, rivers, boundary, whole, s)
  parts$response <- .part_response(rivers, rain, checks)
  rain_profiles <- if (!is.null(gauges)) .rain_profiles(gauges, rain, checks, s, rain_quality)
  only <- length(rivers) == 1L
  ratings <- lapply(rivers, .part_rating, s = s, only = only)
  hourly <- lapply(rivers, .behaviour_record, own_rain = own$rain, catchment = catchment,
                   evaporation = parts$evaporation$series, step = rain$step, only = only)
  areas <- lapply(rivers, .area_of, boundary, only)
  parts$behaviour <- .part_behaviour(rivers, hourly, areas)
  parts$floods <- .part_floods(rivers, hourly, parts$behaviour, quality, ratings, period, cache)
  parts$balance <- .part_balance(rivers, hourly, areas,
                                 .rain_without_each(rivers, hourly, rain, parts$weights$weights,
                                                    own$table),
                                 ratings, .rain_adjusted(rivers, parts$weights$weights, own$table))
  models <- lapply(s$models, .part_model, rivers = rivers, s = s, period = period)
  gaps <- .rain_gaps(rain, s)
  found <- rbind(gaps$findings, parts$rain$findings,
                 do.call(rbind, lapply(unname(checks$used), `[[`, "findings")),
                 .bind(unname(rain_quality), "findings"), parts$response$findings,
                 .quality_once(quality, parts$floods$findings), parts$floods$findings, parts$balance$findings,
                 .finding(character(0), character(0), character(0), character(0)))
  weights <- parts$weights$weights
  records <- .records_table(rivers, profiles, ratings, found, rain, gauges, weights,
                           parts$balance$each)
  answers <- .answers_table(rivers, profiles, ratings, parts$balance, parts$behaviour,
                            parts$floods)
  verdict <- .verdict(records, parts$balance, rivers)
  # Each river gauge's own rain and weights, or else the whole catchment's.
  rain_on <- lapply(rivers, function(g) .first_of(own$rain[[g$name]], catchment))
  shares <- lapply(rivers, function(g) {
    mine <- own$table[own$table$station == g$name, ]
    if (NROW(mine)) return(stats::setNames(mine$weight, mine$gauge))
    if (!is.null(weights)) stats::setNames(as.numeric(weights), names(weights))
  })
  parts$approach <- .part_approach(rivers, rain, rain_on, shares, parts$evaporation$series, areas,
                                   parts$behaviour, parts$floods, parts$balance, quality, ratings, records, period, s)
  change <- if (NROW(rain$decisions)) {
    .rain_compared(rain$time, .recorded_rain(rain, boundary, s, grid)$rain_mm, catchment$rain_mm)
  }
  coverage <- rbind(.bind(profiles, "coverage"), rain$coverage)
  rownames(coverage) <- NULL
  tables <- list(
    records = records, rain_gauge_checks = .all_checks(checks), gauge_response = parts$response$table,
    decisions = rain$decisions, rain_before_and_after = change,
    coverage = coverage, gaps = rbind(.bind(profiles, "gaps"), .bind(rain_profiles, "gaps")),
    threshold_crossings = .bind(profiles, "crossings"),
    descriptors = .bind(profiles, "descriptors"), annual_rain = parts$rain$annual,
    gauge_weights = parts$weights$table,
    river_gauge_weights = own$table, limb_joins = .bind(ratings, "joins"),
    rating_differences = .bind(ratings, "differences"), gauged = .bind(ratings, "gauged"),
    readings_marked = rbind(.bind(quality, "spells"), .bind(unname(rain_quality), "spells")),
    doubtful_flow = .bind(quality, "bands"), floods = parts$floods$table,
    annual_floods = parts$floods$peaks, flood_frequency = parts$floods$frequency,
    rating_changes = .bind(ratings, "changes"), gauging_checks = .bind(ratings, "gauging_checks"),
    radar = parts$radar$table, river_gauge_radar = parts$river_radar$table,
    evaporation = parts$evaporation$table, answers = answers,
    water_balance = parts$balance$table, behaviour = parts$behaviour$table,
    approach = parts$approach$table, windows = parts$approach$windows,
    model_scores = .bind(models, "scores"),
    model_peaks = .bind(models, "peaks"), model_grades = .bind(models, "grades"),
    model_crossings = .bind(models, "crossings"),
    model_crossing_grades = .bind(models, "crossing_grades"),
    largest_events = .bind(profiles, "events"))
  exported <- .inception_exports(rivers, catchment, own$rain, parts$evaporation$files, events, s)

  each <- c(profiles, quality, list(gaps, exported[c("flags", "left_out")]), unname(parts), ratings, models)
  # A finding that a part has already flagged is not said twice.
  flags <- as.character(unlist(lapply(each, `[[`, "flags"), use.names = FALSE))
  flags <- unique(c(flags, found$text))
  left_out <- unlist(lapply(each, `[[`, "left_out"))
  title <- paste("Inception report:", gsub("_", " ", name))
  # What has been written can itself be flagged, so the report is put together again if it is.
  assemble <- function(flags) {
    sections <- list(
      list(reach.utils::report_heading(title, 1L)),
      .section_summary(flags, left_out, s, period, c(.section_answers(answers, verdict), .section_records(records, found, rain, change)),
                       c(unlist(lapply(c(profiles, ratings), `[[`, "flags")), found$text)),
      .section_introduction(),
      .section_catchment(rivers, gauges, boundary, whole),
      .section_network(rivers, gauges, coverage),
      if (length(rivers)) list(.h3("River gauges")),
      .blocks_of(profiles),
      if (!is.null(gauges)) list(.h3("Rain gauges")),
      .blocks_of(rain_profiles),
      parts$rain$blocks, parts$response$blocks, parts$weights$blocks, own$blocks, parts$polygons$blocks,
      parts$radar$blocks,
      parts$river_radar$blocks, parts$evaporation$blocks, parts$balance$blocks,
      parts$behaviour$blocks, parts$floods$blocks,
      .section_models(models, s$models),
      .section_ratings(ratings),
      .section_approach(rivers, parts$approach$blocks),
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
    list(verdict = verdict, answers = answers, records = records, checks = checks, decisions = rain$decisions, rain_change = change,
         gauge_response = parts$response$table, coverage = coverage, gaps = tables$gaps, crossings = tables$threshold_crossings,
         descriptors = tables$descriptors, annual_rain = tables$annual_rain,
         weights = parts$weights$weights, catchment_rain = catchment,
         river_weights = own$table, river_rain = own$rain,
         limb_joins = tables$limb_joins, comparison = .comparisons(rivers, ratings),
         rating_differences = tables$rating_differences, gauged = tables$gauged,
         radar = tables$radar, river_radar = tables$river_gauge_radar,
         evaporation = tables$evaporation, evaporation_series = parts$evaporation$series,
         water_balance = parts$balance$table, behaviour = parts$behaviour$table,
         marked = tables$readings_marked, floods = tables$floods,
         annual_floods = tables$annual_floods, flood_frequency = tables$flood_frequency,
         rating_changes = tables$rating_changes, gauging_checks = tables$gauging_checks,
         approach = parts$approach[c("table", "windows", "hand_over")],
         model_scores = tables$model_scores,
         model_peaks = tables$model_peaks, model_grades = tables$model_grades,
         model_crossings = tables$model_crossings,
         model_crossing_grades = tables$model_crossing_grades, events = tables$largest_events, left_out = left_out,
         flags = flags, report = report,
         words = words_file, draft = draft),
    class = "flode_inception", name = name, folder = folder)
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
  in_use <- rain$coverage[rain$coverage$station %in% colnames(rain$rain), ]
  low <- in_use$station[in_use$readings_pct < 100 * s$min_coverage]
  flags <- .coverage_flags(in_use, s)
  below <- rain$below[rain$below > 0 & names(rain$below) %in% colnames(rain$rain)]
  if (length(below)) {
    flags <- c(flags, sprintf("%s has %d rain readings below zero, taken as missing.",
                              names(below), as.integer(below)))
  }
  list(flags = flags, findings = if (length(flags)) .finding(c(low, names(below)), "check", flags),
       left_out = if (length(rain$missing)) {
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
  dry <- .inception_dry_runs(daily)
  findings <- rbind(if (length(none)) .finding(none, "check", flags),
                    if (NROW(dry)) .finding(dry$gauge, "check", .dry_said(dry)))
  flags <- findings$text
  double <- if (ncol(rain$rain) > 1L) .inception_double_mass(daily, rain$gauges$name)
  list(
    annual = annual, flags = flags, findings = findings,
    left_out = if (is.null(double)) c("Double mass" = "it needs two rain gauges or more"),
    blocks = c(
      list(.h3("The rain gauges compared"),
           .inception_chart("cumulative_rain", function() .cumulative_chart(daily, s),
                            "Rain added up through each water year", .years_height(s)),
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

# Each column of daily rain added up through each water year.
.cumulative_chart <- function(daily, s) {
  long <- data.table::data.table(
    dateTime = rep(daily$day, ncol(daily$rain)), value = as.vector(daily$rain),
    gauge = rep(colnames(daily$rain), each = nrow(daily$rain)))
  reach.viz::plot_cumulative_rain(long, site_col = "gauge", from_year = s$from_year,
                                  to_year = s$to_year)
}

# The runs of days for which a gauge recorded nothing while the others averaged `least_mm` or more: a
# row each. A day with readings missing ends the run.
.inception_dry_runs <- function(daily, least_mm = 50) {
  gauges <- colnames(daily$rain)
  if (length(gauges) < 2L) return(NULL)
  do.call(rbind, lapply(gauges, function(g) {
    dry <- daily$rain[, g] %in% 0
    others <- rowMeans(daily$rain[, gauges != g, drop = FALSE], na.rm = TRUE)
    others[!is.finite(others)] <- 0
    run <- cumsum(c(TRUE, dry[-1] != dry[-length(dry)]))
    missed <- tapply(ifelse(dry, others, 0), run, sum)
    do.call(rbind, lapply(names(missed)[missed >= least_mm], function(r) {
      days <- daily$day[run == as.integer(r)]
      data.frame(gauge = g, from = days[1], to = days[length(days)], missed_mm = missed[[r]])
    }))
  }))
}

.dry_said <- function(dry) {
  sprintf("%s recorded no rain from %s to %s, while the others averaged %.0f mm.", dry$gauge,
          vapply(dry$from, .day_said, ""), vapply(dry$to, .day_said, ""), dry$missed_mm)
}

# Each gauge's daily rain against the mean of the others, headed with `titles`.
.inception_double_mass <- function(daily, gauges, name = "double_mass", titles = gauges) {
  series <- lapply(stats::setNames(gauges, gauges), function(g) {
    d <- data.frame(dateTime = as.POSIXct(daily$day), value = daily$rain[, g])
    reach.utils::hydro_series(d, "rainfall", "daily")
  })
  # With two gauges, each against the other is one chart twice.
  lapply(if (length(gauges) == 2L) 1L else seq_along(gauges), function(k) {
    others <- if (length(gauges) == 2L) gauges[-k] else "Mean of the others"
    .inception_chart(paste0(name, "_", k), function() {
      suppressMessages(reach.io::double_mass_plot(
        unname(series[-k]), series[[k]], output_units = "mm", weights_mode = "normalised",
        weights_x = rep(1, length(gauges) - 1L), title = titles[k],
        label_x = paste(others, "(mm)"), label_y = paste(gauges[k], "(mm)")))
    }, paste("Double mass:", titles[k]), 5)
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

# The files for PDM for PCs.
.inception_exports <- function(rivers, catchment, river_rain, evaporation, events, s) {
  if (!s$pdm_files) return(NULL)
  folder <- file.path(s$output_folder, "pdm")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  empty <- character(0)
  dry <- character(0)
  write_one <- function(d, parameter, name, of) {
    file <- file.path(folder, paste0(name, ".csv"))
    unlink(file)
    if (is.null(d)) return(NULL)
    names(d) <- c("dateTime", "value")
    d <- .pdm_series(d, parameter, s)
    if (!any(is.finite(d$value))) {
      empty <<- c(empty, of)
      return(NULL)
    }
    if (parameter == "rainfall" && attr(d, "filled_days") >= 1) {
      dry <<- c(dry, sprintf("%s: %.0f days with no rain gauge reading are zero in the PDM file.",
                             of, attr(d, "filled_days")))
    }
    known <- if (parameter == "evaporation") "rainfall" else parameter
    laid_out <- reach.io::format_for_pdm(d, known)
    names(laid_out)[ncol(laid_out)] <- parameter
    data.table::fwrite(laid_out, file)
    data.frame(file = paste0("pdm/", basename(file)), holds = of, rows = nrow(d),
               filled = attr(d, "filled"), blank = sum(!is.finite(d$value)))
  }
  # One from an earlier run whose evaporation has since been taken out of the settings.
  unlink(list.files(folder, "^evaporation(_.*)?[.]csv$", full.names = TRUE))
  written <- do.call(rbind, c(
    unlist(lapply(rivers, function(g) {
      lapply(c("flow", "level"), function(p) {
        write_one(g[[p]]$data[c("time", "value")], p, paste0(p, "_", .file_id(g$id)),
                  paste(g$name, p))
      })
    }), recursive = FALSE),
    list(write_one(catchment, "rainfall", "rainfall", "Catchment rain")),
    lapply(rivers, function(g) {
      write_one(river_rain[[g$name]], "rainfall", paste0("rainfall_", .file_id(g$id)),
                paste("Rain on the catchment of", g$name))
    }),
    lapply(evaporation, function(e) write_one(e$series, "evaporation", e$name, e$holds))))
  left_out <- if (length(empty)) {
    stats::setNames(rep("no readings between pdm_from and pdm_to", length(empty)),
                    paste("PDM file:", empty))
  }
  if (is.null(written)) return(list(left_out = left_out))
  if (!s$pdm_fill) written$filled <- NULL
  left <- .inception_event_files(events, s, folder)
  list(left_out = left_out, flags = dry, blocks = list(
    .h2("Files for PDM for PCs"),
    .show(written, "Files in the PDM layout"),
    if (length(left)) reach.utils::report_text(left),
    if (s$pdm_fill) {
      reach.utils::report_note(
        "pdm_fill is on. Missing rain is written as zero, so a long gap reads as a dry spell.",
        "Evaporation is joined across gaps of up to 4 days, and flow and level across gaps of up",
        "to an hour. Longer ones are left blank. Only the files are filled, not this report.")
    } else {
      reach.utils::report_note("A missing reading is left blank. PDM for PCs takes no blanks, so",
                               "fill them before you use a file that has any, or set pdm_fill.")
    }))
}

# The longest gap that pdm_fill joins across, in hours. Rain is set to zero whatever the gap.
.pdm_longest_gap <- c(evaporation = 96, flow = 1, level = 1)

# A series ready for PDM: a row for every step between its first and last, cut to pdm_from and pdm_to
# and, if pdm_fill is on, with its gaps filled. The attribute `filled` counts the steps filled.
.pdm_series <- function(d, parameter, s) {
  at <- as.numeric(d$dateTime)
  if (length(at) > 1L) {
    step <- stats::median(diff(at))
    every <- seq(at[1L], at[length(at)], by = step)
    # A record that is off its own time step is left as it is.
    if (all(at %in% every)) {
      d <- data.frame(dateTime = as.POSIXct(every, origin = "1970-01-01", tz = "UTC"),
                      value = as.numeric(d$value)[match(every, at)])
    }
  }
  missing <- !is.finite(d$value)
  # Filled before it is cut, so that a gap across either end has a reading on both sides.
  if (s$pdm_fill && sum(!missing) > 1L) {
    d$value <- as.numeric(if (parameter == "rainfall") {
      reach.utils::fill_gaps(d$value, "zero", label = parameter)
    } else {
      reach.utils::fill_gaps(d$value, "interpolate", label = parameter, dt = step / 3600,
                             max_gap_h = .pdm_longest_gap[[parameter]])
    })
  }
  keep <- rep(TRUE, nrow(d))
  if (!is.null(s$pdm_from)) keep <- keep & d$dateTime >= s$pdm_from
  if (!is.null(s$pdm_to)) keep <- keep & d$dateTime <= s$pdm_to
  filled <- sum(keep & missing & is.finite(d$value))
  structure(d[keep, ], filled = filled, filled_days = if (filled) filled * step / 86400 else 0)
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
