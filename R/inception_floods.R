# ============================================================ #
# Tool:         inception_floods
# Description:  Which floods are fit to calibrate on, and how rare each is, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       Each river gauge's flow and rain by the hour, and its daily highest flow
# Outputs:      Report blocks, tables and findings
# Dependencies: reach.forcing, reach.hydro, reach.io, reach.utils, reach.viz, data.table
# ============================================================ #

# Why screen_events() sets a flood aside, in words.
.flood_words <- c(
  small_rise = "a small rise on a large baseflow", quickflow_above_rain = "more flow than rain",
  gaps = "missing flow", missing_rain = "missing rain", flagged_peak = "a doubtful peak",
  flagged_rise = "a doubtful rise", above_gauging = "a peak above the highest gauging")

.flood_why <- function(flags) {
  vapply(strsplit(flags, "; ", fixed = TRUE), function(f) {
    # A doubted peak says enough.
    if ("flagged_peak" %in% f) f <- setdiff(f, "flagged_rise")
    paste(.flood_words[f], collapse = "; ")
  }, "")
}

# The events of one gauge, screened. `quality` is the flow's, reading by reading.
.floods_of <- function(events, r, quality, top_flow = NULL) {
  code <- .hourly_quality(quality, r$time)
  got <- reach.forcing::screen_events(events, r$flow, quality = code, highest_gauged_m3s = top_flow)
  got <- got[order(-got$peak_flow), ]
  data.frame(peak_time = r$time[got$peak_row], peak_cms = got$peak_flow, rain_mm = got$rain_mm,
             run_off_pct = if ("runoff_ratio" %in% names(got)) 100 * got$runoff_ratio else NA_real_,
             use = got$use, flags = got$flags)
}

# How many of the largest `n` floods rest on doubted readings, if it is half or more of them.
.flood_findings <- function(name, floods, n = 10L) {
  top <- utils::head(floods, n)
  doubted <- sum(grepl("flagged", top$flags))
  if (doubted < 2L || 2L * doubted < nrow(top)) return(NULL)
  .finding(name, "check", sprintf(paste("%s: %d of its %d largest floods rest on readings that are",
                                        "marked as doubtful."), name, doubted, nrow(top)))
}

.flood_blocks <- function(floods, n = 10L) {
  aside <- !floods$use
  why <- unlist(strsplit(.flood_why(floods$flags[aside]), "; ", fixed = TRUE))
  counted <- sort(table(why), decreasing = TRUE)
  counted <- counted[names(counted) != .flood_words[["above_gauging"]]]
  top <- utils::head(floods, n)
  shown <- data.frame(peak = format(top$peak_time, "%Y-%m-%d %H:%M", tz = "UTC"),
                      flow_cms = signif(top$peak_cms, 3), rain_mm = round(top$rain_mm))
  if (any(is.finite(top$run_off_pct))) shown$run_off_pct <- round(top$run_off_pct)
  shown$to_calibrate_on <- ifelse(top$use, "Yes", "No")
  note <- .flood_why(top$flags)
  if (any(note != "")) shown$to_note <- .capital(note)
  list(
    reach.utils::report_text(paste0(
      if (any(aside)) {
        sprintf("%d of the %d floods found are fit to calibrate on.", sum(floods$use), nrow(floods))
      } else {
        sprintf("All %d floods found are fit to calibrate on.", nrow(floods))
      },
      if (any(aside)) {
        paste0(" The others are set aside: ",
               .and(sprintf("%d for %s", as.integer(counted), names(counted))), ".",
               if (sum(counted) > sum(aside)) " Some have more than one fault.")
      })),
    .show(shown, sprintf("The %d largest", nrow(top))))
}

# ---- How rare each flood is ---------------------------------------------------------------------

# The highest flow of each day, for as long as there is a record: from flow_file, or the EA's own
# daily series. `why` says why there is none. The EA's days start at 09:00, and a file's are made to.
.daily_highest <- function(g, period, cache) {
  if (!is.null(g$flow$daily)) return(g$flow$daily)
  if (is.null(g$flow$data)) return(list(why = "no flow"))
  if (!is.null(g$flow_file)) return(list(why = "no daily flow in flow_file"))
  file <- file.path(cache, sprintf("%s_flow_daily_highest_%s.csv",
                                   gsub("[^A-Za-z0-9_-]", "_", g$id), as.Date(period$end, tz = "UTC")))
  if (period$finished && file.exists(file)) {
    kept <- data.table::fread(file)
    return(data.frame(day = as.Date(kept$day), highest = as.numeric(kept$highest)))
  }
  tryCatch({
    got <- reach.io::download_hydrology(
      "flow", from_date = "1950-01-01", to_date = as.Date(period$end, tz = "UTC"),
      wiski_ids = g$id, period_name = "daily", value_type = "max", chunk_by_year = FALSE)
    r <- if (!is.null(got$flow)) got$flow@readings
    .check(NROW(r) > 0L, "the EA has no daily highest flow for it")
    out <- .highest_by_day(as.Date(r$dateTime, tz = "UTC"), as.numeric(r$value))
    if (period$finished && all(got$summary$ok)) {
      dir.create(cache, recursive = TRUE, showWarnings = FALSE)
      data.table::fwrite(out, file)
    }
    out
  }, error = function(e) list(why = conditionMessage(e)))
}

.highest_by_day <- function(day, value) {
  ok <- is.finite(value)
  top <- tapply(value[ok], as.numeric(day[ok]), max)
  data.frame(day = as.Date(as.numeric(names(top)), origin = "1970-01-01"), highest = as.numeric(top))
}

# The days of a record finer than a day, each from 09:00.
.days_from_nine <- function(time) as.Date(time - 9 * 3600, tz = "UTC")

# QMED, with its 95% range, and the growth curve as far as the record can say. The FEH takes a gauge's
# own record up to a return period of half its length.
.flood_frequency <- function(daily, least = 10L) {
  if (!is.null(daily$why)) return(daily["why"])
  if (nrow(daily) < 2L) return(list(why = "under two days of flow"))
  peaks <- as.data.frame(reach.hydro::annual_maxima(daily$highest, daily$day))
  peaks <- peaks[peaks$complete >= 0.9 & peaks$annual_max > 0, ]
  n <- nrow(peaks)
  if (n < 4L) {
    return(list(why = sprintf("%d full water %s of flow, and it takes 4", n,
                              if (n == 1L) "year" else "years")))
  }
  tryCatch({
    qmed <- reach.hydro::qmed_gauged(peaks$annual_max)
    rarer <- c(2, 5, 10, 20, 50)
    rarer <- rarer[rarer <= n / 2]
    curve <- if (n >= least) {
      # Its own ranges leave out how unsure QMED is, so they are too narrow to show.
      as.data.frame(reach.hydro::feh_single_site(peaks$annual_max, return_periods = rarer,
                                                 n_boot = 0L)$growth_curve)
    }
    list(peaks = peaks, qmed = qmed@value, low = qmed@lower, high = qmed@upper, years = n,
         curve = curve)
  }, error = function(e) list(why = conditionMessage(e)))
}

# How often a flow is passed, between the return periods the curve gives.
.how_rare <- function(flow, curve) {
  at <- findInterval(flow, curve$flow)
  T <- curve$return_period_yr
  ifelse(at == 0L, "In most years",
         ifelse(at == length(T), sprintf("Rarer than 1 year in %g", T[length(T)]),
                sprintf("1 year in %g to 1 in %g", T[pmax(at, 1L)], T[pmin(at + 1L, length(T))])))
}

# QMED from the FEH descriptors, by the 2008 equation, or why not.
.qmed_from_descriptors <- function(g) {
  if (is.null(g$descriptors_file)) return(list(why = "no descriptors_file"))
  about <- tryCatch(.inception_descriptors(g$descriptors_file), error = conditionMessage)
  if (is.character(about)) return(list(why = about))
  need <- c("AREA", "SAAR", "FARL", "BFIHOST")
  gone <- setdiff(need, names(about))
  if (length(gone)) {
    return(list(why = paste0("the descriptors have no ", .and(gone), if (
      "BFIHOST" %in% gone && "BFIHOST19" %in% names(about)) {
      ", and BFIHOST19 cannot stand in for it"
    })))
  }
  use <- c(need, intersect("URBEXT2000", names(about)))
  tryCatch({
    got <- reach.hydro::qmed_cds(reach.hydro::catchment_descriptors(
      stats::setNames(as.numeric(unlist(about[use])), use)))
    list(qmed = got@value, low = got@lower, high = got@upper,
         urban = "URBEXT2000" %in% names(about) && about[["URBEXT2000"]] > 0.03)
  }, error = function(e) list(why = conditionMessage(e)))
}

.frequency_blocks <- function(g, f, from) {
  number <- function(x) format(signif(x, 3), trim = TRUE, drop0trailing = TRUE)
  years <- range(f$peaks$water_year)
  flows <- g$thresholds[g$thresholds$record %in% "flow", ]
  highest <- max(g$flow$data$value, na.rm = TRUE)
  rare <- if (!is.null(f$curve)) {
    asked <- data.frame(flow_of = c(flows$name, "Highest in these years"),
                        flow_cms = signif(c(flows$value, highest), 3))
    asked$how_often <- .how_rare(c(flows$value, highest), f$curve)
    asked[order(asked$flow_cms), ]
  }
  c(list(reach.utils::report_text(paste(
    sprintf(paste("QMED, the flood passed in half of all years, is %s m3/s (%s to %s) by the highest",
                  "flow of %d water years between %d and %d."), number(f$qmed), number(f$low),
            number(f$high), f$years, years[1L], years[2L]),
    if (is.null(from$why)) {
      sprintf("The descriptors alone give %s m3/s (%s to %s)%s.", number(from$qmed),
              number(from$low), number(from$high),
              if (from$urban) ", with no allowance for its towns" else "")
    },
    if (is.null(f$curve)) "Under 10 years is too few to say how rare a flood is."))),
    if (!is.null(f$curve)) {
      list(.show(data.frame(one_year_in = f$curve$return_period_yr, flow_cms = signif(f$curve$flow, 3)),
                 "How large a flood of each rarity is"),
           .show(rare, "How rare each flow is"))
    },
    list(.inception_chart(paste0("annual_floods_", .file_id(g$id)), function() {
      .annual_chart(f)
    }, paste("The highest flow of each water year at", g$name, "and QMED (dashed)"), 3.5)))
}

.annual_chart <- function(f) {
  water_year <- annual_max <- NULL  # columns of `peaks`, named for the package check
  ggplot2::ggplot(f$peaks, ggplot2::aes(water_year, annual_max)) +
    ggplot2::geom_col(fill = reach.viz::flood_colours()[["observed"]], alpha = 0.4, width = 0.7) +
    ggplot2::geom_hline(yintercept = f$qmed, linetype = "dashed") +
    ggplot2::labs(x = "Water year, by the year it starts in", y = "Highest flow (m3/s)") +
    reach.viz::theme_flood()
}

# Every river gauge's floods. `behaviour` holds the events each was found to have.
.part_floods <- function(rivers, records, behaviour, quality, ratings, period, cache) {
  names <- vapply(rivers, `[[`, "", "name")
  each <- lapply(seq_along(rivers), function(k) {
    g <- rivers[[k]]
    events <- behaviour$each[[k]]$events
    floods <- if (NROW(events)) {
      .floods_of(events, records[[k]], quality[[k]]$flow, ratings[[k]]$top_flow)
    }
    f <- .flood_frequency(.daily_highest(g, period, cache))
    from <- .qmed_from_descriptors(g)
    left <- function(why, what) if (!is.null(why)) stats::setNames(why, paste(g$name, what))
    blocks <- c(if (!is.null(floods)) .flood_blocks(floods),
                if (is.null(f$why)) .frequency_blocks(g, f, from))
    list(
      name = g$name, floods = if (!is.null(floods)) cbind(station = g$name, floods),
      peaks = if (is.null(f$why)) {
        data.frame(station = g$name, water_year = f$peaks$water_year,
                   highest_cms = f$peaks$annual_max, complete_pct = 100 * f$peaks$complete)
      },
      frequency = if (!is.null(f$curve)) {
        data.frame(station = g$name, one_year_in = f$curve$return_period_yr,
                   flow_cms = f$curve$flow)
      },
      qmed = f$qmed, findings = if (!is.null(floods)) .flood_findings(g$name, floods),
      left_out = c(left(f$why, "flood frequency"),
                   if (!is.null(g$descriptors_file)) left(from$why, "QMED from its descriptors")),
      blocks = if (length(blocks)) {
        c(if (length(rivers) > 1L) list(reach.utils::report_heading(g$name, 4L)), blocks)
      })
  })
  blocks <- .blocks_of(each)
  list(
    each = stats::setNames(each, names), table = .bind(each, "floods"),
    peaks = .bind(each, "peaks"), frequency = .bind(each, "frequency"),
    findings = do.call(rbind, lapply(each, `[[`, "findings")),
    left_out = unlist(lapply(each, `[[`, "left_out")),
    blocks = if (length(blocks)) c(list(.h3("Floods")), blocks, list(
      reach.utils::report_note(
        "A flood above the highest gauging is kept: its size may be out, but rarely its timing.",
        "QMED's range covers the chance of these years being unusual, and not a rating that is wrong.",
        "Rarer floods are less sure still, and a gauge's own record says little of one rarer than 1",
        "year in half its length. These are no design floods: take those from the FEH's pooled",
        "method."),
      .prompt("Say which floods to calibrate on, and why any that is set aside should come back."))))
}
