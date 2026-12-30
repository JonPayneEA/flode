# ============================================================ #
# Tool:         inception_models
# Description:  The models in use, and how each compares with its gauge, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       The models named in inception.yml, and the river gauges as read
# Outputs:      Report blocks, scores and flood peaks
# Dependencies: reach.validate, reach.viz, reach.utils, data.table
# ============================================================ #

# One model: what is known of it, and its simulated flow or level against its gauge's record.
.part_model <- function(m, rivers, s, period) {
  gauge <- if (!is.na(m$gauge)) {
    Filter(function(g) g$id == m$gauge, rivers)[[1L]]
  }
  blocks <- list(
    .h3(m$name),
    .details("Name in IMFS" = m$name, Type = m$type, River = m$river,
             Gauge = if (is.null(gauge)) NA_character_ else gauge$name,
             "Calibration report" = m$report, title = "The model"),
    if (is.na(m$description)) {
      .prompt("Say what the model covers, when it was calibrated and to what.")
    } else {
      reach.utils::report_text(m$description)
    })
  scored <- .model_scores(m, gauge, s, period)
  blocks <- c(blocks, scored$blocks, list(
    .prompt("Give its scores from performance testing, the forecast improvement records and what",
            "the duty officers say.")))
  c(list(blocks = blocks), scored[c("left_out", "scores", "peaks", "grades", "crossings", "crossing_grades",
                                   "flags")])
}

.model_scores <- function(m, gauge, s, period) {
  record <- if (is.null(m$flow_file)) "level" else "flow"
  file <- m[[paste0(record, "_file")]]
  left <- function(why) list(left_out = stats::setNames(why, paste(m$name, "scores")))
  if (is.null(file)) return(left("no flow_file or level_file of what it simulated"))
  if (is.null(gauge[[record]]$data)) return(left(paste("the gauge has no", record)))
  run <- .inception_series(m$name, file, record, period, NULL)
  if (is.null(run$data)) return(left(run$why))
  pairs <- merge(data.frame(time = gauge[[record]]$data$time, obs = gauge[[record]]$data$value),
                 run$data[c("time", "value")], by = "time")
  names(pairs)[3L] <- "sim"
  if (!is.na(m$score_from)) {
    pairs <- pairs[pairs$time >= as.POSIXct(m$score_from, format = "%Y-%m-%d", tz = "UTC"), ]
  }
  # The periods left out stay in the record for finding the peaks, which are listed with the reason.
  excluded <- rep(FALSE, nrow(pairs))
  for (k in seq_len(NROW(m$exclude))) {
    excluded <- excluded | (pairs$time >= m$exclude$from[k] & pairs$time <= m$exclude$to[k])
  }
  both <- is.finite(pairs$obs) & is.finite(pairs$sim) & !excluded
  if (sum(both) < 2L) return(left("it has no time in common with the gauge's record"))
  fit <- reach.validate::gof_metrics(ifelse(both, pairs$obs, NA), ifelse(both, pairs$sim, NA))
  peaks <- reach.validate::compare_peaks(
    pairs$time, pairs$obs, pairs$sim, n = s$performance_events, window_h = s$match_hours,
    volume_h = if (record == "flow") s$volume_hours)
  standards <- s$performance_standards
  peaks <- reach.validate::grade_peaks(peaks, record, standards, m$exclude)
  grades <- reach.validate::performance_summary(peaks, standards)
  used <- peaks[is.na(peaks$excluded), ]
  middle <- function(x) if (any(!is.na(x))) stats::median(x, na.rm = TRUE) else NA_real_
  day <- function(t) format(t, "%Y-%m-%d", tz = "UTC")
  scores <- data.frame(
    model = m$name, station = gauge$name, record = record, from = day(min(pairs$time[both])),
    to = day(max(pairs$time[both])), steps = sum(both), NSE = fit[["nse"]], KGE = fit[["kge"]],
    # A percentage of a level depends on where its zero is.
    bias_pct = if (record == "flow") fit[["pbias"]] else NA_real_,
    middle_peak_error = middle(used$error), middle_timing_hours = middle(used$timing_h))
  peaks <- cbind(model = m$name, record = record, rank = seq_len(nrow(peaks)), peaks)
  blocks <- .model_blocks(m, record, scores, peaks, pairs, s)
  if (nrow(grades)) {
    grades$measure <- .measure_words(grades$measure, record)
    step <- stats::median(as.numeric(diff(pairs$time), units = "mins"))
    blocks <- c(blocks, .grade_blocks(peaks, grades, record, standards, step))
  }
  crossed <- .model_crossings(m, gauge$thresholds, record, pairs, s)
  blocks <- c(blocks, crossed$blocks)
  short <- grades[!grades$meets, ]
  list(scores = scores, peaks = peaks, blocks = blocks,
       grades = if (nrow(grades)) cbind(model = m$name, grades),
       crossings = crossed$crossings, crossing_grades = crossed$grades,
       flags = c(if (nrow(short)) {
         sprintf("%s is short of the performance standards: %s, against %g%%.", m$name,
                 paste(sprintf("%s of %d peaks Moderate or better for %s",
                               paste0(round(short$moderate_or_better_pct), "%"), short$events,
                               short$measure), collapse = "; "), standards$share_pct)
       }, crossed$flag))
}

# The time the model crosses each of its gauge's thresholds in this record, against the gauge's.
.model_crossings <- function(m, thresholds, record, pairs, s) {
  mine <- if (!is.null(thresholds)) thresholds[thresholds$record == record, ]
  if (!NROW(mine)) {
    return(list(blocks = list(reach.utils::report_note(sprintf(paste(
      "Threshold crossings are not graded: the model gives %s, and the gauge has no threshold in",
      "%s."), record, record)))))
  }
  standards <- s$performance_standards
  each <- reach.validate::grade_crossings(
    reach.validate::compare_crossings(pairs$time, pairs$obs, pairs$sim,
                                      stats::setNames(mine$value, mine$name),
                                      window_h = s$match_hours), standards, m$exclude)
  grades <- reach.validate::crossing_summary(each, standards)
  if (!nrow(grades)) {
    return(list(blocks = list(reach.utils::report_note(
      "Neither the river nor the model crossed a threshold in this record."))))
  }
  when <- function(t) ifelse(is.na(t), NA, format(t, "%Y-%m-%d %H:%M", tz = "UTC"))
  shown <- data.frame(threshold = each$threshold,
                      gauge = ifelse(each$outcome %in% "false alarm", NA, when(each$time)),
                      model = when(each$sim_time), late_by_minutes = round(60 * each$timing_h),
                      grade = as.character(each$timing_grade), outcome = each$outcome,
                      left_out = each$excluded)
  if (all(is.na(shown$left_out))) shown$left_out <- NULL
  table <- grades
  table$moderate_or_better_pct <- round(table$moderate_or_better_pct)
  table$meets <- ifelse(table$meets, "yes", "no")
  short <- grades[grades$meets %in% FALSE, ]
  id <- .file_id(m$name)
  list(
    crossings = cbind(model = m$name, each), grades = cbind(model = m$name, grades),
    flag = if (nrow(short)) {
      sprintf("%s is short of the performance standards for when it crosses thresholds: %s, against %g%%.",
              m$name, paste(sprintf("%s of %d at %s Moderate or better",
                                    paste0(round(short$moderate_or_better_pct), "%"), short$events,
                                    short$threshold), collapse = "; "), standards$share_pct)
    },
    blocks = list(
      .show(table, paste0("When it crosses each threshold: the target is ", standards$share_pct,
                          "% Moderate or better")),
      .show(utils::head(shown, 30L), if (nrow(shown) > 30L) {
        "The first 30 crossings; the CSV has them all"
      } else {
        "Each crossing"
      }),
      reach.utils::report_note(
        "Only the time of a rise to the threshold is graded, found between readings by a straight",
        "line. One the model missed, or was already above, is Very Low. A false alarm has no grade:",
        "the river was below the threshold for", s$match_hours, "hours either side.")))
}

.measure_words <- function(measure, record) {
  unname(c(size = paste("peak", record), timing = "timing", volume = "volume")[measure])
}

# Each peak's grades, and how many of each, against the performance standards.
.grade_blocks <- function(peaks, grades, record, standards, step) {
  moderate <- standards$limits$timing_min[3L]
  each <- data.frame(rank = peaks$rank, time = format(peaks$time, "%Y-%m-%d %H:%M", tz = "UTC"),
                     size = as.character(peaks$peak_grade), timing = as.character(peaks$timing_grade),
                     volume = as.character(peaks$volume_grade), left_out = peaks$excluded)
  names(each)[3L] <- paste0("peak_", record)
  if (record == "level") each$volume <- NULL
  if (all(is.na(each$left_out))) each$left_out <- NULL
  grades$moderate_or_better_pct <- round(grades$moderate_or_better_pct)
  grades$meets <- ifelse(grades$meets, "yes", "no")
  list(
    .show(grades, paste0("Against the performance standards: the target is ", standards$share_pct,
                         "% Moderate or better")),
    .show(each, "The grade of each peak"),
    reach.utils::report_note(
      "The size, time and volume of a peak are graded apart. A model with no peak of its own near",
      "the observed one is Very Low for timing."),
    if (step > moderate) {
      reach.utils::report_note(sprintf(paste(
        "The two have a value in common every %g minutes, and a Moderate time is within %g. A peak",
        "one step out can't be Moderate, so the timing reads worse than it may be."), step, moderate))
    },
    if (length(standards$changed)) {
      reach.utils::report_note("This project has changed these limits from the usual:",
                               paste0(toString(standards$changed), "."))
    })
}

.model_blocks <- function(m, record, scores, peaks, pairs, s) {
  unit <- c(flow = "m3/s", level = "m")[[record]]
  fit <- scores[c("from", "to", "steps", "NSE", "KGE", "bias_pct", "middle_peak_error",
                  "middle_timing_hours")]
  shown <- peaks[c("rank", "time", "obs", "sim", "error", "error_pct", "timing_h",
                   "volume_error_pct")]
  shown$time <- format(shown$time, "%Y-%m-%d %H:%M", tz = "UTC")
  names(shown)[3:7] <- c("observed", "simulated", "error", "error_pct", "late_by_hours")
  if (record == "level") {
    fit$bias_pct <- NULL
    shown[c("error_pct", "volume_error_pct")] <- NULL
  }
  id <- .file_id(m$name)
  events <- .model_events(pairs, utils::head(peaks, 6L), max(s$match_hours, s$volume_hours))
  list(
    .show(.pct_round(fit), paste0("How it fits the ", record, " over these years (errors in ",
                                 unit, ")")),
    reach.utils::report_note(
      "NSE and KGE are 1 for a perfect fit. The errors are the simulated less the observed, and",
      "the middle one of the peaks below."),
    .show(.pct_round(shown), paste0("The highest peaks in the record, and the model's (",
                                   unit, ")"),
          csv = paste0("model_peaks_", id)),
    reach.utils::report_note(sprintf(paste(
      "The simulated peak is the highest within %g hours of the observed one. The time is blank",
      "where the model was still rising or falling at the end of that."), s$match_hours),
      if (record == "flow") sprintf("Volume is over %g hours either side.", s$volume_hours)),
    .inception_chart(paste0("model_events_", id), function() {
      reach.viz::plot_obs_sim_ts(events, x = "hours", site_col = "event", ncol = 2,
                                 x_label = "Hours from the observed peak",
                                 y_label = .record_units[[record]])
    }, "The largest events, observed and simulated",
    1.4 + 2.2 * ceiling(length(unique(events$event)) / 2)))
}

# The record about each peak, in hours from it, with the event it belongs to.
.model_events <- function(pairs, peaks, within) {
  data.table::rbindlist(lapply(seq_len(nrow(peaks)), function(k) {
    hours <- as.numeric(difftime(pairs$time, peaks$time[k], units = "hours"))
    near <- abs(hours) <= within
    data.table::data.table(hours = hours[near], observed = pairs$obs[near],
                           simulated = pairs$sim[near],
                           event = paste0(k, ". ", format(peaks$time[k], "%d %B %Y", tz = "UTC")))
  }))
}
