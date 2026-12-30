# =============================================================================
# Tool: inception_decisions
# Description: Does what inception.yml decides for each rain gauge, and shows what it changed; and
#              the inception report's opening table of which records can be used
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: the rain gauges as read; what the checks found
# Outputs: the rain to use, a table of what was done, and the report's opening blocks
# Dependencies: reach.forcing, reach.utils
# =============================================================================

# Whether each time falls in British Summer Time.
.summer_time <- function(time) as.POSIXlt(time, tz = "Europe/London")$isdst > 0


# The rain with inception.yml's decisions made. `rain$recorded` keeps every gauge as it was read,
# and `rain$decisions` says what was done, a row each.
.decide_rain <- function(rain) {
  if (is.null(rain$rain)) return(rain)
  g <- rain$gauges
  rain$recorded <- rain$rain
  rain$read <- g
  said <- list()
  for (k in seq_len(nrow(g))) {
    v <- rain$rain[, k]
    note <- function(what) {
      said[[length(said) + 1L]] <<- data.frame(gauge = g$name[k], decision = what,
                                               reason = g$reason[k])
    }
    if (g$dropped[k]) {
      note("Left out")
      next
    }
    if (g$shift_hours[k] != 0) {
      steps <- g$shift_hours[k] * 3600 / rain$step
      .check(abs(steps - round(steps)) < 1e-6, paste0(
        g$name[k], ": shift_hours must be a whole number of the record's steps, ",
        rain$step / 60, " minutes"))
      by <- seq_along(v) - as.integer(round(steps))
      v <- ifelse(by >= 1L & by <= length(v), v[pmin(pmax(by, 1L), length(v))], NA_real_)
      note(sprintf("Moved %s %s", .hours_said(g$shift_hours[k]),
                   if (g$shift_hours[k] < 0) "earlier" else "later"))
    }
    if (g$local_time[k]) {
      hour <- as.integer(3600 / rain$step)
      by <- seq_along(v) + ifelse(.summer_time(rain$time), hour, 0L)
      v <- v[by]
      note("Moved from local time to GMT")
    }
    spells <- g$blanked[[k]]
    for (i in seq_len(NROW(spells))) {
      day <- as.Date(rain$time, tz = "UTC")
      v[day >= spells$from[i] & day <= spells$to[i]] <- NA_real_
      note(sprintf("Left out from %s to %s", .day_said(spells$from[i]), .day_said(spells$to[i])))
    }
    rain$rain[, k] <- v
  }
  rain$decisions <- do.call(rbind, said)
  rain$rain <- rain$rain[, !g$dropped, drop = FALSE]
  rain$gauges <- g[!g$dropped, ]
  rain
}

.day_said <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))

.decision_blocks <- function(decision) {
  list(reach.utils::report_text(paste0(
    "Decided in inception.yml: ",
    paste0(tolower(substr(decision$decision, 1L, 1L)), substring(decision$decision, 2L),
           collapse = "; "),
    ". Reason: ", unique(decision$reason), ".")))
}

# The catchment rain from every gauge as it was recorded, weighted as if nothing had been decided.
.recorded_rain <- function(rain, boundary, s, grid) {
  all <- rain
  all$rain <- rain$recorded
  all$gauges <- rain$read
  weights <- if (!is.null(boundary)) {
    .weigh_gauges(all$gauges, boundary, s$catchment_saar, grid)$weights
  }
  .catchment_rain(all, weights)
}

# The catchment rain as recorded and as decided.
.rain_compared <- function(time, before, after) {
  one <- function(v) {
    day <- (as.numeric(time) - 9 * 3600) %/% 86400
    hour <- as.numeric(time) %/% 3600
    c(sum(v, na.rm = TRUE), max(rowsum(v, day, na.rm = TRUE)), max(rowsum(v, hour, na.rm = TRUE)))
  }
  data.frame(measure = c("Total", "Wettest day, from 09:00", "Wettest hour"),
             as_recorded_mm = round(one(before), 1), as_decided_mm = round(one(after), 1))
}

.levels_said <- c(fix = "Fix first", check = "Check first", none = "Usable", alone = "Not checked",
                  gone = "Not read", out = "Left out")

# Every record with what the checks suggest and why, the worst first and then by weight.
# `balance` is each river gauge's, by name.
.records_table <- function(rivers, profiles, ratings, found, rain, gauges, weights,
                           balance = list()) {
  river <- do.call(rbind, lapply(seq_along(rivers), function(k) {
    name <- rivers[[k]]$name
    why <- c(profiles[[k]]$flags, ratings[[k]]$flags, found$text[found$gauge == name])
    # The table names the gauge already.
    why <- sub(paste0("^", .plain(name), "('s)?:? "), "", why)
    read <- !is.null(rivers[[k]]$flow$data) || !is.null(rivers[[k]]$level$data)
    data.frame(record = name, kind = "River gauge", weight = NA_real_,
               level = if (!read) "gone" else if (length(why)) "check" else "none",
               why = if (!read) {
                 "No flow or level could be read."
               } else if (length(why)) {
                 paste(.capital(why), collapse = " ")
               } else {
                 checked <- c("how full it is", if (!is.null(ratings[[k]]$joins)) "its rating",
                              if (isTRUE(balance[[name]]$diagnosis$gap$kind == "closes")) {
                                "its water balance"
                              })
                 if (length(checked) == 1L) {
                   "No fault found, but only how full it is was checked."
                 } else {
                   paste0("No fault found in ", .and(checked), ".")
                 }
               })
  }))
  in_use <- if (is.null(gauges)) 0L else sum(!gauges$dropped & !gauges$name %in% names(rain$missing))
  rain_rows <- do.call(rbind, lapply(seq_len(NROW(gauges)), function(k) {
    name <- gauges$name[k]
    mine <- found[found$gauge == name, ]
    dropped <- gauges$dropped[k]
    gone <- name %in% names(rain$missing)
    level <- if (gone) "gone" else if (dropped) "out" else if ("fix" %in% mine$level) {
      "fix"
    } else if (nrow(mine)) {
      "check"
    } else if (in_use < 2L) {
      "alone"
    } else {
      "none"
    }
    why <- if (gone) {
      .capital(rain$missing[[name]])
    } else if (dropped) {
      gauges$reason[k]
    } else {
      paste(.capital(sub(paste0("^", .plain(name), "('s)? "), "", mine$text)), collapse = " ")
    }
    data.frame(record = name, kind = "Rain gauge",
               weight = if (name %in% names(weights)) weights[[name]] else NA_real_,
               level = level, why = why)
  }))
  out <- rbind(river, rain_rows)
  if (is.null(out)) return(NULL)
  told <- out$kind == "Rain gauge" & out$level == "none"
  out$why[told] <- ifelse(out$record[told] %in% rain$decisions$gauge,
                          "The checks found nothing once it was put right.",
                          "The checks found nothing.")
  out$why[out$level == "alone"] <- "There is no other rain gauge to check it against."
  heavy <- ifelse(is.na(out$weight), 2, out$weight)
  out <- out[order(match(out$level, c("fix", "check", "alone", "none", "gone", "out")), -heavy), ]
  rownames(out) <- NULL
  out
}

.plain <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)

.capital <- function(x) paste0(toupper(substr(x, 1L, 1L)), substring(x, 2L))

# The report's opening: which records can be used, what to do first and what has been decided.
.section_records <- function(records, found, rain, change) {
  if (is.null(records)) return(NULL)
  shown <- data.frame(Record = records$record, Kind = records$kind,
                      Weight = ifelse(is.na(records$weight), "",
                                      sprintf("%.0f%%", 100 * records$weight)),
                      Suggested = unname(.levels_said[records$level]), Why = records$why)
  if (all(shown$Weight == "")) shown$Weight <- NULL
  todo <- found[!is.na(found$do), ]
  todo <- todo[order(match(todo$gauge, records$record)), ]
  blocks <- c(
    list(.h3("Which records can be used"),
         reach.utils::report_table(shown, "What the checks suggest of each record")),
    list(reach.utils::report_note(
      "These are suggestions, and the decision is yours. Usable means that the checks found nothing,",
      "not that the record is right. Weight is a rain gauge's share of the catchment.")),
    if (nrow(todo)) {
      list(reach.utils::report_text(
             "To put a rain gauge right, add these to it in inception.yml, with a reason, and run the",
             "report again:"),
           reach.utils::report_list(sprintf("%s: %s", todo$gauge, todo$do)))
    },
    if (NROW(rain$decisions)) {
      list(reach.utils::report_table(
             stats::setNames(rain$decisions, c("Gauge", "Decision", "Reason")),
             "What was decided in inception.yml"),
           .show(change, "The catchment rain, before and after"))
    })
  lapply(blocks, reach.utils::in_summary)
}
