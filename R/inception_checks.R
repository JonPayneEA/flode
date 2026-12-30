# =============================================================================
# Tool: inception_checks
# Description: Checks each rain gauge against the others and the river, for the inception report
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: the rain gauges as read and as decided on; the river gauges' flow
# Outputs: what was found of each gauge, with the tables and charts behind it
# Dependencies: reach.forcing, reach.utils, reach.viz
# =============================================================================

# One thing found of a gauge. `level` is "fix" or "check"; `do` is what to do about it, if anything
# more than look into it.
.finding <- function(gauge, level, text, do = NA_character_) {
  data.frame(gauge = gauge, level = level, text = text, do = do)
}

# Rain by the hour, an hour with a step missing being missing: `rain` as it is if hourly already.
# Storms cross a catchment in minutes, so a finer step would find lags that are only weather.
.hourly_rain <- function(rain, time, step) {
  if (step >= 3600) return(list(rain = rain, time = time))
  hour <- as.numeric(time) %/% 3600
  keep <- unique(hour)
  out <- rowsum(rain, hour, reorder = FALSE)
  out[tabulate(match(hour, keep)) < 3600 / step, ] <- NA
  rownames(out) <- NULL
  list(rain = out, time = as.POSIXct(keep * 3600, origin = "1970-01-01", tz = "UTC"))
}

.mean_of <- function(x) {
  out <- rowMeans(x, na.rm = TRUE)
  out[!is.finite(out)] <- NA_real_
  out
}

.clock_of <- function(time, series, others) {
  reach.forcing::clock_check(time, series, .mean_of(others), max_lag_h = 6)
}

.clock_out <- function(k) !k$verdict %in% c("in step", "not enough rain")

# The gauges fit to hold the others to. One at fault spoils the mean the others are held to, so the
# worst is taken out and the rest are looked at again, down to two. `fault` gives how far one gauge
# is out against the others it is given, 0 for not at all.
.gauges_agreeing <- function(gauges, fault) {
  while (length(gauges) > 2L) {
    out <- vapply(gauges, function(g) fault(g, setdiff(gauges, g)), numeric(1))
    if (all(out <= 0)) break
    gauges <- gauges[-which.max(out)]
  }
  gauges
}

.clocks_agreeing <- function(time, rain) {
  .gauges_agreeing(colnames(rain), function(g, others) {
    k <- .clock_of(time, rain[, g], rain[, others, drop = FALSE])
    if (.clock_out(k)) max(k$lags$r_best - k$lags$r_zero, na.rm = TRUE) else 0
  })
}

.catches_agreeing <- function(day, rain) {
  .gauges_agreeing(colnames(rain), function(g, others) {
    k <- .drift_checks(rain[, g], rain[, others, drop = FALSE], day)
    step <- k[k$check == "change_point", ]
    if (step$flag == "flagged") abs(log1p(step$value / 100)) else 0
  })
}

.hours_said <- function(h) {
  h <- abs(h)
  if (h == 1) "an hour" else paste(format(h), "hours")
}

# What a clock check says, or NULL for a clock in step. `pair` is the other gauge where there are
# only two to go on, so that neither can be blamed.
.clock_finding <- function(gauge, k, pair = NULL) {
  if (!.clock_out(k)) return(NULL)
  lag <- k$lags$lag_h
  judged <- k$lags$lag_counts
  late <- function(h) paste(.hours_said(h), if (h > 0) "late" else "early")
  if (!is.null(pair)) {
    return(.finding(gauge, "check", sprintf(
      "%s and %s are %s apart, and with two gauges to go on neither can be blamed.", gauge, pair,
      .hours_said(lag[judged][1]))))
  }
  if (k$verdict == "logged in local time") {
    return(.finding(gauge, "fix", sprintf(
      "%s is an hour late in summer time only, so its logger keeps local time.", gauge),
      "local_time: true"))
  }
  if (grepl("^out in ", k$verdict)) {
    return(.finding(gauge, "check", sprintf(
      "%s is %s in %s. The rest of the year had too little rain to judge.", gauge,
      late(lag[judged]), if (judged[1]) "summer time" else "winter")))
  }
  if (k$verdict %in% c("unsteady", "an hour out in summer time")) {
    said <- vapply(lag, function(h) if (h == 0) "in step" else late(h), "")
    return(.finding(gauge, "check", sprintf(
      "%s is %s in summer time and %s in winter, so its clock may not be steady.", gauge, said[1],
      said[2])))
  }
  .finding(gauge, "fix", sprintf("%s's clock is %s.", gauge, late(lag[1])),
           sprintf("shift_hours: %g", -lag[1]))
}

# Daily rain against the median of the others: `day`s from 09:00 GMT.
.daily_checks <- function(own, others, day) {
  middle <- apply(others, 1L, stats::median, na.rm = TRUE)
  reach.forcing::daily_agreement(own, middle, month = format(day, "%Y-%m"))
}

.daily_findings <- function(gauge, checks) {
  row <- function(name) checks[checks$check == name, ]
  flagged <- function(name) row(name)$flag %in% c("low", "high", "flagged")
  out <- NULL
  if (flagged("hit_rate")) {
    out <- rbind(out, .finding(gauge, "check", sprintf(
      "%s had rain on only %.0f%% of the days that were wet at the others.", gauge,
      100 * row("hit_rate")$value)))
  }
  if (flagged("false_alarm")) {
    out <- rbind(out, .finding(gauge, "check", sprintf(
      "%.0f%% of %s's wet days were dry at the others.", 100 * row("false_alarm")$value, gauge)))
  }
  for (name in c("dry_while_wet", "wet_while_dry")) {
    months <- strsplit(row(name)$months, ",? +")[[1L]]
    if (!length(months)) next
    shown <- format(as.Date(paste0(utils::head(months, 3L), "-01")), "%B %Y")
    if (length(months) > 3L) shown <- c(shown, paste(length(months) - 3L, "more months"))
    shown <- if (length(shown) > 1L) {
      paste(paste(utils::head(shown, -1L), collapse = ", "), "and", utils::tail(shown, 1L))
    } else {
      shown
    }
    out <- rbind(out, .finding(gauge, "check", sprintf(
      if (name == "dry_while_wet") {
        "%s recorded nothing on three days or more that were wet at the others, in %s."
      } else {
        "%s was wet on three days or more that were dry at the others, in %s."
      }, gauge, shown)))
  }
  out
}

# Daily rain without the dry runs, .inception_dry_runs()'s table: they are flagged for what they are,
# and would pass for a drift, in this gauge or in one it is held to.
.without_dry <- function(daily, day, dry) {
  for (i in seq_len(NROW(dry))) {
    daily[day >= dry$from[i] & day <= dry$to[i], dry$gauge[i]] <- NA
  }
  daily
}

# Each month's rain against the mean of the others', over the months full at the gauge. The others
# are scaled to one average first, or a gap in a wet one would lower the mean and pass for a step.
.drift_checks <- function(own, others, day) {
  average <- colMeans(others, na.rm = TRUE)
  others <- sweep(others[, average > 0, drop = FALSE], 2L, average[average > 0] / mean(average), "/")
  month <- format(day, "%Y-%m")
  total <- function(x) as.numeric(tapply(x, month, sum))
  first <- as.Date(paste0(sort(unique(month)), "-01"))
  number <- as.integer(format(first, "%m"))
  reach.forcing::ratio_checks(
    total(own), total(.mean_of(others)), year = as.integer(format(first, "%Y")) - (number < 10L),
    month = number, seed = 1L)
}

# Only a step that passes Pettitt's test is flagged. The trend is shown and not flagged: against so few
# neighbours most sound gauges drift by more than its limit, which is meant for a grid or radar.
.drift_findings <- function(gauge, checks, pair = NULL) {
  step <- checks[checks$check == "change_point", ]
  if (step$flag != "flagged") return(NULL)
  if (!is.null(pair)) {
    return(.finding(gauge, "check", sprintf(paste(
      "%s and %s changed by %.0f%% against each other from %s on, and with two gauges to go on",
      "neither can be blamed."), gauge, pair, abs(step$value), reach.utils::water_year_label(step$at))))
  }
  .finding(gauge, "check", sprintf(
    "%s caught %.0f%% %s against the others from %s on.", gauge, abs(step$value),
    if (step$value > 0) "more" else "less", reach.utils::water_year_label(step$at)))
}

# Every check of every gauge read. The gauges as decided on are what they are held to, each without
# itself. `recorded` is found on the record as it came, and `used` with the decisions made.
.check_gauges <- function(rain) {
  if (is.null(rain$rain) || ncol(rain$rain) < 2L) return(NULL)
  held <- .hourly_rain(rain$rain, rain$time, rain$step)
  held_daily <- .inception_daily(rain)
  sound <- .clocks_agreeing(held$time, held$rain)
  held_daily$rain <- .without_dry(held_daily$rain, held_daily$day, .inception_dry_runs(held_daily))
  steady <- .catches_agreeing(held_daily$day, held_daily$rain)

  one <- function(gauge, hourly, daily) {
    others <- setdiff(sound, gauge)
    # Two gauges left that disagree: each is all there is to hold the other to.
    pair <- if (length(others) == 1L) others
    clock <- .clock_of(held$time, hourly, held$rain[, others, drop = FALSE])
    rest <- held_daily$rain[, setdiff(colnames(held_daily$rain), gauge), drop = FALSE]
    agree <- .daily_checks(daily, rest, held_daily$day)
    level <- setdiff(steady, gauge)
    drift <- .drift_checks(daily, held_daily$rain[, level, drop = FALSE], held_daily$day)
    list(clock = clock, daily = agree, drift = drift, pair = pair,
         findings = rbind(.clock_finding(gauge, clock, pair),
                          .daily_findings(gauge, agree),
                          .drift_findings(gauge, drift, if (length(level) == 1L) level)))
  }
  all <- list(rain = rain$recorded, time = rain$time, step = rain$step)
  hourly <- .hourly_rain(all$rain, all$time, all$step)$rain
  daily <- .inception_daily(all)$rain
  daily <- .without_dry(daily, held_daily$day,
                        .inception_dry_runs(list(day = held_daily$day, rain = daily)))
  recorded <- lapply(stats::setNames(nm = colnames(all$rain)), function(g) {
    one(g, hourly[, g], daily[, g])
  })
  used <- lapply(stats::setNames(nm = colnames(rain$rain)), function(g) {
    if (!g %in% rain$decisions$gauge) return(recorded[[g]])
    one(g, held$rain[, g], held_daily$rain[, g])
  })
  list(recorded = recorded, used = used)
}

# The checks of one gauge as a table: what each found, in a person's words.
.checks_table <- function(k) {
  days <- function(name) k$daily[k$daily$check == name, ]
  drift <- function(name) k$drift[k$drift$check == name, ]
  few <- "Too little rain to say"
  short <- "Under 10 years, so not judged"
  share <- function(x) if (x$flag == "too_few") few else sprintf("%.0f%%", 100 * x$value)
  change <- function(x) if (x$flag == "too_few") short else sprintf("%+.0f%%", x$value)
  lag <- function(i) {
    if (k$clock$lags$wet_steps[i] < 30) return(few)
    h <- k$clock$lags$lag_h[i]
    if (h == 0) "In step" else paste(.hours_said(h), if (h > 0) "late" else "early")
  }
  ratio <- drift("typical_ratio")
  data.frame(
    check = c("Clock in summer time", "Clock in winter",
              "Days wet at the others when it was wet too",
              "Its wet days that were dry at the others", "Its monthly rain over the others'",
              "Trend against the others in ten years", "Largest step against the others"),
    result = c(lag(1L), lag(2L), share(days("hit_rate")), share(days("false_alarm")),
               if (is.na(ratio$value)) few else sprintf("%.2f", ratio$value),
               change(drift("trend")), change(drift("change_point"))))
}

# Every gauge's checks in one table, for a CSV: the gauges as recorded.
.all_checks <- function(checks) {
  do.call(rbind, lapply(names(checks$recorded), function(g) {
    k <- checks$recorded[[g]]
    lags <- k$clock$lags
    rbind(
      data.frame(gauge = g, check = paste0("clock_", lags$period, "_hours_late"),
                 value = lags$lag_h, n = lags$wet_steps,
                 flag = ifelse(lags$lag_counts, "flagged", "ok")),
      data.frame(gauge = g, k$daily[c("check", "value", "n", "flag")]),
      data.frame(gauge = g, k$drift[c("check", "value", "n", "flag")]))
  }))
}

# How well a gauge's rain matches the others' as its clock is moved, in winter.
.clock_chart <- function(gauge, k, id) {
  .inception_draw(paste0("clock_", .file_id(id)), function() {
    d <- k$clock$correlogram
    colours <- reach.viz::flood_colours()
    reach.viz::flood_par()
    reach.viz::flood_plot(NA, xlim = range(d$lag_h), ylim = c(min(0, d$r, na.rm = TRUE), 1),
                          xlab = "Hours behind the others", ylab = "Correlation of hourly rain")
    graphics::abline(v = 0, col = colours[["rule"]])
    for (p in c("summer", "winter")) {
      one <- d[d$period == p, ]
      colour <- colours[[if (p == "summer") "alternative" else "simulated"]]
      graphics::lines(one$lag_h, one$r, col = colour, lwd = 2)
      best <- which.max(one$r)
      graphics::points(one$lag_h[best], one$r[best], col = colour, pch = 19, cex = 1.3)
    }
    reach.viz::flood_key(c("Summer time", "Winter"), col = colours[c("alternative", "simulated")],
                         lty = 1)
  }, paste0(gauge, "'s rain against the others', its clock moved hour by hour. The dots are the best ",
            "match: at 0 the clock is in step."))
}

.inception_draw <- function(name, draw, caption, height = 4) {
  reach.utils::report_figure(name, draw, caption, width = 9, height = height)
}

# What the checks found of one gauge, for its profile.
.checks_blocks <- function(g, checks, decision) {
  k <- checks$recorded[[g$name]]
  said <- if (NROW(decision)) .decision_blocks(decision)
  if (is.null(k)) return(said)
  after <- checks$used[[g$name]]
  c(list(.show(.checks_table(k), "The gauge as recorded, against the others")),
    if (length(k$pair)) {
      list(reach.utils::report_note(
        "There is one other gauge to go on, so a clock out of step could be either's."))
    },
    lapply(k$findings$text, reach.utils::report_text),
    if (.clock_out(k$clock)) list(.clock_chart(g$name, k, g$id)),
    said,
    if (NROW(decision) && !is.null(after)) {
      list(reach.utils::report_text(if (NROW(after$findings)) {
        paste("With that done, the checks still find:", paste(after$findings$text, collapse = " "))
      } else {
        "With that done, the checks find nothing."
      }))
    })
}

# Which gauge each river gauge's flow answers to, over its 20 highest events.
.part_response <- function(rivers, rain, checks) {
  if (is.null(rain$rain) || ncol(rain$rain) < 2L) return(list())
  hourly <- .hourly_rain(rain$rain, rain$time, rain$step)
  each <- lapply(rivers, function(g) {
    if (is.null(g$flow$data)) return(NULL)
    d <- g$flow$data[is.finite(g$flow$data$value), ]
    mean_flow <- tapply(d$value, as.numeric(d$time) %/% 3600, mean)
    flow <- as.numeric(mean_flow[as.character(as.numeric(hourly$time) %/% 3600)])
    tryCatch(reach.forcing::gauge_response(hourly$rain, flow, time = hourly$time)$summary,
             error = function(e) conditionMessage(e))
  })
  names(each) <- vapply(rivers, `[[`, "", "name")
  bad <- vapply(each, is.character, logical(1))
  left <- if (any(bad)) {
    stats::setNames(unlist(each[bad]), paste(names(each)[bad], "against the rain gauges"))
  }
  each <- Filter(is.data.frame, each)
  if (!length(each)) return(list(left_out = left))
  table <- do.call(rbind, lapply(names(each), function(n) {
    e <- each[[n]]
    data.frame(station = n, gauge = e$gauge, hours_before_the_river = e$lag_h,
               correlation = round(e$r, 2), best_in_events = e$event_wins)
  }))
  blamed <- unlist(lapply(checks$used, function(k) {
    if (.clock_out(k$clock)) k$findings$gauge[1L]
  }))
  findings <- do.call(rbind, lapply(names(each), function(n) {
    e <- each[[n]]
    behind <- e$gauge[which(e$lag_h < 0)]
    # Every gauge behind the river points at the river's clock, not at theirs.
    if (length(behind) == nrow(e)) {
      return(.finding(n, "check", sprintf(
        "%s rises before any of the rain gauges, so its clock may be late or early.", n)))
    }
    behind <- setdiff(behind, blamed)
    if (length(behind)) {
      .finding(behind, "check", sprintf("%s's rain comes after the river rises at %s.", behind, n))
    }
  }))
  list(table = table, findings = findings, left_out = left, blocks = list(
    reach.utils::report_heading("Which gauge the river answers to", 4L),
    .show(table, "Each gauge's rain against the rises in flow"),
    reach.utils::report_note(
      "The correlation is of hourly rain with the rise in flow, at the lag that suits the gauge",
      "best. The last column counts the 20 highest events in which that gauge matched best. The",
      "nearest gauge need not be the one that matters. A gauge below 0 hours records its rain",
      "after the river has risen, which points at a clock.")))
}
