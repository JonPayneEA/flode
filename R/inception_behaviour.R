# =============================================================================
# Tool: inception_behaviour
# Description: The inception report's water balance, how the catchment behaves, and the answers its
#              first page opens with
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: each river gauge's flow, the rain and evaporation on its catchment, and its area
# Outputs: tables, findings and report blocks
# Dependencies: reach.forcing, reach.hydro, reach.utils, reach.viz, ggplot2, stats
# =============================================================================

.first_of <- function(...) Find(Negate(is.null), list(...))

# The area that drains to a river gauge, km2, and where the figure comes from. An only gauge takes the
# area in its descriptors before the whole catchment's boundary, which may run on past it.
.area_of <- function(g, boundary, only) {
  if (!is.null(g$boundary)) return(list(km2 = attr(g$boundary, "area_km2"), from = "its boundary"))
  about <- if (!is.null(g$descriptors_file)) {
    tryCatch(.inception_descriptors(g$descriptors_file), error = function(e) NULL)
  }
  if ("AREA" %in% names(about)) return(list(km2 = about[["AREA"]], from = "its descriptors"))
  if (only && !is.null(boundary)) {
    return(list(km2 = attr(boundary, "area_km2"), from = "the catchment's boundary"))
  }
  NULL
}

# Mean flow by the hour, at the hours in `time`.
.hourly_flow <- function(data, time) {
  d <- data[is.finite(data$value), ]
  mean_flow <- tapply(d$value, as.numeric(d$time) %/% 3600, mean)
  as.numeric(mean_flow[as.character(as.numeric(time) %/% 3600)])
}

# Flow and rain with nothing missing, to look for responses in. A missing flow read as zero would be a
# fall and a rise that never came, so a gap is a straight line; rain is left out of one over 3 hours,
# as nothing is known of what it did.
.without_gaps <- function(flow, rain) {
  gone <- !is.finite(flow)
  runs <- rle(gone)
  long <- rep(runs$values & runs$lengths > 3L, runs$lengths)
  if (any(gone)) {
    flow <- stats::approx(which(!gone), flow[!gone], seq_along(flow), rule = 2)$y
  }
  rain[long | !is.finite(rain)] <- 0
  list(flow = flow, rain = rain)
}

# A river gauge's flow, rain and evaporation by the hour, or `why` there are none. `own` is FALSE
# where the rain is the whole catchment's and not that of the gauge.
.behaviour_record <- function(g, own_rain, catchment, evaporation, step, only) {
  if (is.null(g$flow$data)) return(list(why = "no flow"))
  rain <- .first_of(own_rain[[g$name]], catchment)
  if (is.null(rain)) return(list(why = "no rain"))
  if (step > 3600) return(list(why = "the rain is at a step over an hour"))
  every <- stats::median(diff(as.numeric(g$flow$data$time)))
  if (!is.finite(every) || every > 3600) return(list(why = "the flow is at a step over an hour"))
  hourly <- .hourly_rain(cbind(rain$rain_mm), rain$time, step)
  flow <- .hourly_flow(g$flow$data, hourly$time)
  if (sum(is.finite(flow)) < 24 * 30) return(list(why = "under 30 days of flow"))
  pet <- .first_of(evaporation[[g$name]], evaporation[["Whole catchment"]])
  if (!is.null(pet)) {
    sums <- rowsum(pet$evaporation_mm, as.numeric(pet$time) %/% 3600)
    pet <- sums[match(as.numeric(hourly$time) %/% 3600, as.numeric(rownames(sums))), 1L]
  }
  list(time = hourly$time, flow = flow, rain = hourly$rain[, 1L], pet = unname(pet),
       own = only || !is.null(own_rain[[g$name]]))
}

# The events, with those that the gaps spoil left out, and the baseflow line under the whole record.
.behaviour_events <- function(r, area = NULL) {
  whole <- .without_gaps(r$flow, r$rain)
  longest <- 150
  # Its warning that the search was too short is answered by `slow`.
  events <- suppressWarnings(reach.forcing::find_events(
    whole$rain, whole$flow, r$time, max_response_h = longest, area_km2 = area))
  ok <- is.finite(r$flow)
  bfi <- sum(attr(events, "baseflow")[ok]) / sum(r$flow[ok])
  lost <- vapply(seq_len(nrow(events)), function(k) {
    mean(!ok[events$flow_start[k]:events$flow_end[k]])
  }, numeric(1))
  list(events = events[lost <= 0.1, ], bfi = bfi,
       response_h = attr(events, "response")$response_h,
       slow = attr(events, "response")$response_h >= longest)
}

# Winter recessions, as evaporation steepens the summer ones, where they settle the slope to within 1;
# or else all of them, if those settle it to within 2.
.behaviour_recession <- function(r, response_h) {
  one <- function(months) {
    tryCatch(reach.hydro::recession_analysis(
      r$flow, r$rain, dt = 1, time = r$time, dry_h = max(24, 3 * response_h), months = months,
      boot = 100L), error = function(e) NULL)
  }
  settled <- function(fit, within) isTRUE(is.finite(fit$slope) && diff(fit$ci) <= within)
  winter <- one(c(10:12, 1:3))
  if (settled(winter, 1)) return(list(fit = winter, season = "October to March"))
  all <- one(NULL)
  if (settled(all, 2)) return(list(fit = all, season = "all year"))
  list(why = "too few dry spells, or too scattered, to say how the flow falls")
}

# Mean flow by the day from 09:00 GMT. A day needs 22 hours.
.daily_flow <- function(r) {
  day <- (as.numeric(r$time) - 9 * 3600) %/% 86400
  full <- tapply(is.finite(r$flow), day, sum) >= 22
  as.numeric(tapply(r$flow, day, mean, na.rm = TRUE)[full])
}

# How one river gauge's catchment behaves: a row of figures, and what the charts need.
.behaviour_of <- function(g, r, area = NULL) {
  found <- tryCatch(.behaviour_events(r, area), error = function(e) conditionMessage(e))
  if (is.character(found)) return(list(why = found))
  if (found$slow) {
    return(list(why = "the flow does not answer the rain within 150 hours, so no response was found"))
  }
  curve <- reach.hydro::flow_duration_curve(.daily_flow(r), n_bins = 101L)
  at <- function(p) curve$flow[match(p, round(100 * curve$exceedance_prob))]
  recession <- .behaviour_recession(r, found$response_h)
  fit <- recession$fit
  # The line fitted is rate = exp(intercept) Q^slope, m3/s an hour.
  fall <- if (is.null(fit)) NA_real_ else {
    100 * 24 * exp(fit$intercept) * at(50)^(fit$slope - 1)
  }
  about <- if (!is.null(g$descriptors_file)) {
    tryCatch(.inception_descriptors(g$descriptors_file), error = function(e) NULL)
  }
  host <- c("BFIHOST19", "BFIHOST")
  host <- host[host %in% names(about)][1L]
  table <- data.frame(
    station = g$name, response_hours = found$response_h, baseflow_share = round(found$bfi, 2),
    descriptor_share = if (is.na(host)) NA_real_ else about[[host]],
    events = nrow(found$events), Q95_cms = at(95), Q50_cms = at(50), Q10_cms = at(10),
    recession_slope = if (is.null(fit)) NA_real_ else fit$slope,
    slope_low = if (is.null(fit)) NA_real_ else fit$ci[1L],
    slope_high = if (is.null(fit)) NA_real_ else fit$ci[2L], fall_a_day_pct = fall)
  list(table = table, curve = curve, recession = recession, host = host, own = r$own,
       events = found$events)
}

.behaviour_stores <- function(fit) {
  fits <- fit$stores$store[fit$stores$within_ci]
  if (length(fits) == 1L) return(sprintf("It fits %s store.", if (fits == "exponential") {
    "an exponential"
  } else {
    paste("a", fits)
  }))
  if (length(fits)) {
    return(sprintf("It fits more than one store (%s), and the record cannot say which.",
                   paste(fits, collapse = ", ")))
  }
  "It fits none of the PDM's stores."
}

.behaviour_blocks <- function(g, b, headed) {
  t <- b$table
  number <- function(x) format(signif(x, 3), trim = TRUE, drop0trailing = TRUE)
  fit <- b$recession$fit
  shown <- data.frame(
    Measure = c("Response time", "Baseflow under the events", if (!is.na(b$host)) b$host,
                "Events found", "Flow passed 95% of the time (Q95)", "Middle flow (Q50)",
                "Flow passed 10% of the time (Q10)",
                if (!is.null(fit)) "Fall in a dry day, at the middle flow"),
    Value = c(paste(number(t$response_hours), if (t$response_hours == 1) "hour" else "hours"),
              sprintf("%.0f%% of the flow", 100 * t$baseflow_share),
              if (!is.na(b$host)) number(t$descriptor_share), t$events,
              paste(number(c(t$Q95_cms, t$Q50_cms, t$Q10_cms)), "m3/s"),
              if (!is.null(fit)) sprintf("%.0f%%", t$fall_a_day_pct)))
  id <- .file_id(g$id)
  c(if (headed) list(reach.utils::report_heading(g$name, 4L)),
    list(reach.utils::report_table(shown, "Worked out from the hourly rain and flow")),
    if (!b$own) {
      list(reach.utils::report_note("The rain is the whole catchment's, as the gauge has no",
                                    "boundary of its own."))
    },
    list(.inception_chart(paste0("flow_duration_", id), function() {
      .duration_chart(b$curve)
    }, paste("How often each daily flow is passed at", g$name), 4)),
    if (!is.null(fit)) {
      list(.inception_chart(paste0("recession_", id), function() {
        ggplot2::autoplot(fit) + ggplot2::labs(title = NULL)
      }, paste0("How fast the flow falls in dry weather at ", g$name, ", ", b$recession$season), 5),
      reach.utils::report_text(sprintf("The slope is %.2f (%.2f to %.2f). %s", fit$slope,
                                       fit$ci[1L], fit$ci[2L], .behaviour_stores(fit))))
    })
}

.duration_chart <- function(curve) {
  curve <- curve[curve$flow > 0, ]
  curve <- data.frame(share = 100 * curve$exceedance_prob, flow = curve$flow)
  share <- flow <- NULL  # columns of `curve`, named for the package check
  ggplot2::ggplot(curve, ggplot2::aes(share, flow)) +
    ggplot2::geom_line(colour = reach.viz::flood_colours()[["observed"]], linewidth = 0.8) +
    ggplot2::scale_y_log10() +
    ggplot2::labs(x = "Share of days the flow is passed (%)", y = "Daily mean flow (m3/s)") +
    reach.viz::theme_flood()
}

.part_behaviour <- function(rivers, records, areas = list()) {
  each <- lapply(seq_along(rivers), function(k) {
    if (!is.null(records[[k]]$why)) return(records[[k]]["why"])
    .behaviour_of(rivers[[k]], records[[k]], if (length(areas)) areas[[k]]$km2)
  })
  names <- vapply(rivers, `[[`, "", "name")
  why <- lapply(each, `[[`, "why")
  bad <- !vapply(why, is.null, logical(1))
  left <- c(
    if (any(bad)) stats::setNames(unlist(why[bad]), paste(names[bad], "behaviour")),
    unlist(lapply(which(!bad), function(k) {
      if (!is.null(each[[k]]$recession$why)) {
        stats::setNames(each[[k]]$recession$why, paste(names[k], "recessions"))
      }
    })))
  if (all(bad)) return(list(left_out = left, each = each))
  blocks <- unlist(lapply(which(!bad), function(k) {
    .behaviour_blocks(rivers[[k]], each[[k]], length(rivers) > 1L)
  }), recursive = FALSE)
  list(each = each, table = do.call(rbind, lapply(each[!bad], `[[`, "table")), left_out = left, blocks = c(
    list(.h3("How the catchment behaves")), blocks,
    list(reach.utils::report_note(
           "The response time is the lag from the middle of the rain to the middle of the flow it",
           "makes. The baseflow share is the flow under a line joining the ends of the events. It",
           "is close to a baseflow index but not the same, so set it beside the descriptors' with",
           "that in mind. Do not choose a groundwater store from the slope alone: recharge between",
           "storms flattens it."),
         .prompt("Say how the catchment responds, and what that means for the model."))))
}

# What a balance found, for the front page: a gap, years apart and a lasting change. A year is not
# named for a gap that the whole record has, nor for a share of rain running off that its own rain and
# evaporation explain: a wet year sheds more.
.balance_findings <- function(name, diagnosis, balance, adjusted = TRUE) {
  gap <- diagnosis$gap
  open <- gap$kind %in% c("deficit", "excess")
  suspects <- diagnosis$suspects
  suspects <- suspects$suspect[suspects$verdict %in% c("likely", "possible")]
  untested <- open && !"rating" %in% suspects && is.na(diagnosis$flood_summary$above_top_excess)
  years <- .years_apart(diagnosis, balance)
  if (open) years <- years[years$flags == "runoff ratio apart from other years", ]
  text <- c(
    if (open) {
      paste0(sprintf("%s: %.0f mm a year %s flow than its rain and evaporation allow.", name,
                     gap$gap_mm, if (gap$kind == "deficit") "less" else "more"),
             if (length(suspects)) sprintf(" Look at: %s.", paste(suspects, collapse = "; ")),
             if (untested) " The rating could not be tested.",
             if (!adjusted) paste(" The rain is not adjusted for SAAR, so gauges wetter or drier than",
                                  "the catchment could do this too."))
    },
    vapply(unique(years$flags), function(f) {
      which <- years$period[years$flags == f]
      sprintf("%s: %s %s %s.", name, .and(which, "water year"),
              if (length(which) == 1L) "has" else "have", .year_flags(f))
    }, ""),
    if (!is.null(balance$change$message)) {
      sprintf("%s: %.0f%% of the rain ran off up to %s and %.0f%% after it.", name,
              100 * balance$change$before, balance$change$after_year, 100 * balance$change$after)
    })
  if (length(text)) .finding(name, "check", unname(text))
}

# "A, B and C", with "water year" or "water years" before it if asked for.
.and <- function(x, what = NULL) {
  many <- length(x) > 1L
  if (many) x <- paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  if (is.null(what)) x else paste0(what, if (many) "s", " ", x)
}

.years_apart <- function(diagnosis, balance) {
  y <- balance$years
  apart <- "runoff ratio apart from other years"
  range <- diagnosis$years[match(y$period, diagnosis$years$period), ]
  usual <- stats::median(y$runoff_ratio[y$flags != "incomplete"])
  own <- ifelse(y$runoff_ratio > usual, y$flow_mm <= range$flow_high_mm,
                y$flow_mm >= range$flow_low_mm)
  y$flags <- ifelse(own, gsub(paste0("(; )?", apart), "", y$flags), y$flags)
  y[!y$flags %in% c("", "incomplete"), ]
}

.year_flags <- function(flags) {
  words <- c("flow above rain" = "more flow than rain",
             "loss above potential evaporation" = "more loss than could evaporate",
             "runoff ratio apart from other years" = "a share of rain running off unlike the other years'")
  for (w in names(words)) flags <- sub(w, words[[w]], flags, fixed = TRUE)
  gsub("; ", " and ", flags, fixed = TRUE)
}

# Whether the rain on each river gauge's catchment is adjusted for SAAR.
.rain_adjusted <- function(rivers, weights, own) {
  lapply(rivers, function(g) {
    mine <- own[own$station %in% g$name, ]
    if (NROW(mine)) any(mine$factor != 1) else !is.null(weights) && length(weights@factors) > 0L
  })
}

# One river gauge's water balance, or `why` there is none. `others` are more ways of averaging the
# rain, to say how far it could be out; `top_flow` is the highest flow gauged.
.balance_of <- function(g, r, area, others = list(), top_flow = NULL,
                        adjusted = TRUE) {
  if (!is.null(r$why)) return(r["why"])
  if (!r$own) return(list(why = "no boundary_file of its own, so no rain of its own"))
  if (is.null(r$pet)) return(list(why = "no evaporation_file"))
  if (is.null(area)) return(list(why = "no area: it needs a boundary_file or descriptors with AREA"))
  tryCatch({
    events <- .behaviour_events(r, area$km2)$events
    balance <- reach.forcing::water_balance(
      data.frame(time = r$time, rain = r$rain, pet = r$pet), r$flow, area$km2)
    diagnosis <- reach.forcing::balance_diagnosis(
      r$time, r$flow, c(list(gauges = r$rain), others), r$pet, area$km2, events,
      top_flow = top_flow)
    list(balance = balance, diagnosis = diagnosis, area = area,
         findings = .balance_findings(g$name, diagnosis, balance, adjusted))
  }, error = function(e) list(why = conditionMessage(e)))
}

.balance_blocks <- function(g, b, headed) {
  y <- b$balance$years
  apart <- .years_apart(b$diagnosis, b$balance)
  noted <- ifelse(y$flags == "incomplete", "part year",
                  .year_flags(ifelse(y$period %in% apart$period,
                                     apart$flags[match(y$period, apart$period)], "")))
  gap <- b$diagnosis$gap
  shown <- data.frame(
    water_year = y$period, complete_pct = round(100 * y$complete), rain_mm = round(y$rain_mm),
    flow_mm = round(y$flow_mm), evaporation_mm = round(y$pet_mm),
    run_off_pct = round(100 * y$runoff_ratio),
    to_note = .capital(noted))
  if (all(shown$to_note == "")) shown$to_note <- NULL
  said <- if (gap$kind == "not assessed") {
    "No water year has 90% of its rain, flow and evaporation, so the balance is not judged."
  } else {
    sprintf(paste("In a mean year %.0f mm of rain gave %.0f mm of flow, with %.0f mm that could",
                  "evaporate. For that much rain and evaporation, flow of %.0f to %.0f mm is to be",
                  "expected. %s"),
            gap$rain_mm, gap$flow_mm, gap$pet_mm, gap$flow_range_low_mm, gap$flow_range_high_mm,
            switch(gap$kind, closes = "The balance closes.",
                   deficit = sprintf("There is %.0f mm too little.", gap$gap_mm),
                   excess = sprintf("There is %.0f mm too much.", gap$gap_mm)))
  }
  suspects <- b$diagnosis$suspects
  suspects <- suspects[suspects$verdict %in% c("likely", "possible"), ]
  suspects[] <- lapply(suspects, .capital)
  c(if (headed) list(reach.utils::report_heading(g$name, 4L)),
    list(reach.utils::report_text(said),
         .show(shown, sprintf("The water balance over %s km2, from %s",
                              format(round(b$area$km2, 1), nsmall = 1), b$area$from))),
    if (nrow(suspects)) list(.show(suspects, "What could be behind it")),
    if (any(y$flags != "incomplete")) {
      list(.inception_chart(paste0("water_balance_", .file_id(g$id)), function() {
        ggplot2::autoplot(b$balance, "budyko") + ggplot2::labs(title = NULL)
      }, paste("Each water year at", g$name, "against what is possible"), 5))
    })
}

.part_balance <- function(rivers, records, areas, others, ratings, adjusted) {
  each <- lapply(seq_along(rivers), function(k) {
    .balance_of(rivers[[k]], records[[k]], areas[[k]], others[[rivers[[k]]$name]],
                ratings[[k]]$top_flow, adjusted[[k]])
  })
  names <- vapply(rivers, `[[`, "", "name")
  why <- lapply(each, `[[`, "why")
  bad <- !vapply(why, is.null, logical(1))
  left <- if (any(bad)) stats::setNames(unlist(why[bad]), paste(names[bad], "water balance"))
  names(each) <- names
  if (all(bad)) return(list(left_out = left, each = each))
  table <- do.call(rbind, lapply(names[!bad], function(n) {
    y <- each[[n]]$balance$years
    data.frame(station = n, water_year = y$period, complete_pct = 100 * y$complete,
               rain_mm = y$rain_mm, flow_mm = y$flow_mm, evaporation_mm = y$pet_mm,
               run_off_pct = 100 * y$runoff_ratio, flags = y$flags)
  }))
  blocks <- unlist(lapply(which(!bad), function(k) {
    .balance_blocks(rivers[[k]], each[[k]], length(rivers) > 1L)
  }), recursive = FALSE)
  list(each = each, table = table, left_out = left,
       findings = do.call(rbind, lapply(unname(each), `[[`, "findings")),
       blocks = c(list(.h3("Water balance")), blocks, list(
         reach.utils::report_note(
           "Only the hours with rain, flow and evaporation all recorded count. The balance is no",
           "better than the area. The range expected is Fu's curve for a broad band of catchments.",
           "Chalk that loses water underground looks like a fault here, and an abstraction of a",
           "tenth of the flow does not show."),
         .prompt("Say whether the balance can be trusted, and which record you doubt if not."))))
}

# The rain on each river gauge's catchment with each rain gauge in turn left out. How far the averages
# lie apart is how far out the rain could be: one series alone would never be a suspect.
.rain_without_each <- function(rivers, records, rain, weights, own) {
  if (is.null(rain$rain) || ncol(rain$rain) < 2L) return(list())
  hourly <- .hourly_rain(rain$rain, rain$time, rain$step)$rain
  got <- lapply(seq_along(rivers), function(k) {
    if (!is.null(records[[k]]$why) || !records[[k]]$own) return(NULL)
    mine <- own[own$station %in% rivers[[k]]$name, ]
    if (NROW(mine)) {
      w <- stats::setNames(mine$weight, mine$gauge)
      factors <- stats::setNames(mine$factor, mine$gauge)
    } else if (is.null(weights)) {
      w <- stats::setNames(rep(1, ncol(hourly)), colnames(hourly))
      factors <- NULL
    } else {
      w <- stats::setNames(as.numeric(weights), names(weights))
      factors <- if (length(weights@factors)) {
        stats::setNames(as.numeric(weights@factors), names(weights))
      }
    }
    used <- names(w)[w > 0]
    if (length(used) < 2L) return(NULL)
    out <- lapply(used, function(g) {
      keep <- setdiff(used, g)
      reach.forcing::areal_rainfall(hourly, w[keep], factors = factors[keep])
    })
    stats::setNames(out, paste("without", used))
  })
  stats::setNames(got, vapply(rivers, `[[`, "", "name"))
}

# The five questions a PDM starts from, answered for each river gauge.
.answers_table <- function(rivers, profiles, ratings, balance, behaviour, floods = NULL) {
  do.call(rbind, lapply(seq_along(rivers), function(k) {
    g <- rivers[[k]]
    gap <- balance$each[[g$name]]$diagnosis$gap
    b <- behaviour$table[behaviour$table$station %in% g$name, ]
    none <- function(what) {
      why <- c(balance$left_out, behaviour$left_out)[paste(g$name, what)]
      paste0("Not known: ", why, ".")
    }
    known <- NROW(b) > 0L
    fit <- floods$each[[g$name]]$floods$use
    crossed <- profiles[[k]]$crossings
    highest <- g$level$data$value
    highest <- if (any(is.finite(highest))) max(highest, na.rm = TRUE)
    top <- ratings[[k]]$top_stage
    data.frame(gauge = g$name, question = c(
      "Do rain, flow and evaporation agree?", "How fast does it respond?",
      "How much of the flow is baseflow?", "How many floods are there?",
      "How far up is the rating gauged?"), answer = c(
        if (is.null(gap)) none("water balance") else switch(
          gap$kind, "not assessed" = "Not judged: no water year is full enough.",
          closes = sprintf("Yes: %.0f mm of flow from %.0f mm of rain a year.", gap$flow_mm,
                           gap$rain_mm),
          deficit = sprintf("No: %.0f mm a year too little flow.", gap$gap_mm),
          excess = sprintf("No: %.0f mm a year too much flow.", gap$gap_mm)),
        if (known) sprintf("In %g %s.", b$response_hours,
                           if (b$response_hours == 1) "hour" else "hours") else none("behaviour"),
        if (known) sprintf("About %.0f%%.", 100 * b$baseflow_share) else none("behaviour"),
        paste0(if (known) {
          paste0(sprintf("%d", b$events),
                 if (!is.null(fit)) sprintf(" found, and %d fit to calibrate on", sum(fit)))
        } else {
          "Not found"
        }, if (NROW(crossed)) {
          paste0("; ", paste0(crossed$name, " passed ", crossed$crossings,
                              ifelse(crossed$crossings == 1, " time", " times"), collapse = ", "))
        } else {
          "; no thresholds given"
        }, "."),
        if (is.null(top)) {
          "Not known: no spot gaugings."
        } else if (is.null(highest)) {
          sprintf("To %.3g m.", top)
        } else {
          sprintf("To %.3g m. The level has reached %.3g m.", top, highest)
        }))
  }))
}

# Can a PDM be built here? What the findings come to, in a few sentences.
.verdict <- function(records, balance, rivers) {
  if (is.null(records)) return(NULL)
  fix <- records$record[records$level == "fix"]
  look <- records$record[records$level == "check"]
  flow <- any(vapply(rivers, function(g) !is.null(g$flow$data), logical(1)))
  rained <- any(records$kind == "Rain gauge" & !records$level %in% c("gone", "out"))
  open <- names(Filter(function(b) isTRUE(b$diagnosis$gap$kind %in% c("deficit", "excess")),
                       balance$each))
  if (!flow || !rained) {
    return(sprintf("Not from these data: there is no %s to calibrate a PDM with.",
                   .and(c("flow"[!flow], "rain"[!rained]))))
  }
  out <- c(
    if (length(fix)) sprintf("Not yet. Put %s right first.", .and(fix)),
    if (length(open)) sprintf("%s balance does not close at %s, so find out why before calibrating.",
                              if (length(fix)) "The water" else "Not yet. The water", .and(open)),
    if (!length(fix) && !length(open)) "Nothing found here would stop a PDM.",
    if (length(setdiff(look, open))) {
      sprintf("Look into %s before relying on %s.", .and(setdiff(look, open)),
              if (length(setdiff(look, open)) == 1L) "it" else "them")
    })
  paste(out, collapse = " ")
}

.section_answers <- function(answers, verdict) {
  if (is.null(answers) || is.null(verdict)) return(NULL)
  names(answers) <- c("Gauge", "Question", "Answer")
  if (length(unique(answers$Gauge)) == 1L) answers$Gauge <- NULL
  lapply(list(.h3("Can it be modelled?"), reach.utils::report_text(verdict),
              reach.utils::report_table(answers, "What a PDM starts from")), reach.utils::in_summary)
}
