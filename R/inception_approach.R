# =============================================================================
# Tool: inception_approach
# Description: Drafts the inception report's proposed approach for each river gauge: the rain, the
#              years and floods to calibrate and check on, and what the PDM's stores should do
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: the river gauges, their rain and evaporation, and what the other sections found
# Outputs: a table of the draft, its years, and the settings and series run_catchment() needs
# Dependencies: reach.hydro (the years), reach.utils
# =============================================================================

# A series by steps of `step` seconds from `start` to `end`. A depth is added up, and is missing
# where any of it is; a flow is averaged over the readings there are.
.to_step <- function(time, value, every, start, end, step, depth) {
  at <- seq(as.numeric(start), as.numeric(end) - 1, by = step)
  into <- as.numeric(time) %/% step
  ok <- is.finite(value)
  total <- rowsum(value[ok], into[ok])
  count <- rowsum(rep(1, sum(ok)), into[ok])
  row <- match(at %/% step, as.numeric(rownames(total)))
  out <- total[row, 1L]
  n <- count[row, 1L]
  out <- if (depth) ifelse(n >= round(step / every), out, NA_real_) else out / n
  data.frame(time = as.POSIXct(at, origin = "1970-01-01", tz = "UTC"), value = unname(out))
}

# The series run_catchment() would start from, all on one step: 15 minutes if the flow and the rain
# both are, or else an hour. They start and end with the rain, as a PDM cannot run without it.
# `rain` has inception.yml's decisions in it. `why` says why there are none.
.approach_series <- function(g, rain, catchment, evaporation, quality, period) {
  if (is.null(g$flow$data)) return(list(why = "no flow"))
  if (is.null(rain$rain) || is.null(catchment)) return(list(why = "no rain"))
  finest <- max(g$flow$step, rain$step)
  if (finest > 3600) return(list(why = "the rain is at a step over an hour"))
  step <- if (finest <= 900) 900 else 3600
  on <- function(time, value, every, depth) {
    .to_step(time, value, every, period$start, period$end, step, depth)
  }
  flow <- on(g$flow$data$time, g$flow$data$value, g$flow$step, FALSE)
  if (!is.null(quality)) {
    worst <- tapply(quality$flag, as.numeric(quality$time) %/% step, function(x) {
      if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE)
    })
    code <- .quality_flags[as.integer(worst[as.character(as.numeric(flow$time) %/% step)])]
    flow$quality <- ifelse(is.finite(flow$value), code, "Missing")
  }
  gauges <- lapply(stats::setNames(nm = colnames(rain$rain)), function(n) {
    on(rain$time, rain$rain[, n], rain$step, TRUE)
  })
  over <- on(catchment$time, catchment$rain_mm, rain$step, TRUE)
  wet <- which(is.finite(over$value))
  if (!length(wet)) return(list(why = "no rain"))
  keep <- seq(wet[1L], wet[length(wet)])
  cut <- function(d) `rownames<-`(d[keep, ], NULL)
  list(step = step, flow = cut(flow), catchment = cut(over), gauges = lapply(gauges, cut),
       pet = if (!is.null(evaporation)) {
         cut(on(evaporation$time, evaporation$evaporation_mm, 900, TRUE))
       },
       no_rain_hours = sum(!is.finite(over$value[keep])) * step / 3600)
}

# Water years as people say them: 2011/12 to 2012/13, 2014/15.
.years_said <- function(labels, first) {
  run <- cumsum(c(1L, diff(first) != 1L))
  .and(vapply(unname(split(labels, run)), function(l) {
    if (length(l) == 1L) l else paste(l[1L], "to", l[length(l)])
  }, ""))
}

# The years to calibrate and check on, in words: whole water years, or dates for a short record.
.windows_said <- function(plan, role) {
  if (plan$whole_years) {
    y <- plan$years[plan$years$role == role, ]
    if (!nrow(y)) return("None")
    return(.years_said(y$water_year, as.integer(substr(y$water_year, 1L, 4L))))
  }
  .and(vapply(plan[[role]], function(p) {
    d <- as.Date(p)
    paste(.day_said(d[1L]), "to", .day_said(d[2L]))
  }, ""))
}

# One gauge's draft: rows of what to do and why. `weights` has a name and a share for each rain gauge.
.approach_rows <- function(g, plan, floods, weights, decisions, behaviour, pet, first, top_flow,
                           no_rain_hours = 0, equal = FALSE, gap = NULL) {
  row <- function(item, draft, because = "") {
    data.frame(item = item, draft = draft, because = because)
  }
  used <- weights[weights > 0]
  used <- sort(used, decreasing = TRUE)
  made <- decisions[decisions$gauge %in% names(weights) | decisions$decision == "Left out", ]
  t <- behaviour$table
  fit <- behaviour$recession$fit
  stores <- if (!is.null(fit)) fit$stores$store[fit$stores$within_ci]
  in_role <- function(role) sum(plan$blocks$floods[plan$blocks$role == role])
  aside <- if (!is.null(floods)) sum(!floods$use) else 0L
  rbind(
    if (length(first)) row("First", paste("Put", .and(first), "right"),
                           "Its fault would be calibrated into the model"),
    if (isTRUE(gap$kind %in% c("deficit", "excess"))) {
      row("First", "Find out why the water balance does not close",
          sprintf("There is %.0f mm a year too %s flow", gap$gap_mm,
                  if (gap$kind == "excess") "much" else "little"))
    },
    row("Rain", .capital(.and(sprintf("%s %s", names(used), .share_said(used)))),
        if (NROW(made)) {
          paste0(paste0(made$gauge, ": ", .lower(made$decision), " (", made$reason, ")",
                        collapse = ". "), ".")
        } else if (equal) {
          "Averaged equally, as there are no weights"
        } else {
          "Their Thiessen weights"
        }),
    if (no_rain_hours > 0) {
      row("Rain to fill", paste(signif(no_rain_hours, 3), "hours with no gauge working"),
          "A PDM cannot run through a gap in its rain")
    },
    row("Evaporation", if (pet) "HYRAD's" else "None given",
        if (pet) "Spread evenly over each step" else "PDM needs it: give an evaporation_file"),
    if (!is.null(plan)) {
      rbind(
        if (plan$whole_years) {
          row("Warm up on", .windows_said(plan, "warm-up"), "Run, but not scored")
        },
        row("Calibrate on", .windows_said(plan, "calibration"),
            if (!is.null(floods)) sprintf("%d floods fit to use", in_role("calibration")) else ""),
        row("Check on", .windows_said(plan, "validation"),
            if (!is.null(floods)) sprintf("%d floods fit to use", in_role("validation")) else ""))
    },
    if (aside > 0L) {
      row("Floods to set aside", as.character(aside), "The Floods section says why")
    },
    if (!is.null(t)) {
      rbind(
        row("Surface store", sprintf("Should answer rain in about %s %s", signif(t$response_hours, 2),
                                     if (t$response_hours == 1) "hour" else "hours"),
            "The response time found"),
        row("Groundwater store", if (length(stores) %in% 1:2) {
          paste0("Try ", paste(stores, collapse = " or "))
        } else {
          "Not settled by the record"
        }, sprintf("%s. Baseflow is %.0f%% of the flow", if (length(stores) > 2L) {
          paste("The recessions fit", length(stores), "kinds of store")
        } else if (length(stores)) {
          "The recessions fit it"
        } else if (is.null(fit)) {
          "Too few dry spells"
        } else {
          "The recessions fit none of the PDM's stores"
        }, 100 * t$baseflow_share)))
    },
    if (!is.null(top_flow)) {
      row("Trust the rating to", paste(signif(top_flow, 3), "m3/s"), "The highest gauging")
    })
}

.share_said <- function(x) ifelse(x < 0.01, "under 1%", sprintf("%.0f%%", 100 * x))

# Every river gauge's draft. `weights` is a list by gauge of named shares, NULL for equal ones.
.part_approach <- function(rivers, rain, rain_on, weights, evaporation, areas, behaviour, floods,
                           balance, quality, ratings, records, period, s) {
  names <- vapply(rivers, `[[`, "", "name")
  each <- lapply(seq_along(rivers), function(k) {
    g <- rivers[[k]]
    left <- function(why) list(left_out = stats::setNames(why, paste(g$name, "draft approach")))
    pet <- .first_of(evaporation[[g$name]], evaporation[["Whole catchment"]])
    series <- tryCatch(.approach_series(g, rain, rain_on[[k]], pet, quality[[k]]$flow, period),
                       error = function(e) list(why = conditionMessage(e)))
    if (!is.null(series$why)) return(left(series$why))
    area <- areas[[k]]$km2
    if (is.null(area)) return(left("no area: give a boundary_file or descriptors_file"))
    all <- floods$each[[g$name]]$floods
    fit <- if (!is.null(all)) {
      data.frame(peak_time = all$peak_time, peak_flow = all$peak_cms)[all$use, ]
    }
    plan <- tryCatch(
      reach.hydro::plan_windows(series$flow$time, series$flow$value, series$catchment$value, area, fit),
      error = function(e) conditionMessage(e))
    why <- if (is.character(plan)) plan
    if (is.character(plan)) plan <- NULL
    share <- weights[[k]]
    if (is.null(share)) {
      share <- stats::setNames(rep(1 / ncol(rain$rain), ncol(rain$rain)), colnames(rain$rain))
    }
    first <- records$record[records$level == "fix" & records$record %in% c(g$name, names(share)[share > 0])]
    top <- ratings[[k]]$top_flow
    rows <- .approach_rows(g, plan, all, share, rain$decisions, behaviour$each[[k]], !is.null(pet),
                           first, top, series$no_rain_hours, is.null(weights[[k]]),
                           balance$each[[g$name]]$diagnosis$gap)
    c(list(name = g$name, table = cbind(station = g$name, rows),
           windows = if (!is.null(plan)) cbind(station = g$name, plan$blocks),
           hand_over = list(gauge = g, series = series, plan = plan, area_km2 = area,
                            share = share, rain_gauges = rain$gauges, top_flow = top,
                            first = rows$draft[rows$item == "First"],
                            boundary_file = .first_of(g$boundary_file,
                                                      if (length(rivers) == 1L) s$boundary_file),
                            ratings_file = s$ratings_file),
           blocks = .approach_blocks(g, rows, plan, length(rivers) > 1L)),
      if (!is.null(why)) list(left_out = stats::setNames(why, paste(g$name, "years to calibrate on"))))
  })
  list(table = .bind(each, "table"), windows = .bind(each, "windows"),
       hand_over = Filter(Negate(is.null), stats::setNames(lapply(each, `[[`, "hand_over"), names)),
       left_out = unlist(lapply(each, `[[`, "left_out")), blocks = .blocks_of(each))
}

.approach_blocks <- function(g, rows, plan, headed) {
  if (all(rows$because == "")) rows$because <- NULL
  c(if (headed) list(reach.utils::report_heading(g$name, 4L)),
    list(.show(rows, "A draft, from what the data show")),
    if (length(plan$warnings)) {
      list(reach.utils::report_text("Of the years:"), reach.utils::report_list(plan$warnings))
    },
    list(reach.utils::report_note(
      "The draft takes no account of a gauge that was moved, a new rating or works on the river: put",
      "a boundary between the years at one. use_inception() gives these settings to run_catchment().")))
}
