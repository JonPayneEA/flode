# ============================================================ #
# Tool:         inception_quality
# Description:  Which readings are doubted, by the EA or by the checks, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-30
# Tier:         1
# Inputs:       Each gauge's readings and their quality codes
# Outputs:      Report blocks, tables and findings
# Dependencies: reach.io, reach.forcing, reach.viz, reach.utils, data.table
# ============================================================ #

# What each of reach.io's checks marks, by its code.
.quality_words <- list(
  flow = c("1" = "Below zero", "2" = "Ten-fold rise in one step", "3" = "Spike",
           "4" = "Drop that comes back", "5" = "Up and down from step to step",
           "6" = "Stuck on one low value", "7" = "Stuck on one high value",
           "8" = "Ten-fold spike", "9" = "Drop to a stuck value"),
  level = c("1" = "Outside its range", "2" = "Spike", "3" = "Change of over %s",
            "4" = "Stuck on one value for %s", "5" = "Step up or down"),
  rainfall = c("1" = "Below zero", "2" = "Over 60 mm in 15 minutes", "3" = "Over 350 mm in a day",
               "5" = "A burst with no rain either side"))

# reach.io's limits for level go by the step, so the words for them do too.
.quality_word <- function(record, code, step) {
  word <- .quality_words[[record]][[as.character(code)]]
  if (!grepl("%s", word, fixed = TRUE)) return(word)
  limits <- list("3" = c("1 m in one step", "2 m in one step", "5 m in one step"),
                 "4" = c("a day", "two days", "ten days"))
  sprintf(word, limits[[as.character(code)]][if (step < 2700) 1L else if (step < 43200) 2L else 3L])
}

.quality_flags <- c("Good", "Estimated", "Suspect", "Rejected")

# Each reading's flag: 1 good, 2 estimated, 3 suspect, 4 rejected, NA none. It is the worse of the
# EA's and reach.io's, whose checks have limits for steps up to a day.
.quality_of <- function(data, step, parameter) {
  quality <- if (is.null(data$quality)) rep(NA_character_, nrow(data)) else data$quality
  theirs <- match(quality, .quality_flags)
  theirs[is.na(theirs)] <- 1L
  out <- data.frame(time = data$time, value = data$value, flag = theirs, code = 0L)
  out$flag[!is.finite(out$value)] <- NA
  coded <- any(!is.na(quality))
  if (step > 86400) return(structure(out, coded = coded, checked = FALSE, step = step))
  type <- c(flow = "Q", level = "H", rainfall = "P")[[parameter]]
  # Its warnings are of gaps, which the report has already told, and that its limits may change.
  got <- as.data.frame(suppressWarnings(suppressMessages(reach.io::promote_to_silver(
    data.table::data.table(timestamp = data$time, value = data$value, supplier_flag = quality,
                           dataset_id = "inception", site_id = "inception", data_type = type),
    tempdir(), write_output = FALSE))))
  at <- match(as.numeric(out$time), as.numeric(got$timestamp))
  code <- got[[c(Q = "qc_y_code", H = "qc_h_code", P = "qc_p_code")[[type]]]][at]
  out$code <- ifelse(is.na(code), 0L, as.integer(code))
  own <- got$qc_flag[at]
  out$flag <- ifelse(is.na(own), out$flag, pmax(out$flag, own))
  structure(out, coded = coded, checked = TRUE, step = step)
}

# The spells that the checks marked: a row for each kind.
.quality_spells <- function(q, record) {
  if (!any(q$code > 0L)) return(NULL)
  runs <- rle(q$code)
  kinds <- sort(unique(q$code[q$code > 0L]))
  day <- function(t) format(t, "%Y-%m-%d", tz = "UTC")
  do.call(rbind, lapply(kinds, function(k) {
    at <- q$time[q$code == k]
    data.frame(record = record, found = .quality_word(record, k, attr(q, "step")),
               spells = sum(runs$values == k), readings = length(at), first = day(min(at)),
               last = day(max(at)))
  }))
}

# A river gauge's flow and level: what the checks marked, and where the doubted flows fall.
.part_quality <- function(g) {
  records <- names(.record_units)
  read <- records[vapply(records, function(p) !is.null(g[[p]]$data), logical(1))]
  if (!length(read)) return(NULL)
  q <- lapply(stats::setNames(read, read), function(p) {
    tryCatch(.quality_of(g[[p]]$data, g[[p]]$step, p), error = function(e) conditionMessage(e))
  })
  failed <- vapply(q, is.character, logical(1))
  left <- c(
    if (any(failed)) stats::setNames(unlist(q[failed]), paste(g$name, names(q)[failed], "checks")),
    unlist(lapply(names(q)[!failed], function(p) {
      if (!attr(q[[p]], "checked")) {
        stats::setNames("the spike and drop checks need readings at least daily",
                        paste(g$name, p, "checks"))
      }
    })))
  q <- q[!failed]
  if (!length(q)) return(list(left_out = left))
  spells <- do.call(rbind, lapply(names(q), function(p) .quality_spells(q[[p]], p)))
  bands <- if (!is.null(q$flow)) {
    tryCatch(.quality_bands(q$flow), error = function(e) conditionMessage(e))
  }
  if (is.character(bands)) {
    left <- c(left, stats::setNames(bands, paste(g$name, "doubtful flows by size")))
    bands <- NULL
  }
  share <- vapply(q, function(x) mean(x$flag[!is.na(x$flag)] > 1L), numeric(1))
  list(flow = q$flow, spells = if (!is.null(spells)) cbind(station = g$name, spells),
       bands = if (!is.null(bands)) cbind(station = g$name, bands$by_band[1:5]),
       findings = .quality_findings(g$name, bands, spells), left_out = left,
       blocks = .quality_blocks(g, q, spells, bands, share))
}

.quality_bands <- function(q) {
  flag <- ifelse(is.na(q$flag), "Missing", ifelse(q$flag > 1L, "Suspect", "Good"))
  got <- reach.forcing::flow_quality(q$time, q$value, flag)
  if (!is.null(got$by_band)) got
}

# Every gauge's findings, less the share of the highest flows that are doubted where the floods have
# already said how many of the largest rest on them.
.quality_once <- function(quality, floods) {
  all <- .bind(quality, "findings")
  all[!(all$gauge %in% floods$gauge & grepl("of its highest flows are marked", all$text)), ]
}

# Worth stopping for: doubts that gather in the floods or in a year, or that cover a fifth of the
# record; a flow below zero, or stuck at the top. A spike or two is only shown.
.quality_findings <- function(name, bands, spells, most = 0.2) {
  pct <- function(x) sprintf("%.0f%%", 100 * x)
  told <- if (!is.null(bands)) {
    worst <- bands$by_year[which.max(bands$by_year$share), ]
    peaks <- bands$by_band$share[nrow(bands$by_band)]
    switch(bands$verdict,
           "flags gather at the peaks" = sprintf(
             "%s: %s of its highest flows are marked as doubtful, against %s of the record.",
             name, pct(peaks), pct(bands$share)),
           "flags gather in some years" = sprintf(
             "%s: %s of the flow in %s is marked as doubtful, against %s of the record.", name,
             pct(worst$share), worst$water_year, pct(bands$share)),
           if (bands$share >= most) {
             sprintf("%s: %s of its flow is marked as doubtful.", name, pct(bands$share))
           })
  }
  bad <- spells[spells$record == "flow" & spells$found %in% c("Below zero",
                                                              "Stuck on one high value"), ]
  found <- if (NROW(bad)) {
    sprintf("%s: its flow is %s for %d readings, first on %s.", name, tolower(bad$found),
            bad$readings, bad$first)
  }
  if (length(c(told, found))) .finding(name, "check", c(told, found))
}

.quality_blocks <- function(g, q, spells, bands, share) {
  coded <- vapply(q, attr, logical(1), "coded")
  checked <- vapply(q, attr, logical(1), "checked")
  if (!any(coded | checked)) return(NULL)
  daily <- checked & vapply(q, attr, numeric(1), "step") >= 43200
  marked <- share > 0
  said <- if (any(marked)) {
    paste0(.capital(.and(sprintf("%s of the %s", .small_pct(share[marked]), names(q)[marked]))),
           " is marked as doubtful, by ",
           paste(c("the EA"[any(coded)], "the checks"[any(checked)]), collapse = " or "), ".")
  } else {
    "No reading is marked as doubtful."
  }
  c(list(reach.utils::report_text(paste0(said, if (!any(coded)) {
    " The readings came with no quality codes."
  }, if (any(daily)) {
    paste0(" The ", .and(names(q)[daily]), if (sum(daily) > 1L) " are" else " is",
           " daily, which hides most faults that last under a day.")
  }))),
  if (!is.null(spells)) {
    spells$record <- .capital(spells$record)
    list(.show(spells, "What the checks marked"))
  },
  if (!is.null(bands) && bands$share > 0) {
    b <- bands$by_band
    list(.show(data.frame(flows = .capital(b$band), from_cms = signif(b$from_m3s, 3),
                          marked_pct = round(100 * b$share, 1)), "Where the doubtful flows fall"))
  },
  if (any(marked)) {
    list(.inception_chart(paste0("quality_", .file_id(g$id)), function() {
      all <- data.table::rbindlist(lapply(names(q), function(p) {
        data.table::data.table(timestamp = q[[p]]$time, qc_flag = q[[p]]$flag,
                               site_id = .capital(p))
      }))
      all <- all[!is.na(all$qc_flag), ]
      reach.viz::plot_qc_heatmap(all, flag_shown = sort(unique(all$qc_flag[all$qc_flag > 1L])))
    }, paste("The share of each month's readings that is doubted at", g$name), 3.5))
  })
}

.small_pct <- function(x) ifelse(x < 0.001, "Under 0.1%", sprintf("%.*f%%", ifelse(x < 0.1, 1L, 0L), 100 * x))

# The rain gauges' readings: what the checks marked in each, and the share the EA doubts.
.rain_quality <- function(rain, most = 0.2) {
  if (is.null(rain$recorded)) return(NULL)
  each <- lapply(colnames(rain$recorded), function(n) {
    q <- .quality_of(data.frame(time = rain$time, value = rain$recorded[, n]), rain$step, "rainfall")
    spells <- .quality_spells(q, "rainfall")
    doubted <- rain$doubted[[n]]
    list(spells = if (!is.null(spells)) cbind(station = n, spells), doubted = doubted,
         findings = rbind(
           if (!is.null(spells)) {
             .finding(n, "check", sprintf("%s has %d %s of %s, first on %s.", n, spells$spells,
                                          ifelse(spells$spells == 1L, "spell", "spells"),
                                          .lower(spells$found), spells$first))
           },
           if (isTRUE(doubted >= most)) {
             .finding(n, "check", sprintf("%s has %.0f%% of its readings marked as doubtful by the EA.",
                                          n, 100 * doubted))
           }))
  })
  stats::setNames(each, colnames(rain$recorded))
}

.lower <- function(x) paste0(tolower(substr(x, 1L, 1L)), substring(x, 2L))

.rain_quality_blocks <- function(k) {
  c(if (isTRUE(k$doubted > 0)) {
    list(reach.utils::report_text(paste0(.small_pct(k$doubted),
                                         " of its readings are marked as doubtful by the EA.")))
  },
  if (!is.null(k$spells)) list(.show(k$spells[-1L], "What the checks marked")))
}

# The worst flag in each hour, in the words screen_events() reads.
.hourly_quality <- function(q, time) {
  if (is.null(q)) return(NULL)
  worst <- tapply(q$flag, as.numeric(q$time) %/% 3600, function(x) {
    if (all(is.na(x))) NA_integer_ else max(x, na.rm = TRUE)
  })
  .quality_flags[as.integer(worst[as.character(as.numeric(time) %/% 3600)])]
}
