# ============================================================ #
# Tool:         inception_ratings
# Description:  Each river gauge's ratings, for inception_report()
# Flode Module: core
# Author:       Forecasting and Warning Team
# Created:      2026-12-29
# Tier:         1
# Inputs:       A river gauge as read, and the settings
# Outputs:      Report blocks, tables and flags
# Dependencies: reach.rate, reach.utils, data.table
# ============================================================ #

# A gauge's ratings reviewed: the one in use, the one in WISKI beside it, and both against the spot
# gaugings and the archive's flow. With the WISKI one alone, that is the one reviewed.
.part_rating <- function(river, s, only) {
  got <- tryCatch(.inception_rating(river, s$ratings_file, only), error = conditionMessage)
  if (is.null(got)) got <- "no ratings_file or rating_limbs"
  left <- function(what, why) stats::setNames(why, paste(river$name, what))
  left_out <- if (is.character(got)) left("rating", got)
  as_table <- function(limbs) reach.rate::FlodeRatingTable(table = data.table::as.data.table(limbs))
  ratings <- list()
  if (is.list(got)) ratings[["In use"]] <- got$rating
  if (!is.null(river$wiski)) ratings[["WISKI"]] <- as_table(river$wiski)
  if (!length(ratings)) return(list(left_out = left_out))
  gaugings <- tryCatch(.inception_gaugings(river), error = conditionMessage)
  if (is.character(gaugings)) {
    left_out <- c(left_out, left("spot gaugings", gaugings))
    gaugings <- NULL
  }
  from <- c("In use" = if (is.list(got)) got$from, WISKI = "inception.yml")
  highest <- max(river$level$data$value, -Inf, na.rm = TRUE)
  joins <- lapply(names(ratings), function(n) .rating_joins(river, n, ratings[[n]]))
  blocks <- c(
    list(.h3(river$name), reach.utils::report_text("Each rating is Q = C (h - a)^n.")),
    lapply(names(ratings), function(n) .rating_table(n, ratings[[n]], from[[n]])),
    .rating_chart(river, ratings, gaugings, highest),
    if (NROW(.bind(joins, "table"))) {
      list(.show(.bind(joins, "table")[-1L], "Where the limbs join"))
    })
  flags <- as.character(unlist(lapply(joins, `[[`, "flags")))
  if (is.list(got) && length(got$unused)) {
    flags <- c(flags, paste0(river$name, ": the rating may not be the latest. The export has ",
                             "others that could not be used: ", paste(got$unused, collapse = "; "),
                             "."))
  }
  more <- list(
    if (length(ratings) == 2L) .ratings_compared(river, ratings, highest),
    if (!is.null(gaugings)) .ratings_gauged(river, ratings, gaugings, highest),
    .rated_against_observed(river, ratings[[1L]]))
  list(joins = .bind(joins, "table"), comparison = more[[3L]]$comparison,
       differences = more[[1L]]$table, gauged = more[[2L]]$table,
       flags = c(flags, unlist(lapply(more, `[[`, "flags"))),
       left_out = c(left_out, more[[3L]]$left_out),
       top_stage = if (!is.null(gaugings)) max(gaugings$stage_m),
       top_flow = if (!is.null(gaugings)) max(gaugings$discharge_cms),
       blocks = c(blocks, .blocks_of(more)))
}

# The gauge's own spot gaugings, those with both a stage and a flow.
.inception_gaugings <- function(river) {
  if (is.null(river$gaugings_file)) return(NULL)
  # It warns of dates that could be read two ways; none is used here.
  got <- as.data.frame(suppressWarnings(
    reach.rate::read_gaugings(river$gaugings_file, quiet = TRUE)))
  stations <- unique(got$station_id[!is.na(got$station_id)])
  if (length(stations) > 1L) {
    own <- c(river$rating_station_id, river$id)
    own <- own[own %in% stations]
    .check(length(own) > 0L, paste("gaugings_file holds more than one station, and none is its id",
                                   "or rating_station_id"))
    got <- got[got$station_id %in% own[1L], ]
  }
  whole <- is.finite(got$stage_m) & is.finite(got$discharge_cms)
  .check(any(whole), "gaugings_file has no gauging with both a stage and a flow")
  structure(got[whole, ], not_used = sum(!whole))
}

.rating_table <- function(name, rating, from) {
  shown <- as.data.frame(rating@table)[c("lower_level", "upper_level", "C", "a", "n")]
  shown$upper_level[shown$upper_level >= 999] <- NA
  names(shown)[1:2] <- c("From (m)", "To (m)")
  reach.utils::report_table(shown, paste0(name, ": from ", from))
}

.rating_joins <- function(river, name, rating) {
  joins <- as.data.frame(reach.rate::check_limb_continuity(rating))
  if (!nrow(joins)) return(list())
  apart <- joins[!joins$continuous, ]
  which <- c("In use" = "the rating", WISKI = "the WISKI rating")[[name]]
  list(
    table = cbind(station = river$name, rating = name,
                  joins[c("stage_m", "q_below_cms", "q_above_cms", "gap_cms", "gap_rel",
                          "stage_gap_m", "continuous")]),
    flags = if (nrow(apart)) {
      sprintf("%s: %s's limbs do not meet at %.3g m: the flow steps by %+.3g m3/s (%+.1f%%).",
              river$name, which, apart$stage_m, apart$gap_cms, 100 * apart$gap_rel)
    })
}

# The ratings on a chart and again on log scales, with the gaugings and the gauge's thresholds. An open top limb runs to
# 999 m, so the chart then stops a little past the highest level.
.rating_chart <- function(river, ratings, gaugings, highest) {
  tops <- unlist(lapply(ratings, function(r) r@table$upper_level))
  open <- tops >= 999
  starts <- vapply(ratings, function(r) max(r@table$lower_level), numeric(1))
  past <- 1.1 * max(highest, gaugings$stage_m, starts) + 0.1
  max_stage <- if (any(open)) max(past, tops[!open]) else Inf
  lines_for <- .threshold_lines(river)
  lapply(c(FALSE, TRUE), function(log) {
    .inception_chart(paste0("rating_curve_", if (log) "log_", .file_id(river$id)), function() {
      suppressMessages(do.call(reach.rate::plot_rating_curves, c(ratings, list(
        gaugings = gaugings, levels = lines_for("level"), flows = lines_for("flow"),
        max_stage = max_stage, log_axes = log))))
    }, paste0(if (length(ratings) > 1L) "The ratings" else "The rating",
              if (!is.null(gaugings)) ", and the spot gaugings (circles)",
              if (log) ", on log scales, which show the low flows"), 5.5)
  })
}

# A function giving the gauge's thresholds of one record as named values, or NULL for none.
.threshold_lines <- function(river) {
  function(record) {
    mine <- river$thresholds[river$thresholds$record == record, ]
    if (NROW(mine)) stats::setNames(mine$value, mine$name)
  }
}

# The flow each rating gives at the levels that matter: the thresholds and the highest recorded.
# More than `least_pct` apart is flagged.
.ratings_compared <- function(river, ratings, highest, least_pct = 5) {
  levels <- .threshold_lines(river)("level")
  if (is.finite(highest)) levels <- c(levels, "Highest recorded" = highest)
  if (!length(levels)) return(NULL)
  levels <- sort(levels)
  flow <- vapply(ratings, function(r) {
    limbs <- r@table
    q <- reach.rate::apply_rating(r, unname(levels))$discharge
    q[levels < min(limbs$lower_level) | levels > max(limbs$upper_level)] <- NA
    as.numeric(q)
  }, numeric(length(levels)))
  flow <- matrix(flow, ncol = 2L)
  pct <- ifelse(flow[, 1L] > 0, 100 * (flow[, 2L] - flow[, 1L]) / flow[, 1L], NA)
  table <- data.frame(station = river$name, at = names(levels), level_m = unname(levels),
                      in_use_cms = flow[, 1L], wiski_cms = flow[, 2L], difference_pct = pct)
  shown <- .pct_round(table[-1L])
  names(shown)[names(shown) == "wiski_cms"] <- "WISKI_cms"
  big <- table[!is.na(pct) & abs(pct) > least_pct, ]
  list(
    table = table,
    flags = if (nrow(big)) {
      sprintf("%s: at %.3g m (%s) the WISKI rating gives %.0f%% %s flow than the one in use.",
              river$name, big$level_m, tolower(big$at), abs(big$difference_pct),
              ifelse(big$difference_pct > 0, "more", "less"))
    },
    blocks = list(
      reach.utils::report_heading("In use against WISKI", 4L),
      .show(shown, "The flow each rating gives"),
      reach.utils::report_note("A blank is a level the rating does not reach.")))
}

# Each limb of each rating against the gaugings on it. A limb with `least_n` or more whose middle
# difference is over `least_pct` is flagged.
.ratings_gauged <- function(river, ratings, gaugings, highest, least_pct = 5, least_n = 3) {
  table <- do.call(rbind, lapply(names(ratings), function(n) {
    limbs <- as.data.frame(reach.rate::compare_gaugings_to_rating(ratings[[n]], gaugings)$limbs)
    data.frame(station = river$name, rating = n, limb = limbs$limb, from_m = limbs$lower_level,
               to_m = ifelse(limbs$upper_level >= 999, NA, limbs$upper_level),
               gaugings = limbs$n_gaugings, highest_gauged_m = limbs$gauged_max_stage,
               middle_difference_pct = limbs$median_residual_pct, spread_pct = limbs$spread_pct,
               share_within_10_pct = 100 * limbs$share_within_tol)
  }))
  off <- table[table$gaugings >= least_n & !is.na(table$middle_difference_pct) &
                 abs(table$middle_difference_pct) > least_pct, ]
  shown <- .pct_round(table[-1L])
  names(shown)[ncol(shown)] <- "within_10%_pct"
  top <- max(gaugings$stage_m)
  part <- attr(gaugings, "not_used")
  list(
    table = table,
    flags = if (nrow(off)) {
      sprintf(paste("%s: the %d gaugings on limb %d of the %s rating are %.0f%% %s it, taking the",
                    "middle one."),
              river$name, off$gaugings, off$limb, ifelse(off$rating == "WISKI", "WISKI", "in-use"),
              abs(off$middle_difference_pct),
              ifelse(off$middle_difference_pct > 0, "above", "below"))
    },
    blocks = list(
      reach.utils::report_heading("Against the spot gaugings", 4L),
      reach.utils::report_text(paste0(
        sprintf("%d gaugings. The highest is at %.3g m", nrow(gaugings), top),
        if (is.finite(highest)) sprintf("; the level has reached %.3g m", highest), ".",
        if (part) sprintf(" %d more in the file had no stage or no flow.", part))),
      .show(shown, "Gauged flow less rated, limb by limb"),
      reach.utils::report_note("Every gauging in the file is used, whatever its date, so some may",
                               "belong to an earlier rating.")))
}

.rated_against_observed <- function(river, rating) {
  left <- function(what, why) stats::setNames(why, paste(river$name, what))
  compared <- if (is.null(river$flow$series) || is.null(river$level$series)) {
    "it needs both flow and level"
  } else {
    tryCatch(reach.rate::compare_rated_flow(river$level$series, river$flow$series, rating),
             error = function(e) conditionMessage(e))
  }
  if (is.character(compared)) return(list(left_out = left("rated against observed", compared)))
  above <- sum(compared$steps$extrapolated, na.rm = TRUE)
  lines_for <- .threshold_lines(river)
  chart <- function(what) paste0(what, "_", .file_id(river$id))
  list(
    comparison = compared,
    flags = if (above) {
      sprintf("%s: %.2f%% of levels are outside the rating.", river$name,
              100 * above / sum(!is.na(compared$steps$level_m)))
    },
    left_out = if (!is.null(compared$no_level)) {
      left("rated against observed level", compared$no_level)
    },
    blocks = list(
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
}
