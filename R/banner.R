# =============================================================================
# Tool: banner
# Description: What library(flode) prints: the name, each sub-package's version, and any function
#              that hides another package's
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: the installed sub-packages and what is attached
# Modified: 2026-12-30 - thirteen solid drawings, as the thin one did not show on a dark theme
# Outputs: lines of text
# Dependencies: cli
# =============================================================================

#' Show the flode banner
#'
#' Prints what `library(flode)` shows: the name, the version of flode and of each sub-package, with a
#' cross by any that is not installed, and any flode function that hides one of the same name in another
#' attached package. Useful at the top of a bug report.
#'
#' At startup the drawing is for a person at a console. A script or a log gets the versions alone.
#' There are thirteen drawings, and each load shows one of them, picked by the clock and not by R's random
#' numbers. `options(flode.banner = 3)` always shows the third, and `FALSE` none.
#' `options(flode.quiet = TRUE)` leaves everything out.
#'
#' @param art `TRUE` for any of the drawings, a number from 1 to 13 for that one, `FALSE` for none.
#' @return The lines printed, invisibly.
#' @seealso [flode_versions()], [flode_conflicts()]
#' @export
#' @examples
#' flode_banner()
#' flode_banner(art = 11)
flode_banner <- function(art = TRUE) {
  n <- length(.flode_logos())
  .check(isTRUE(art) || isFALSE(art) || (is.numeric(art) && length(art) == 1L && art %in% seq_len(n)),
         paste("art must be TRUE, FALSE or a number from 1 to", n))
  lines <- c(.startup_lines(art), .masking_lines())
  cat(lines, sep = "\n")
  invisible(lines)
}

# The drawings, as a named list of lines. In the file `{}` goes round what is cyan, `[]` yellow and `@@`
# green. The rest takes the console's own text colour, which shows on a dark theme and on a light one.
.flode_logos <- function() {
  lines <- readLines(system.file("banner", "logos.txt", package = "flode"), encoding = "UTF-8",
                     warn = FALSE)
  title <- grepl("^== ", lines)
  split(lines[!title], factor(cumsum(title)[!title], labels = sub("^== ", "", lines[title])))
}

# The drawing to show: the one asked for, or any of the `n` for TRUE or a number there is no drawing
# for. The clock picks it, not R's random numbers, so that loading flode changes nobody's results.
.logo_number <- function(art, n, now = Sys.time()) {
  if (is.numeric(art) && length(art) == 1L && art %in% seq_len(n)) return(as.integer(art))
  as.integer(floor(as.numeric(now) * 1000) %% n) + 1L
}

# One drawing. Where the console has no UTF-8 the blocks become `#`, `^` and `_`.
.flode_art <- function(art = TRUE, utf8 = cli::is_utf8_output()) {
  logos <- .flode_logos()
  lines <- logos[[.logo_number(art, length(logos))]]
  if (!utf8) {
    plain <- c("\u2588" = "#", "\u2580" = "^", "\u2584" = "_", "\u2591" = ":", "\u2592" = "%",
               "\u2550" = "=", "\u2551" = "|", "\u2500" = "-", "\u2502" = "|", "\u251c" = "+",
               "\u2534" = "+", "\u2554" = "+", "\u2557" = "+", "\u255a" = "+", "\u255d" = "+",
               "\u00b0" = "o", "\u00b7" = ".", "\u2514" = "+", "\u252c" = "+")
    for (k in names(plain)) lines <- gsub(k, plain[[k]], lines, fixed = TRUE)
  }
  colours <- list("[{][^}]*[}]" = cli::col_cyan, "@[^@]*@" = cli::col_green,
                  "\\[[^]\033]*\\]" = cli::col_yellow)
  # Yellow comes first: the codes of the others hold a square bracket.
  for (pattern in rev(names(colours))) {
    at <- gregexpr(pattern, lines)
    regmatches(lines, at) <- lapply(regmatches(lines, at), function(x) {
      as.character(colours[[pattern]](substr(x, 2L, nchar(x) - 1L)))
    })
  }
  ifelse(nzchar(lines), paste0(" ", lines), lines)
}

# The drawing, if wanted, then each sub-package and its version in two columns.
.startup_lines <- function(art, packages = flode_packages(), width = 78L) {
  installed <- vapply(packages, .is_installed, logical(1L))
  version <- vapply(packages, function(p) {
    if (installed[[p]]) as.character(utils::packageVersion(p)) else "not installed"
  }, character(1L))
  mark <- ifelse(installed, cli::col_green(cli::symbol$tick), cli::col_red(cli::symbol$cross))
  cell <- paste(mark, formatC(packages, width = -max(nchar(packages))),
                ifelse(installed, version, cli::col_red(version)))
  half <- ceiling(length(cell) / 2)
  left <- cli::ansi_align(cell[seq_len(half)], width = 39L)
  right <- c(cell[-seq_len(half)], rep("", 2L * half - length(cell)))
  c(if (!isFALSE(art)) c("", .flode_art(art), ""),
    cli::rule(left = "Attaching core packages", right = paste("flode", .flode_version()),
              width = width),
    sub(" +$", "", paste0(left, right)))
}

.flode_version <- function() {
  tryCatch(as.character(utils::packageVersion("flode")), error = function(e) "dev")
}

# The flode functions that hide one of the same name in another attached package: one that comes later
# in the search path, so was attached before. Something both pass on from a third is no conflict.
.masking <- function(packages = flode_packages(), attached = search()) {
  attached <- sub("^package:", "", grep("^package:", attached, value = TRUE))
  others <- setdiff(attached, c("flode", packages))
  ours <- intersect(packages, attached)
  theirs <- lapply(others, function(p) ls(paste0("package:", p)))
  each <- lapply(ours, function(p) {
    mine <- getNamespaceExports(p)
    do.call(rbind, lapply(which(match(others, attached) > match(p, attached)), function(k) {
      both <- Filter(function(f) {
        a <- getExportedValue(p, f)
        b <- get(f, envir = as.environment(paste0("package:", others[k])))
        is.function(a) && is.function(b) && !identical(a, b)
      }, intersect(mine, theirs[[k]]))
      if (length(both)) data.frame(package = p, fn = sort(both), hides = others[k])
    }))
  })
  do.call(rbind, each)
}

# The same as lines to print, the first `most` of them.
.masking_lines <- function(table = .masking(), most = 8L, width = 78L) {
  if (!NROW(table)) return(NULL)
  shown <- utils::head(table, most)
  more <- nrow(table) - nrow(shown)
  c(cli::rule(left = "Conflicts", right = "flode's version is used", width = width),
    sprintf("%s %s::%s() hides %s::%s()", cli::col_red(cli::symbol$cross), shown$package, shown$fn,
            shown$hides, shown$fn),
    if (more > 0L) sprintf("  and %d more", more))
}
