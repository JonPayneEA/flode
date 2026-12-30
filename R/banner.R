# =============================================================================
# Tool: banner
# Description: What library(flode) prints: the name, each sub-package's version, and any function
#              that hides another package's
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-30
# Tier: 1
# Inputs: the installed sub-packages and what is attached
# Modified: 2026-12-30 - a solid drawing, which the thin one was not on a dark theme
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
#' `options(flode.banner = FALSE)` leaves the drawing out, and `options(flode.quiet = TRUE)` everything.
#'
#' @param art Show the drawing too.
#' @return The lines printed, invisibly.
#' @seealso [flode_versions()], [flode_conflicts()]
#' @export
#' @examples
#' flode_banner()
flode_banner <- function(art = TRUE) {
  .check(isTRUE(art) || isFALSE(art), "art must be TRUE or FALSE")
  lines <- c(.startup_lines(art), .masking_lines())
  cat(lines, sep = "\n")
  invisible(lines)
}

# The name in solid capitals, and a flood hydrograph beside it. The words take the console's own text
# colour, which shows on a dark theme and on a light one. Only the full and the lower half block are
# used, as the usual Windows console fonts have those; where the console has no UTF-8, `#` stands in.
.flode_art <- function(utf8 = cli::is_utf8_output()) {
  name <- c("####  #     ####  ###   ####",
            "#     #     #  #  #  #  #   ",
            "###   #     #  #  #  #  ### ",
            "#     #     #  #  #  #  #   ",
            "#     ####  ####  ###   ####")
  name <- gsub("(.)", "\\1\\1", name)
  # The flow at each column, in half rows.
  flow <- c(1, 1, 1, 2, 5, 9, 10, 9, 8, 7, 6, 5, 4, 4, 3, 3, 2, 2, 1, 1)
  flood <- vapply(5:1, function(row) {
    paste(ifelse(flow >= 2 * row, "#", ifelse(flow == 2 * row - 1, "_", " ")), collapse = "")
  }, "")
  if (utf8) {
    name <- gsub("#", "\u2588", name)
    flood <- gsub("_", "\u2584", gsub("#", "\u2588", flood))
  }
  c(paste0(" ", cli::style_bold(name), " ", cli::col_cyan(flood)), "",
    " Flood forecasting, from raw gauge data to a calibrated model")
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
  c(if (art) c("", .flode_art(), ""),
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
