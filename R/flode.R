# =============================================================================
# Tool: flode meta-package
# Description: Loads and attaches all flode sub-packages on library(flode)
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-02-01
# Tier: 1
# Dependencies: reach.utils, reach.io, reach.hydro, reach.meteo, reach.network,
#               reach.postproc, reach.rate, reach.basin, reach.viz, reach.uq,
#               reach.forcing, reach.validate, cli
# =============================================================================

#' @keywords internal
"_PACKAGE"

# GitHub account that hosts flode and the reach sub-packages
.flode_owner <- "JonPayneEA"

# The sub-packages that flode loads, in dependency order
.flode_packages <- c(
  "reach.utils",
  "reach.io",
  "reach.validate",
  "reach.hydro",
  "reach.meteo",
  "reach.network",
  "reach.postproc",
  "reach.rate",
  "reach.basin",
  "reach.viz",
  "reach.uq",
  "reach.forcing"
  # Planned, not yet released: "reach.ensemble"
)

# .onAttach runs when the user calls library(flode)
.onAttach <- function(libname, pkgname) {
  quiet <- isTRUE(getOption("flode.quiet", FALSE))
  if (!quiet) {
    packageStartupMessage(flode_startup_message())
  }
  attach_flode_packages()
  hidden <- if (!quiet) .masking_lines()
  if (length(hidden)) packageStartupMessage(paste(hidden, collapse = "\n"))
}

#' Attach all flode sub-packages
#'
#' Called automatically by `.onAttach`. Can also be called manually to
#' re-attach packages if needed (e.g. after a detach).
#'
#' @param packages Character vector of package names to attach.
#'   Defaults to all core flode sub-packages.
#' @param quietly Logical. Suppress individual package startup messages.
#'   Default `TRUE`.
#'
#' @return Invisibly returns a named logical vector: `TRUE` for each
#'   package successfully attached, `FALSE` for each failure.
#'
#' @export
flode_attach <- function(packages = flode_packages(), quietly = TRUE) {
  not_installed <- packages[!vapply(packages, .is_installed, logical(1L))]

  if (length(not_installed) > 0L) {
    hint <- .install_hint(not_installed)
    cli::cli_warn(c(
      "The following flode sub-packages are not installed and will be skipped:",
      "!" = paste(not_installed, collapse = ", "),
      "i" = "Install with: {.run {hint}}",
      "i" = "Or install everything with: {.run flode::flode_install()}"
    ))
    packages <- setdiff(packages, not_installed)
  }

  results <- vapply(packages, function(pkg) {
    tryCatch({
      suppressPackageStartupMessages(
        do.call(
          "library",
          list(pkg, quietly = quietly, warn.conflicts = FALSE)
        )
      )
      TRUE
    }, error = function(e) {
      cli::cli_warn("Failed to attach {.pkg {pkg}}: {conditionMessage(e)}")
      FALSE
    })
  }, logical(1L))

  invisible(results)
}

#' List the core flode sub-packages
#'
#' @return Character vector of sub-package names, in load order.
#' @export
flode_packages <- function() .flode_packages

#' Report the version of each flode sub-package
#'
#' Prints a table of each sub-package and its installed version.
#' Packages that are not installed are flagged.
#'
#' @return Invisibly returns a named character vector of versions.
#' @export
flode_versions <- function() {
  pkgs <- c("flode", flode_packages())
  vers <- vapply(pkgs, function(p) {
    if (.is_installed(p)) as.character(utils::packageVersion(p)) else NA_character_
  }, character(1L))

  cli::cli_h2("Flode package versions")
  for (i in seq_along(pkgs)) {
    if (is.na(vers[i])) {
      cli::cli_alert_danger("{pkgs[i]}: not installed")
    } else {
      cli::cli_alert_success("{pkgs[i]} {.field {vers[i]}}")
    }
  }
  invisible(vers)
}

#' Update all flode sub-packages
#'
#' Convenience wrapper that reinstalls flode and all sub-packages. By default
#' this installs the latest versions from GitHub via [flode_install()]. Supply
#' `repo` to reinstall from a team Git platform instead. Requires `remotes`
#' in that case.
#'
#' @param repo Character or `NULL`. Base URL of a team Git platform, for
#'   example `"https://git.internal/JonPayneEA"`. If `NULL` (default),
#'   packages are installed from GitHub.
#' @param ... Additional arguments passed to [flode_install()] (when `repo`
#'   is `NULL`) or to [remotes::install_git()].
#'
#' @export
flode_update <- function(repo = NULL, ...) {
  if (is.null(repo)) {
    return(flode_install(upgrade = TRUE, ...))
  }
  flode_check_pkg("remotes", "flode_update()")
  pkgs <- c("flode", flode_packages())
  cli::cli_h2("Updating flode packages")
  for (pkg in pkgs) {
    url <- paste0(repo, "/", pkg)
    cli::cli_progress_step("Installing {pkg} from {url}")
    remotes::install_git(url, quiet = TRUE, ...)
  }
  cli::cli_alert_success("All flode packages updated. Restart R to use the new versions.")
}

# ---- Internal helpers -------------------------------------------------------

attach_flode_packages <- function() {
  results <- flode_attach(quietly = TRUE)
  failed  <- names(results[!results])
  if (length(failed) > 0L) {
    packageStartupMessage(
      "Note: the following sub-packages could not be loaded: ",
      paste(failed, collapse = ", ")
    )
  }
}

# The drawing is for a person at a console. Scripts, CI and R CMD check get the versions alone.
flode_startup_message <- function(art = if (interactive()) getOption("flode.banner", TRUE) else FALSE) {
  paste(.startup_lines(art), collapse = "\n")
}

.is_installed <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}

flode_check_pkg <- function(pkg, context) {
  if (!.is_installed(pkg)) {
    hint <- .install_hint(pkg)
    cli::cli_abort(c(
      "{.pkg {pkg}} is required for {.fn {context}}.",
      "i" = "Install with: {.run {hint}}"
    ))
  }
}

# Suggest the right install command: the reach packages live on GitHub
.install_hint <- function(pkgs) {
  if (all(startsWith(pkgs, "reach."))) {
    refs <- paste0('"', .flode_owner, "/", pkgs, '"', collapse = ", ")
    paste0("pak::pak(c(", refs, "))")
  } else {
    paste0("install.packages(c(", paste0('"', pkgs, '"', collapse = ", "), "))")
  }
}
