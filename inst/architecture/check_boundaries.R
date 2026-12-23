# =============================================================================
# Tool: flode boundary check
# Description: Checks that the reach packages depend on each other only as agreed
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-23
# Tier: 1
# Inputs: a folder holding a checkout of every package; packages.csv; exceptions.csv
# Outputs: a report; exit status 1 if a rule is broken
# Dependencies: none (base R only, so CI needs no package installation)
# =============================================================================
#
# Usage: Rscript check_boundaries.R <folder of checkouts>
#
# packages.csv says which packages each package may use ("*" for all of them).
# exceptions.csv lists the breaches that already exist and what ends each one. A
# new breach fails. An exception nothing needs any more is a warning, so a fix in
# one package is not held up by this file, which lives in another.

# The family's packages declared in DESCRIPTION, Suggests included.
declared_packages <- function(dir, family) {
  fields <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
  desc <- read.dcf(file.path(dir, "DESCRIPTION"), fields = fields)
  parts <- unlist(strsplit(desc[!is.na(desc)], ","))
  setdiff(intersect(trimws(sub("\\(.*", "", parts)), family), basename(dir))
}

# The family's packages the code uses: pkg::name, requireNamespace("pkg") and the
# like, and NAMESPACE imports. The code is parsed, so comments and messages that
# only mention a package do not count.
used_packages <- function(dir, family) {
  loaders <- c("requireNamespace", "loadNamespace", "asNamespace", "getNamespace",
               "library", "require")
  found <- lapply(list.files(file.path(dir, "R"), "\\.[Rr]$", full.names = TRUE), function(f) {
    tokens <- utils::getParseData(parse(f, keep.source = TRUE, encoding = "UTF-8"),
                                  includeText = TRUE)
    tokens <- tokens[tokens$terminal & tokens$token != "COMMENT", ]
    n <- nrow(tokens)
    if (!n) return(NULL)
    call <- which(tokens$token == "SYMBOL_FUNCTION_CALL" & tokens$text %in% loaders)
    args <- tokens$text[call[call + 2L <= n] + 2L]
    c(tokens$text[tokens$token == "SYMBOL_PACKAGE"], gsub("[\"']", "", args))
  })
  directives <- parse(file.path(dir, "NAMESPACE"))
  imports <- unlist(lapply(directives, function(d) {
    if (as.character(d[[1L]]) %in% c("import", "importFrom")) as.character(d[[2L]])
  }))
  setdiff(intersect(unique(c(unlist(found), imports)), family), basename(dir))
}

exported_names <- function(dir) {
  directives <- parse(file.path(dir, "NAMESPACE"))
  unique(unlist(lapply(directives, function(d) {
    if (identical(as.character(d[[1L]]), "export")) vapply(as.list(d)[-1L], as.character, "")
  })))
}

# One dependency cycle as a path, or NULL. `uses` is a named list.
find_cycle <- function(uses) {
  done <- character(0)
  visit <- function(p, path) {
    if (p %in% path) return(c(path[match(p, path):length(path)], p))
    if (p %in% done) return(NULL)
    for (q in uses[[p]]) {
      cycle <- visit(q, c(path, p))
      if (!is.null(cycle)) return(cycle)
    }
    done <<- c(done, p)
    NULL
  }
  for (p in names(uses)) {
    cycle <- visit(p, character(0))
    if (!is.null(cycle)) return(cycle)
  }
  NULL
}

# Returns list(problems, warnings), each a character vector.
check_boundaries <- function(root, rules, exceptions) {
  family <- rules$package
  absent <- family[!file.exists(file.path(root, family, "DESCRIPTION"))]
  if (length(absent)) stop("No checkout of: ", paste(absent, collapse = ", "), call. = FALSE)
  problems <- character(0)
  needed <- logical(nrow(exceptions))
  excused <- function(rule, package, detail) {
    hit <- exceptions$rule == rule & exceptions$package == package & exceptions$detail == detail
    needed[hit] <<- TRUE
    any(hit)
  }

  uses <- stats::setNames(vector("list", length(family)), family)
  for (p in family) {
    dir <- file.path(root, p)
    declared <- declared_packages(dir, family)
    used <- used_packages(dir, family)
    uses[[p]] <- union(declared, used)
    for (q in setdiff(used, declared)) {
      problems <- c(problems, sprintf("%s uses %s without declaring it in DESCRIPTION", p, q))
    }
    allowed <- strsplit(trimws(rules$may_use[rules$package == p]), "\\s+")[[1L]]
    if (identical(allowed, "*")) next
    for (q in setdiff(uses[[p]], allowed)) {
      if (!excused("dependency", p, q)) {
        problems <- c(problems, sprintf("%s may not depend on %s", p, q))
      }
    }
  }

  cycle <- find_cycle(uses)
  if (!is.null(cycle)) {
    problems <- c(problems, paste("Packages depend on each other in a circle:",
                                  paste(cycle, collapse = " -> ")))
  }

  exports <- lapply(stats::setNames(family, family),
                    function(p) exported_names(file.path(root, p)))
  owners <- split(rep(names(exports), lengths(exports)), unlist(exports, use.names = FALSE))
  for (name in names(owners)[lengths(owners) > 1L]) {
    who <- paste(sort(owners[[name]]), collapse = " ")
    if (!excused("duplicate_export", who, name)) {
      problems <- c(problems, sprintf("%s() is exported by more than one package: %s", name, who))
    }
  }

  stale <- exceptions[!needed, , drop = FALSE]
  list(problems = problems,
       warnings = sprintf("Exception no longer needed, remove it: %s, %s, %s",
                          stale$rule, stale$package, stale$detail))
}

.read_rules <- function(file) {
  utils::read.csv(file, colClasses = "character", na.strings = character(0))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) stop("Usage: Rscript check_boundaries.R <folder of checkouts>")
  here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L]))
  result <- check_boundaries(args, .read_rules(file.path(here, "packages.csv")),
                             .read_rules(file.path(here, "exceptions.csv")))
  if (length(result$warnings)) cat(paste0("::warning::", result$warnings, "\n"), sep = "")
  if (length(result$problems)) {
    cat(paste0("::error::", result$problems, "\n"), sep = "")
    quit(status = 1L)
  }
  cat("Package boundaries hold.\n")
}
