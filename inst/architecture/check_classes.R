# =============================================================================
# Tool: flode class check
# Description: Checks that the reach packages' classes keep the rules in docs/classes.md
# Flode Module: core
# Author: Forecasting and Warning Team
# Created: 2026-12-28
# Tier: 1
# Inputs: a folder holding a checkout of every package; packages.csv; class_exceptions.csv
# Outputs: a report; exit status 1 if a rule is broken
# Dependencies: none (base R only, so CI needs no package installation)
# =============================================================================
#
# Usage: Rscript check_classes.R <folder of checkouts>
#
# The code is parsed, never run. class_exceptions.csv lists the breaches that already exist. A
# new breach fails. An exception nothing needs any more is a warning, as in check_boundaries.R.
#
# The rules checked here, by the name class_exceptions.csv gives them:
#   name       an S7 class is Flode and a noun; an S3 class starts with flode_
#   print      a class prints itself
#   pair       plot() and autoplot() come together
#   owner      one package makes a class, and that package holds its methods
#   text       another package's class is never recognised by its name as text
#   register   S7 methods go through new_external_generic() and methods_register()

.shown_by <- c("print", "plot", "autoplot")

# Every call in the files of one package's R folder, as list(call, file).
.package_calls <- function(dir) {
  calls <- list()
  walk <- function(e, file) {
    if (is.call(e)) calls[[length(calls) + 1L]] <<- list(call = e, file = file)
    if (is.call(e) || is.pairlist(e)) {
      parts <- as.list(e)
      for (i in seq_along(parts)) {
        # An empty argument, as in x[1, ], is a symbol with no name.
        if (!identical(parts[[i]], quote(expr = ))) walk(parts[[i]], file)
      }
    }
  }
  for (f in list.files(file.path(dir, "R"), "\\.[Rr]$", full.names = TRUE)) {
    for (e in as.list(parse(f, keep.source = FALSE, encoding = "UTF-8"))) walk(e, basename(f))
  }
  calls
}

# Whether an expression is pkg::name.
.is_qualified <- function(e) {
  is.call(e) && is.symbol(e[[1L]]) && as.character(e[[1L]]) %in% c("::", ":::")
}

# The function a call names, without its package: "new_class" for S7::new_class(...).
.call_name <- function(e) {
  head <- if (is.call(e)) e[[1L]] else e
  if (.is_qualified(head)) head <- head[[3L]]
  if (is.symbol(head) || is.character(head)) as.character(head) else ""
}

# The last part of a name, as text: autoplot for ggplot2::autoplot, "[" for `[`.
.plain_name <- function(e) {
  if (.is_qualified(e)) e <- e[[3L]]
  if (is.symbol(e) || is.character(e)) as.character(e)[1L] else ""
}

.is_assignment <- function(e) {
  is.call(e) && .call_name(e) %in% c("<-", "=", "<<-") && length(e) == 3L
}

.literals <- function(e) {
  if (is.character(e)) return(e)
  if (is.call(e)) unlist(lapply(as.list(e)[-1L], .literals))
}

# The S7 classes a package makes: name, abstract, parent (a class's name or ""), and the
# symbols the code knows each by.
.s7_classes <- function(calls) {
  known <- list()
  symbols <- character(0)
  for (item in calls) {
    e <- item$call
    if (!.is_assignment(e) || !is.symbol(e[[2L]])) next
    symbol <- as.character(e[[2L]])
    if (is.call(e[[3L]]) && .call_name(e[[3L]]) == "new_class") {
      like <- function(name, parent, package, properties, abstract, constructor, validator) NULL
      made <- as.list(match.call(like, e[[3L]]))
      name <- as.character(made$name)
      symbols[[symbol]] <- name
      known[[name]] <- list(name = name, abstract = isTRUE(made$abstract),
                            parent = if (is.symbol(made$parent)) as.character(made$parent) else "")
    }
  }
  # A second name for a class: PDMModel <- FlodePdmModel.
  for (item in calls) {
    e <- item$call
    if (.is_assignment(e) && is.symbol(e[[2L]]) && is.symbol(e[[3L]]) &&
          as.character(e[[3L]]) %in% names(symbols)) {
      symbols[[as.character(e[[2L]])]] <- symbols[[as.character(e[[3L]])]]
    }
  }
  for (name in names(known)) {
    parent <- known[[name]]$parent
    known[[name]]$parent <- if (parent %in% names(symbols)) symbols[[parent]] else ""
  }
  list(classes = known, symbols = symbols)
}

# The S3 classes a package makes, with structure(class = ) or class(x) <-: a named logical,
# TRUE for a class that is a data frame too, or another class, and so prints as that.
.s3_classes <- function(calls) {
  made <- logical(0)
  for (item in calls) {
    e <- item$call
    value <- if (.call_name(e) == "structure") {
      e[["class"]]
    } else if (.is_assignment(e) && is.call(e[[2L]]) && .call_name(e[[2L]]) == "class") {
      e[[3L]]
    }
    found <- .literals(value)
    if (any(c("condition", "error", "warning", "message") %in% found)) next
    # One that keeps the classes x already has prints as x did.
    table <- "data.frame" %in% found || "class" %in% all.names(value)
    # verbatim is the yaml package's, for text it should write as it stands.
    for (name in setdiff(found, c("data.frame", "data.table", "list", "verbatim"))) {
      made[[name]] <- table || isTRUE(made[name][[1L]])
    }
  }
  made
}

# The methods a package gives S7 classes: generic, class, whether through a handle (a generic of
# the package's own needs none), and whether .onLoad() has to register it.
.s7_methods <- function(calls, symbols) {
  handles <- character(0)
  own <- character(0)
  for (item in calls) {
    e <- item$call
    if (.is_assignment(e) && is.symbol(e[[2L]]) && is.call(e[[3L]])) {
      made <- .call_name(e[[3L]])
      if (made == "new_external_generic") {
        handles[[as.character(e[[2L]])]] <- as.character(e[[3L]][[3L]])
      }
      if (made == "new_generic") own <- c(own, as.character(e[[2L]]))
    }
  }
  rows <- list()
  for (item in calls) {
    e <- item$call
    if (.is_assignment(e) && is.call(e[[2L]]) && .call_name(e[[2L]]) == "method") {
      generic <- .plain_name(e[[2L]][[2L]])
      class <- .plain_name(e[[2L]][[3L]])
      if (!class %in% names(symbols)) next
      by_handle <- generic %in% names(handles)
      rows[[length(rows) + 1L]] <- data.frame(
        generic = if (by_handle) handles[[generic]] else generic, class = symbols[[class]],
        standard = by_handle || generic %in% own, onload = !generic %in% own
      )
    }
    if (.call_name(e) == "registerS3method" && is.character(e[[3L]]) && grepl("::", e[[3L]])) {
      rows[[length(rows) + 1L]] <- data.frame(
        generic = as.character(e[[2L]]), class = sub(".*::", "", e[[3L]]), standard = FALSE,
        onload = FALSE
      )
    }
  }
  if (length(rows)) do.call(rbind, rows) else
    data.frame(generic = character(0), class = character(0), standard = logical(0),
               onload = logical(0))
}

# The methods NAMESPACE registers: generic and class, the class as written there.
.namespace_methods <- function(dir) {
  rows <- lapply(parse(file.path(dir, "NAMESPACE")), function(d) {
    if (.call_name(d) == "S3method") {
      class <- if (.is_qualified(d[[3L]])) deparse(d[[3L]]) else .plain_name(d[[3L]])
      data.frame(generic = .plain_name(d[[2L]]), class = class)
    }
  })
  rows <- do.call(rbind, rows)
  if (is.null(rows)) data.frame(generic = character(0), class = character(0)) else rows
}

# Returns list(problems, warnings), each a character vector, and found, a data frame of every
# breach whether excused or not.
check_classes <- function(root, family, exceptions) {
  absent <- family[!file.exists(file.path(root, family, "DESCRIPTION"))]
  if (length(absent)) stop("No checkout of: ", paste(absent, collapse = ", "), call. = FALSE)
  read <- lapply(stats::setNames(family, family), function(p) {
    dir <- file.path(root, p)
    calls <- .package_calls(dir)
    s7 <- .s7_classes(calls)
    list(calls = calls, s7 = s7$classes, s3 = .s3_classes(calls),
         s7_methods = .s7_methods(calls, s7$symbols), s3_methods = .namespace_methods(dir))
  })
  found <- list()
  breach <- function(rule, package, detail, message) {
    found[[length(found) + 1L]] <<- data.frame(rule = rule, package = package, detail = detail,
                                               message = paste0(package, ": ", message))
  }

  for (p in family) {
    x <- read[[p]]
    through_s3 <- x$s3_methods[grepl("::", x$s3_methods$class), ]
    through_s3$class <- sub(".*::", "", through_s3$class)
    given <- rbind(x$s7_methods[c("generic", "class")], through_s3)
    has <- function(generic, class) {
      while (nzchar(class)) {
        if (any(given$generic == generic & given$class == class)) return(TRUE)
        class <- if (class %in% names(x$s7)) x$s7[[class]]$parent else ""
      }
      FALSE
    }
    for (k in x$s7) {
      if (!grepl("^Flode[A-Z]", k$name)) {
        breach("name", p, k$name, sprintf("S7 class %s should start with Flode", k$name))
      }
      if (!k$abstract && !has("print", k$name)) {
        breach("print", p, k$name, sprintf("%s has no print method", k$name))
      }
      if (has("plot", k$name) != has("autoplot", k$name)) {
        breach("pair", p, k$name, sprintf("%s has only one of plot() and autoplot()", k$name))
      }
    }
    odd <- unique(c(x$s7_methods$class[!x$s7_methods$standard], through_s3$class))
    for (class in odd) {
      breach("register", p, class, sprintf(paste(
        "%s has a method not registered through S7::new_external_generic()"), class))
    }
    onload <- any(vapply(x$calls, function(i) .call_name(i$call) == "methods_register", NA))
    if (any(x$s7_methods$onload) && !onload) {
      breach("register", p, "methods_register",
             "adds S7 methods to another package's generics, so .onLoad() must call S7::methods_register()")
    }

    for (class in names(x$s3)) {
      # A class made in two packages is reported once, for the later one in packages.csv.
      makers <- family[vapply(read, function(r) class %in% names(r$s3), NA)]
      if (p != makers[1L]) {
        breach("owner", p, class, sprintf("makes %s, which %s makes too", class, makers[1L]))
        next
      }
      if (!grepl("^flode_[a-z]", class)) {
        breach("name", p, class, sprintf("S3 class %s should start with flode_", class))
      }
      mine <- x$s3_methods$generic[x$s3_methods$class == class]
      if (!x$s3[[class]] && !"print" %in% mine) {
        breach("print", p, class, sprintf("%s has no print method", class))
      }
      drawn <- unlist(lapply(read, function(r) r$s3_methods$generic[r$s3_methods$class == class]))
      if (("plot" %in% drawn) != ("autoplot" %in% drawn)) {
        breach("pair", p, class, sprintf("%s has only one of plot() and autoplot()", class))
      }
    }
    elsewhere <- unlist(lapply(read[setdiff(family, p)], function(r) names(r$s3)))
    for (class in unique(x$s3_methods$class[x$s3_methods$generic %in% .shown_by])) {
      if (class %in% setdiff(elsewhere, names(x$s3))) {
        breach("owner", p, class,
               sprintf("holds methods for %s, which another package makes", class))
      }
    }
  }

  # A string that is another package's class in full, or the start of one.
  for (p in family) {
    others <- setdiff(family, p)
    full <- unlist(lapply(others, function(q) {
      if (length(read[[q]]$s7)) paste0(q, "::", names(read[[q]]$s7))
    }))
    files <- unique(unlist(lapply(read[[p]]$calls, function(item) {
      parts <- as.list(item$call)
      text <- c(unlist(Filter(is.character, parts)), names(parts))
      if (any(text %in% c(full, paste0(others, "::Flode")))) item$file
    })))
    for (f in files) {
      breach("text", p, f,
             sprintf("%s recognises another package's class by its name as text", f))
    }
  }

  found <- if (length(found)) unique(do.call(rbind, found)) else
    data.frame(rule = character(0), package = character(0), detail = character(0),
               message = character(0))
  key <- function(d) paste(d$rule, d$package, d$detail)
  stale <- exceptions[!key(exceptions) %in% key(found), , drop = FALSE]
  list(problems = found$message[!key(found) %in% key(exceptions)],
       warnings = sprintf("Exception no longer needed, remove it: %s, %s, %s",
                          stale$rule, stale$package, stale$detail),
       found = found)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 1L) stop("Usage: Rscript check_classes.R <folder of checkouts>")
  here <- dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L]))
  .read <- function(file) {
    utils::read.csv(file.path(here, file), colClasses = "character", na.strings = character(0))
  }
  result <- check_classes(args, .read("packages.csv")$package, .read("class_exceptions.csv"))
  if (length(result$warnings)) cat(paste0("::warning::", result$warnings, "\n"), sep = "")
  if (length(result$problems)) {
    cat(paste0("::error::", result$problems, "\n"), sep = "")
    cat("The rules are in flode, docs/classes.md.\n")
    quit(status = 1L)
  }
  cat("Class rules hold.\n")
}
