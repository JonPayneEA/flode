# The class check in inst/architecture, run on small made-up packages.

source(system.file("architecture", "check_classes.R", package = "flode"), local = TRUE)

make_package <- function(root, name, code = "", namespace = "") {
  dir.create(file.path(root, name, "R"), recursive = TRUE)
  writeLines(paste("Package:", name), file.path(root, name, "DESCRIPTION"))
  writeLines(namespace, file.path(root, name, "NAMESPACE"))
  writeLines(code, file.path(root, name, "R", "code.R"))
}

none <- data.frame(rule = character(0), package = character(0), detail = character(0))

# The breaches in packages given as name = code, with any NAMESPACE lines in `namespace`.
breaches <- function(..., namespace = list(), exceptions = none) {
  root <- withr::local_tempdir()
  code <- list(...)
  for (p in names(code)) {
    make_package(root, p, code[[p]], if (is.null(namespace[[p]])) "" else namespace[[p]])
  }
  check_classes(root, names(code), exceptions)
}

good <- c("FlodeA <- S7::new_class('FlodeA', package = 'low')",
          ".s7_print <- S7::new_external_generic('base', 'print', 'x')",
          "S7::method(.s7_print, FlodeA) <- function(x, ...) cat('A')",
          ".onLoad <- function(libname, pkgname) S7::methods_register()")

test_that("a class that keeps the rules passes", {
  expect_equal(nrow(breaches(low = good)$found), 0L)
  s3 <- breaches(low = "f <- function() structure(list(), class = 'flode_result')",
                 namespace = list(low = "S3method(print,flode_result)"))
  expect_equal(nrow(s3$found), 0L)
})

test_that("a name that does not say whose it is fails", {
  expect_match(breaches(low = gsub("FlodeA", "Thing", good))$problems, "Thing should start with")
  s3 <- breaches(low = "f <- function(x) { class(x) <- 'pdm_result'; x }",
                 namespace = list(low = "S3method(print,pdm_result)"))
  expect_match(s3$problems, "pdm_result should start with flode_")
})

test_that("a class with no print method fails, unless it is a table, abstract or its parent's", {
  expect_match(breaches(low = good[1])$problems, "FlodeA has no print method")
  expect_match(breaches(low = "f <- function() structure(list(), class = 'flode_result')")$problems,
               "flode_result has no print method")
  table <- "f <- function(d) structure(d, class = c('flode_scores', 'data.frame'))"
  expect_length(breaches(low = table)$problems, 0L)
  expect_length(breaches(low = "FlodeB <- S7::new_class('FlodeB', abstract = TRUE)")$problems, 0L)
  child <- c(good, "FlodeC <- S7::new_class('FlodeC', FlodeA)")
  expect_length(breaches(low = child)$problems, 0L)
})

test_that("plot() without autoplot() fails", {
  half <- c(good, ".s7_plot <- S7::new_external_generic('base', 'plot', 'x')",
            "S7::method(.s7_plot, FlodeA) <- function(x, y, ...) NULL")
  expect_match(breaches(low = half)$problems, "only one of plot\\(\\) and autoplot\\(\\)")
  s3 <- breaches(low = "f <- function() structure(list(), class = 'flode_result')",
                 namespace = list(low = c("S3method(print,flode_result)",
                                          "S3method(ggplot2::autoplot,flode_result)")))
  expect_match(s3$problems, "only one of")
})

test_that("a class made or drawn in two packages fails", {
  made <- "f <- function() structure(list(), class = 'flode_result')"
  shown <- "S3method(print,flode_result)"
  twice <- breaches(low = made, high = made, namespace = list(low = shown))
  expect_match(twice$problems, "high: makes flode_result, which low makes too")
  drawn <- breaches(low = made, high = "", namespace = list(
    low = shown, high = c("S3method(plot,flode_result)", "S3method(ggplot2::autoplot,flode_result)")
  ))
  expect_match(drawn$problems, "high: holds methods for flode_result")
})

test_that("another package's class named as text fails, and its own does not", {
  asks <- "f <- function(x) inherits(x, 'low::FlodeA')"
  expect_match(breaches(low = good, high = asks)$problems, "high: code.R recognises")
  part <- "f <- function(x, k) inherits(x, paste0('low::Flode', k))"
  expect_match(breaches(low = good, high = part)$problems, "high: code.R recognises")
  expect_length(breaches(low = c(good, asks))$problems, 0L)
  spoken <- "f <- function() stop('make one with low::FlodeA()') # low::FlodeA"
  expect_length(breaches(low = good, high = spoken)$problems, 0L)
})

test_that("a method registered another way fails", {
  plain <- sub("method(.s7_print", "method(print", good, fixed = TRUE)
  expect_match(breaches(low = plain)$problems, "not registered through")
  by_hand <- c(good[1], "g <- function() registerS3method('print', 'low::FlodeA', identity)")
  expect_match(breaches(low = by_hand)$problems, "not registered through")
  through_s3 <- breaches(low = good[1], namespace = list(low = "S3method(print,low::FlodeA)"))
  expect_match(through_s3$problems, "not registered through")
  expect_match(breaches(low = good[-4])$problems, "must call S7::methods_register")
  # A generic of the package's own needs neither.
  own <- c(good, "area <- S7::new_generic('area', 'x')",
           "S7::method(area, FlodeA) <- function(x) 1")
  expect_length(breaches(low = own)$problems, 0L)
})

test_that("an exception excuses a breach, and one nothing needs is a warning", {
  excuse <- data.frame(rule = "print", package = "low", detail = "FlodeA")
  expect_length(breaches(low = good[1], exceptions = excuse)$problems, 0L)
  spent <- breaches(low = good, exceptions = excuse)
  expect_length(spent$problems, 0L)
  expect_match(spent$warnings, "no longer needed, remove it: print, low, FlodeA")
})

test_that("the exceptions name real rules and packages, once each", {
  read <- function(f) read.csv(system.file("architecture", f, package = "flode"))
  listed <- read("class_exceptions.csv")
  expect_in(listed$rule, c("name", "print", "pair", "owner", "text", "register"))
  expect_in(listed$package, read("packages.csv")$package)
  expect_false(anyDuplicated(listed[c("rule", "package", "detail")]) > 0)
  expect_true(all(nzchar(listed$ends_when)))
})
