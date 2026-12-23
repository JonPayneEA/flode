# The boundary check in inst/architecture, run on small made-up packages.

source(system.file("architecture", "check_boundaries.R", package = "flode"), local = TRUE)

make_package <- function(root, name, description = "", namespace = "", code = "") {
  dir.create(file.path(root, name, "R"), recursive = TRUE)
  writeLines(c(paste("Package:", name), description[nzchar(description)]),
             file.path(root, name, "DESCRIPTION"))
  writeLines(namespace, file.path(root, name, "NAMESPACE"))
  writeLines(code, file.path(root, name, "R", "code.R"))
}

no_exceptions <- data.frame(rule = character(0), package = character(0), detail = character(0))
rules <- data.frame(package = c("low", "high"), may_use = c("", "low"))

test_that("an agreed, declared dependency passes", {
  root <- withr::local_tempdir()
  make_package(root, "low", namespace = "export(f)")
  make_package(root, "high", "Imports: low (>= 1.0)", code = "g <- function() low::f()")
  expect_length(check_boundaries(root, rules, no_exceptions)$problems, 0L)
})

test_that("a dependency nobody agreed fails, and an exception excuses it", {
  root <- withr::local_tempdir()
  make_package(root, "low", "Suggests: high")
  make_package(root, "high")
  expect_match(check_boundaries(root, rules, no_exceptions)$problems, "low may not depend on high")
  excuse <- data.frame(rule = "dependency", package = "low", detail = "high")
  expect_length(check_boundaries(root, rules, excuse)$problems, 0L)
})

test_that("undeclared use fails, whichever way the package is reached", {
  for (code in c("f <- function() low::g()", "f <- function() requireNamespace('low')",
                 "f <- function() asNamespace(\"low\")")) {
    root <- withr::local_tempdir()
    make_package(root, "low")
    make_package(root, "high", code = code)
    expect_match(check_boundaries(root, rules, no_exceptions)$problems, "without declaring")
  }
})

test_that("a comment or a message that names a package is not use", {
  root <- withr::local_tempdir()
  make_package(root, "low", code = c("# see high::f()", "f <- function() stop(\"use high::f()\")"))
  make_package(root, "high")
  expect_length(check_boundaries(root, rules, no_exceptions)$problems, 0L)
})

test_that("a circle fails even when each step is allowed", {
  root <- withr::local_tempdir()
  make_package(root, "low", "Imports: high")
  make_package(root, "high", "Imports: low")
  open <- data.frame(package = c("low", "high"), may_use = c("high", "low"))
  expect_match(check_boundaries(root, open, no_exceptions)$problems, "low -> high -> low")
})

test_that("a function exported twice fails", {
  root <- withr::local_tempdir()
  make_package(root, "low", namespace = "export(f)")
  make_package(root, "high", namespace = "export(f)")
  expect_match(check_boundaries(root, rules, no_exceptions)$problems, "f\\(\\) is exported by more")
})

test_that("an exception nothing needs is a warning, not a failure", {
  root <- withr::local_tempdir()
  make_package(root, "low")
  make_package(root, "high")
  excuse <- data.frame(rule = "dependency", package = "low", detail = "high")
  result <- check_boundaries(root, rules, excuse)
  expect_length(result$problems, 0L)
  expect_match(result$warnings, "no longer needed")
})

# reach.validate is a skeleton: under the rules, but not installed until it has functions.
test_that("the rules cover flode, the packages it installs and reach.validate", {
  listed <- read.csv(system.file("architecture", "packages.csv", package = "flode"))$package
  expect_setequal(listed, c("flode", flode_packages(), "reach.validate"))
})
