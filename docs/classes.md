# Rules for classes

These rules cover every class the reach packages make. CI checks rules 2 to 6 on each pull
request, with `inst/architecture/check_classes.R`, except for `as.data.frame()` in rule 4. The
rest need a reader.

## The rules

1. **Use S7 where a wrong value matters.** That is where another package takes the object, where it
   is saved, or where a bad value could pass unnoticed. A result that is only printed or plotted can
   be S3. Use neither S4 nor R6 for data. Keep S7 objects out of loops over every time step: take the
   numbers out first.
2. **One package owns a class.** It makes the class and holds its `print()`, `plot()` and
   `autoplot()`.
3. **Names say whose it is.** An S7 class is `Flode` and a noun, as in `FlodeGaugeWeights`. An S3
   class starts with `flode_`, as in `flode_record_check`.
4. **A class shows itself.** It has a `print()` method, unless it is a table and prints as one.
   `plot()` and `autoplot()` come together or not at all. Where the object holds one table, give it
   an `as.data.frame()` method.
5. **Test another package's class, not its name.** Use `S7::S7_inherits(x, pkg::FlodeThing)`. A test
   for the text `"pkg::FlodeThing"` says no, without complaint, once the class is renamed.
6. **Register methods one way.** Methods for `print()`, `plot()`, `autoplot()` and other packages'
   functions go through `S7::new_external_generic()`, with `S7::methods_register()` in `.onLoad()`.
   Writing `S7::method(print, FlodeThing) <-` directly leaves an altered copy of `print()` in the
   package.
7. **A saved class keeps its name.** R can't match an object saved under the old name to a renamed
   class. A class that is saved carries a version number, and its package brings old objects up to
   date when it reads them, as `reach.rate` does for ratings.
8. **Don't edit a table in place inside an object.** `x@readings[, value := 0]` skips the class's
   checks. Copy the table, change the copy and make a new object, so that the checks run.

## An example

```r
FlodeStage <- S7::new_class(
  "FlodeStage",
  package = "reach.example",
  properties = list(readings = S7::class_data.frame, datum_m = S7::class_double),
  validator = function(self) {
    if (!all(c("time", "value") %in% names(self@readings))) {
      return("@readings needs the columns time and value")
    }
    if (length(self@datum_m) != 1L || !is.finite(self@datum_m)) {
      return("@datum_m must be one number")
    }
    NULL
  }
)

.s7_print <- S7::new_external_generic("base", "print", "x")
.s7_as_data_frame <- S7::new_external_generic("base", "as.data.frame", "x")

S7::method(.s7_print, FlodeStage) <- function(x, ...) {
  cat(sprintf("Stage, %d readings, datum %g m\n", nrow(x@readings), x@datum_m))
  invisible(x)
}

S7::method(.s7_as_data_frame, FlodeStage) <- function(x, ...) x@readings

.onLoad <- function(libname, pkgname) S7::methods_register()
```

`reach.rate` is the fullest example in use: see `R/s7_external.R` and `R/flode_classes.R` there.

## The check and its exceptions

The check reads the code of all the packages and runs none of it:

```
Rscript inst/architecture/check_classes.R <folder of checkouts>
```

Classes that broke a rule before this page was written are in
`inst/architecture/class_exceptions.csv`. That list should only get shorter. A new breach fails; an
exception that nothing needs any more is a warning, so remove it.

Older names stay as they are. Many S3 classes start with `pdm_`, some outside `reach.hydro`.
Renaming them would gain little, and an object saved under the old name would lose its methods.
