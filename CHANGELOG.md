# Changelog

All notable changes to `flode` are documented here.

Format follows [Keep a Changelog](https://keepachangelog.com/en/1.0.0/).
Versioning follows [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

---

## [Unreleased]

### Added
- The banner has thirteen drawings, from two lines to a storm, and shows a different one at each load. `options(flode.banner = 3)` keeps to one. They are solid, with the words in the console's own text colour, as the last could not be read on a dark theme
- `inception_report()` gathers the evidence that opens a PDM build and writes the inception report as a web page, from one settings file, `inception.yml`, which `new_catchment()` adds. It takes any number of river gauges and gives each a profile: details, FEH descriptors, when the record starts and ends, gaps, each water year, threshold crossings, largest events and rating. The rain gauges have profiles too, and are compared and weighted. It fills in what the data can answer and leaves prompts for the rest. What you write in `inception_words.md` takes the prompts' places, and running it again keeps it. `word_draft: true` writes the report in Word too. River network models are not run or tested
- `inception_report()` sets the rating in use beside the one in WISKI (`wiski_limbs`) and the spot gaugings (`gaugings_file`), scores the models in use against their gauges (`models`), and compares HYRAD's catchment rain with the gauges (`radar_file`)
- `inception_report()` takes a boundary for each river gauge (`boundary_file` under the gauge) and gives each its own rain gauge weights and its own rain file for PDM for PCs
- `inception_report()` adjusts the rain gauge weights by a grid of average annual rain, such as HadUK-Grid's (`saar_file`), and gives the weights and rainfac for PDM
- `inception_report()` compares HYRAD's rain with the gauges for each river gauge's own catchment (`radar_file` or `radar_id` under the gauge)
- `inception_report()` opens with a verdict and five answers for each river gauge, checks each rain gauge's clock and spells against its neighbours, describes how the catchment behaves and its floods, and drafts an approach for each PDM
- `library(flode)` opens with a banner: the name, a tick or a cross and the version for each sub-package, and any function that hides another package's. `flode_banner()` shows it again, and `options(flode.banner = FALSE)` leaves the drawing out
- `inception_report()` checks hourly and daily records for spikes, drops, steps and flat runs too, with the limits `reach.io` has for each step. A daily level is marked for a change of over 5 m
- `inception_report()` grades the time at which each model in use crosses its gauge's thresholds, and lists the crossings missed and the false alarms
- `inception_report()` grades the flood peaks of the models in use against the performance standards, and flags a model with too few that are Moderate or better. `exclude` leaves out periods, and `performance_standards` takes a project's own limits
- `use_inception()` passes the settings the report drafted to `run_catchment()`, and keeps any you have set. It names any rain gauge whose position is not known
- `new_catchment()` puts `run.R` in the folder: a script from the inception report to a calibrated model, to run a part at a time
- `new_catchment()` sets up a catchment's folder and `set_catchment()` changes its settings by name. They come from `reach.hydro` and write the same files, `rating.yml` now from `reach.rate`'s own template
- `run_catchment()` runs a catchment's modules in order, stopping where a person has to decide. It comes from `reach.hydro` and works as before
- `reach.meteo`, `reach.network`, `reach.postproc`, `reach.rate` and `reach.basin` added to the core sub-packages
- `flode_use_project()` scaffolds a project via `reach.utils::create_project()` with a starter workflow script
- `flode_workflows()` and `flode_workflow()` list and print example workflows (console or Mermaid)
- `flode_install()` installs flode and sub-packages from GitHub via `pak`
- `flode_sitrep()` compares installed versions with GitHub
- `flode_conflicts()` finds function name clashes between sub-packages and with base R
- `flode_options()` gets and sets shared settings
- `flode_detach()` detaches the sub-packages
- `flode_workflow_run()` runs a pipeline config through `reach.utils::run_pipeline()`, with `dry_run` checking; `flode_activities()` lists registered activities
- `flode_snapshot()` and `flode_restore()` record and reinstall exact package commits
- `flode_doctor()` checks the environment
- `quiet` option in `flode_options()` hides the startup banner
- Package boundary check (`inst/architecture`): which reach package may use which, run on every package's pull requests
- `reach.uq` and `reach.forcing` added to the sub-packages
- GitHub Actions `R-CMD-check` workflow, `_pkgdown.yml` and integration tests for the pipeline runner

### Changed
- `reach.validate` joins the sub-packages, with the general scores from `reach.hydro`, which now uses it
- `reach.forcing` may use `reach.basin`, which works out the gauge weights that `reach.forcing` applies; the package map shows it
- `reach.rate` is the only owner of rating curves. `reach.io` no longer exports any rating functions, so the boundary rules have no exceptions left
- `run_catchment()` calls `review_rating()` from `reach.rate`, where it now lives; `reach.hydro` no longer uses `reach.rate`, and its exception to the boundary rules is gone
- `reach.rate` may use `reach.io`, for the rating review to download stage
- `run_catchment()` calls `compare_rain()` from `reach.forcing`, where it now lives; the package map shows it
- `reach.forcing` may use `reach.io`, for `compare_rain()` to fetch rain gauges
- `reach.hydro` may use `reach.forcing`, which now finds events and checks the water balance; the package map shows it
- The package map shows the rain merging, H19 and gauge checks in `reach.forcing`
- `flode_update()` installs from GitHub by default; the old Git platform install is used only when `repo` is supplied
- Install hints now suggest `pak::pak()` for reach packages

### Fixed
- `inception_report()` stopped where a gauge's level was stuck on one value while its flow moved
- `set_catchment()` keeps a Windows path as given. A backslash used to leave the settings file unreadable, or be read as a special character
- `URL:` and `BugReports:` point to `JonPayneEA/flode`
- Removed unused `rstudioapi` import
- `Imports:` now uses plain package names; GitHub sources are in `Remotes:`
- Startup message no longer drops the right-hand column of packages

---

## [0.2.0] - 2026-02-01

### Added
- `flode_versions()` displays installed version table for all sub-packages
- `flode_update()` reinstalls all reaches sub-packages from Git
- `.onAttach()` startup message with two-column version layout via `cli`

### Changed
- `flode_packages()` now returns packages in dependency order

---

## [0.1.0] - 2025-01-01

### Added
- Initial release
- `flode_attach()` attaches core sub-packages on load
- `flode_packages()` returns character vector of sub-package names
