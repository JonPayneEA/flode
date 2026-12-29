# How the reach packages connect

Data runs from gauges and forecasts to a corrected flow forecast. Most of the packages are not
connected in code yet: where a link is dashed, you pass the data across yourself.

This page describes the code as of December 2026. The dependencies each package is allowed are in
[`inst/architecture/packages.csv`](../inst/architecture/packages.csv), and every pull request is
checked against them.

## How data moves

- **Solid line:** one package calls the other today.
- **Dashed line:** intended, not connected in code.

Arrows show where data or methods go, not which package makes the call.

```mermaid
flowchart LR
  utils["<b>reach.utils</b><br/>dates, logging, config"]
  uq["<b>reach.uq</b><br/>uncertainty methods"]
  io["<b>reach.io</b><br/>gauge data in and out"]
  meteo["<b>reach.meteo</b><br/>Met Office forecasts"]
  rate["<b>reach.rate</b><br/>stage to flow ratings"]
  basin["<b>reach.basin</b><br/>catchments, weights"]
  forcing["<b>reach.forcing</b><br/>catchment rainfall"]
  hydro["<b>reach.hydro</b><br/>PDM and calibration"]
  postproc["<b>reach.postproc</b><br/>forecast correction"]
  viz["<b>reach.viz</b><br/>standard charts"]
  network["<b>reach.network</b><br/>river network diagrams"]
  validate["<b>reach.validate</b><br/>scores against observed flow"]

  utils -->|helpers| io
  utils -->|water years, series| viz
  uq -->|error maths| rate
  io -->|gauges| forcing
  io -->|stage| rate
  rate -->|ratings| hydro
  hydro -->|flow| postproc
  forcing -->|events, water balance, rain| hydro
  validate -->|scores| hydro
  viz -->|colours and theme| io
  viz -->|colours and theme| hydro
  viz -->|colours and theme| forcing
  viz -->|colours and theme| rate
  viz -->|colours and theme| validate
  viz -->|colours and theme| postproc
  viz -->|colours and theme| basin
  viz -->|colours and theme| meteo
  viz -->|colours and theme| network

  io -.->|rain and flow| hydro
  io -.->|gauge locations| basin
  basin -->|gauge weights| forcing
  meteo -.->|rain| forcing
  forcing -.->|catchment rain| hydro
  postproc -.->|series to plot| viz
  io -.->|observed flow| validate
  postproc -.->|corrected flow| validate
```

`flode` installs and loads every package. It also calls `reach.utils` for projects, configuration
and pipelines.

- `reach.meteo` and `reach.network` use no other reach package but `reach.viz`.
- `reach.viz` takes water years, seasons and the series classes from `reach.utils`.
- `reach.viz` holds the chart style, and `flood_draw()` and `flood_ggplot()`, which draw one
  description of a chart in base R and in ggplot2. Every package that draws charts takes its
  colours and theme from it and keeps its own charts.
- `reach.forcing` finds the events in a record and checks its water balance and quality flags.
  It draws their plots, and `reach.hydro` calls it for all of these.
- `reach.forcing` also merges gauges with radar, reads H19, and checks gauges, radar and evaporation.
- `reach.basin` sets gauge weights and `reach.forcing` applies them. `thiessen_weights()` returns a
  `FlodeGaugeWeights` object, which is a named numeric vector, so `areal_rainfall()`,
  `operational_rain()` and your own code take it as it is.
- `reach.utils` holds the classes for a series of rainfall, flow, level or evaporation, such as
  `FlodeFlow_15min`. `reach.io` and `read_hydro_series()` both return them, and `reach.hydro` and
  `reach.rate` take either.
- `reach.hydro` takes the series `reach.io` returns, but does not fetch them. In a catchment run it
  reads the flow record from your own file.
- `reach.basin` mentions `reach.io` only in its help pages.
- `reach.validate` holds the general scores of simulated flow and ensembles, such as `nse()` and
  `ensemble_scores()`. `reach.hydro` uses them, and keeps the objectives it calibrates to. Quality control of gauge data stays in `reach.io`.
- `reach.forcing` runs the rain comparison, `compare_rain()`. It asks `reach.io` for gauges when the
  settings say so, and reads your own files when they do not.
- `reach.rate` runs the rating review, `review_rating()`. It asks `reach.io` for stage in the same
  way. `reach.hydro` reads what the review leaves in the catchment's folder, and does not call it.

## Who runs the catchment workflow

`flode` runs it. `new_catchment()` sets up the catchment's folder, with a settings file for each
step from the package that reads it, and `set_catchment()` changes a setting by name.
`run_catchment()` reads what each step has left in the catchment's folder, runs the next one, and
stops where a person has to decide. The steps themselves are functions in the packages below it.
`reach.utils` holds what every step shares: writing its hand-off, and `catchment_status()`, which
says what has run and what is out of date.

`reach.forcing` holds the rain comparison and `reach.rate` the rating review. `reach.hydro` holds
the other steps. Each step reads what an earlier one left in the folder, through `reach.utils`, so
the rain comparison and the rating review stand apart from each other and from the PDM.

```mermaid
flowchart TB
  flode["<b>flode</b><br/>new_catchment()<br/>run_catchment()"]
  flode --> rate["<b>reach.rate</b><br/>rating review"]
  flode --> forcing["<b>reach.forcing</b><br/>rain comparison<br/>events, water balance"]
  flode --> hydro["<b>reach.hydro</b><br/>PDM and calibration"]
  hydro -->|events, water balance| forcing
  hydro -->|scores| validate[reach.validate]
  forcing --> io[reach.io]
  forcing -->|gauge weights| basin[reach.basin]
  rate --> io
  hydro --> postproc["<b>reach.postproc</b><br/>error correction"]
```

