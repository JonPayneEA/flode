# How the reach packages connect

Data runs from gauges and forecasts to a corrected flow forecast. Most of the packages are not
connected in code yet: where a link is dashed, you pass the data across yourself.

This page describes the code as of December 2026. The dependencies each package is allowed are in
[`inst/architecture/packages.csv`](../inst/architecture/packages.csv), and every pull request is
checked against them.

## How data moves

- **Solid line:** one package calls the other today.
- **Dashed line:** intended, not connected in code.
- **Dashed box:** planned, with no repository yet.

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
  validate["<b>reach.validate</b><br/>model validation"]:::planned

  utils -->|helpers| io
  uq -->|error maths| rate
  io -->|rain, stage and flow| hydro
  rate -->|ratings| hydro
  hydro -->|flow| postproc

  io -.->|stage| rate
  io -.->|gauge locations| basin
  basin -.->|boundaries| forcing
  meteo -.->|rain| forcing
  forcing -.->|catchment rain| hydro
  postproc -.->|series to plot| viz
  io -.->|observed flow| validate
  hydro -.->|simulated flow| validate
  postproc -.->|corrected flow| validate

  classDef planned stroke-dasharray: 5 5
```

`flode` installs and loads every package except `reach.validate`. It also calls `reach.utils` for projects, configuration
and pipelines.

- `reach.meteo`, `reach.forcing`, `reach.network` and `reach.viz` have no link to any other reach
  package.
- `reach.basin` mentions `reach.io` only in its help pages.
- `reach.validate` is planned. It will compare simulated and corrected flow with what was observed.
  The data quality checks now in `reach.io` are also marked to move there; whether one package
  should do both jobs is still to be decided.
- `reach.hydro` builds catchment rainfall itself until `reach.forcing` is connected.

## Who runs the catchment workflow

### Today

`reach.hydro` holds the PDM, the rain comparison and the workflow that joins them up, so using the
workflow means going through the PDM package.

```mermaid
flowchart TB
  hydro["<b>reach.hydro</b><br/>runs the catchment workflow<br/>PDM, calibration and the rain comparison"]
  hydro --> io[reach.io]
  hydro --> rate[reach.rate]
  hydro --> postproc[reach.postproc]
```

### Proposed

This is a proposal, not yet agreed. The workflow moves to `flode` and the rain comparison to
`reach.forcing`. The rain, rating and PDM packages then never call each other.

```mermaid
flowchart TB
  flode["<b>flode</b><br/>runs the catchment workflow"]
  flode -.-> io[reach.io]
  flode -.-> rate[reach.rate]
  flode -.-> forcing[reach.forcing]
  flode -.-> hydro[reach.hydro]
  flode -.-> postproc[reach.postproc]
```
