# The inception report in flode

`inception_report()` writes the whole report for a catchment:

```r
library(flode)
new_catchment("My_River")       # puts inception.yml in the folder: fill in section 1
inception_report("My_River")    # writes My_River/inception/report.html
```

It is for PDM (rainfall-runoff) catchments: one flow station and the rain above it. River network
models are not covered yet. A section with no data is left out, and the report says which and why.
Try it on made-up data with `new_catchment("Practice", practice = TRUE)`.

Which function does the work of each section of the inception analysis script. Section numbers are
the script's own; each function also works by itself.

| Section | Function |
|---|---|
| 1. Site metadata | `reach.io::find_stations()`, `reach.io::get_measures()` |
| 2a. Event data for PDM for PCs | `reach.io::download_hydrology()`, `reach.io::format_for_pdm()` |
| 2b. Weighted rain | `reach.forcing::areal_rainfall()` |
| 3. Performance testing events | `reach.io::read_performance_events()`, `reach.io::download_event_data()`, `reach.viz::plot_event_season()` |
| 4. Yearly time series | `reach.viz::plot_water_years()` |
| 5. Cumulative rain | `reach.viz::plot_cumulative_rain()` |
| 6. Double mass | `reach.io::double_mass_plot()` |
| 7. Thiessen, SAAR and annual rain | `reach.basin::thiessen_weights()`, `reach.basin::saar_adjusted_weights()`, `reach.forcing::average_annual_rain()` |
| 8. Hypsometric curve | `reach.basin::plot_hypsometric_curve()`, `reach.basin::elevation_weights()` |
| 9. Rating curves | `reach.rate::plot_rating_curves()`, `reach.rate::check_limb_continuity()` |
| 10. Rated against observed | `reach.rate::compare_rated_flow()` |
| WISKI `.all` files | `reach.io::ingest_all_file()` |

## Where the answers differ

- **Water years** are named by the year they start in: 2023/24 is 2023. The script names them by the
  year they end in.
- **Weights** that do not sum to 1 are scaled to do so in `areal_rainfall()`. Pass their sum as
  `factors` to keep the extra.
- **Rain missing at every gauge** stays missing. The script counts it as zero.
- **Annual rain** uses water years from 1 October. The script uses years that end when the record
  does. A year with less than 90% of its readings is left out; the script keeps it.
- **Rated and observed** are matched by time. The script matches them by row.

## Not in flode yet

- A reader for the HYRAD catchment-average CSV, which section 6 compares gauges with.
- Tables as Word files. Reports are HTML.
