# The inception report in flode

`inception_report()` gathers the evidence for a sub-basin and starts the report:

```r
library(flode)
new_catchment("My_River")       # puts inception.yml in the folder: fill in section 1
inception_report("My_River")    # writes My_River/inception/
```

- `report.html` is the evidence, made afresh each time.
- `inception_draft.docx` is the report to edit. What the data can answer is filled in. The rest is a
  prompt on a yellow ground, or a table to fill in. Running it again never touches a draft: the new
  one is `inception_draft_2.docx`.

It is for PDM (rainfall-runoff) catchments: any number of river gauges, and the rain on the catchment.
River network models have a place in the draft but nothing runs or tests them. What has no data is left
out, and the report says what and why. Try it on made-up data with
`new_catchment("Practice", practice = TRUE)`.

The draft needs pandoc, which RStudio has; elsewhere `has_pandoc()` says whether R can find one. Word asks to update the fields when it opens
the draft: answer Yes, and it fills in the contents list. To use a corporate template, name it in
`word_template`.

## What the draft fills in

| Section | Filled in | Left to write |
|---|---|---|
| Executive summary | What the checks flagged, and what is left out | The rest |
| Introduction | | All of it |
| Catchment overview | A map of the gauges and boundary, its area, the target areas named with the thresholds | The rivers, flood history, earlier studies |
| Gauge network | A table of the gauges, and how full each record is | Gauges not used |
| Each river gauge | Details, FEH descriptors, start and end of the record, gaps of a day or more, each water year, threshold crossings, largest events | Description, spot gaugings, what Hydrometry and Telemetry say, suitability |
| Each rain gauge | Details, start and end of the record, gaps, each water year | Comments, suitability |
| Rain gauges compared | Cumulative rain, average annual rain, double mass, weights | |
| Existing forecast models | | All of it |
| Rating review | The rating in use, whether its limbs meet, rated against archived flow | IMFS against WISKI, hydraulics, water balance |
| Proposed approach | The gauges, in tables to fill in | The rest |

A threshold's crossings are counted over the years the report covers. Times at or above it that are a
day or more apart count as separate crossings.

## Which function does what

Which function does the work of each section of the inception analysis script. Section numbers are
the script's own; each function also works by itself.

| Section | Function |
|---|---|
| 1. Site metadata | `reach.io::find_stations()`, `reach.io::get_measures()`, `reach.io::record_span()` |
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
- Spot gaugings and the WISKI rating beside the one in use, in the rating review.
- The scores of the models in use.
- A boundary and weights for each river gauge. There is one boundary for the whole sub-basin.
