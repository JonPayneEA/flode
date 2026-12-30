# The inception report in flode

`inception_report()` gathers the evidence for a sub-basin and writes the inception report as a web page:

```r
library(flode)
new_catchment("My_River")       # puts inception.yml in the folder: fill in section 1
inception_report("My_River")    # writes My_River/inception/report.html
```

`new_catchment()` also puts `run.R` in the folder: these lines and the ones that carry on to a calibrated
model, with your folder's path filled in. Run it a part at a time.

The report is one file, with every chart in it, so it can be emailed. What the data can answer is filled in.
The rest is a prompt on a yellow ground.

It is for PDM (rainfall-runoff) catchments: any number of river gauges, and the rain on the catchment.
River network models have a place in the report but nothing runs or tests them. What has no data is left
out, and the report says what and why. Try it on made-up data with
`new_catchment("Practice", practice = TRUE)`.

## The folder

`new_catchment("My_River")` makes this, and the report adds the last two:

```
My_River/
  run.R                  the script: run it a part at a time
  inception.yml          the settings: fill in section 1
  rain.yml, rating.yml, site.yml, postproc.yml    the settings for the later modules
  data/
    README.txt           what goes where
    river_gauges/  rain_gauges/  catchment/  ratings/  hyrad/  models/  photos/
  inception_words.md     your words
  inception/
    report.html          the report
    tables/  figures/    every table as a CSV, and every chart
    pdm/                 the files for PDM for PCs
    gis/                 the Thiessen areas as shapefiles
```

Name a file with its folder, such as `radar_file: hyrad/radar.csv`. Files straight in `data` work too. A
CSV exported from WISKI is read as it is, with its lines of station details.

## Can it be modelled?

The report opens with a short verdict and five answers for each river gauge: whether rain, flow and
evaporation agree, how fast the river responds, how much of it is baseflow, how many floods there are, and
how far up the rating is gauged. The verdict only sums up what the checks found. The decision is yours.

**The water balance** needs flow, rain, `evaporation_file` and an area. The area is the gauge's own boundary's,
or AREA in its descriptors, or, for an only gauge, the whole catchment's. Each water year needs 90% of its
hours. The flow is set against the range Fu's curve allows for that much rain and evaporation, and a gap is
flagged with what could be behind it. Three things to know:

- Chalk that loses water underground shows a gap, and rightly. So does a wrong area.
- The rain is a suspect only as far as leaving out one gauge moves it. If every gauge is high on the fells
  they all read too wet for the catchment, and only a SAAR adjustment puts that right. The report says when
  there is none.
- A balance that closes can still hide a loss of a tenth of the flow.

**How the catchment behaves** needs hourly rain and flow, or finer. A gap in the flow is bridged by a straight
line, and events that fall in one are left out. The recessions are October to March's where those settle the
slope, and all of them where not. Where neither does, the report says so and gives no slope.

Tried on eight rivers in eight parts of England, 2021 to 2024, with real rain and flow, plain averages of
the six nearest gauges and made-up evaporation of 560 mm a year. As they stood, three closed and five did
not. One of those is on chalk and one has its rain gauges on high ground. The other three were 3 to 8% of
the rain adrift, which the made-up evaporation could explain. So take a small gap as a prompt to look,
and try it with real evaporation. Of the four that were not short of flow already, all four were found
short once the flow was cut to 0.6 of itself, and again once the area was raised by half. Blanking 60
days of flow moved no response time by more than an hour.

## Flow, floods and ratings

**Quality.** Each gauge's page says how much of its record is doubted, by the EA's own quality codes or by the
checks in `reach.io`, and lists each kind of spike, drop, step and flat run. Every one is shown. A gauge is
flagged only where it matters:

- a tenth of its highest flows are doubted, and at least twice the record's share;
- a fifth of one water year is, and at least twice the record's share, or a fifth of the whole record;
- its flow is below zero, or stuck at the top of its range;
- a rain gauge has a burst with no rain either side, or a fifth of its readings are doubted by the EA.

The checks run on 15-minute, hourly and daily records, with limits for each. Daily readings hide most faults
that last under a day, and a short upward spike can't be told from a flood, so the report says when it had only
daily data to go on. At a step longer than a day only the EA's codes are used, and the report says so.

**Floods.** Each flood is marked as fit to calibrate on or set aside, with the reason: a doubtful peak or rise,
missing flow or rain, more flow than rain, or a small rise on a large baseflow. If five or more of the ten
largest rest on doubtful readings, the gauge is flagged. Nothing is removed from the PDM files.

**How rare each flood is.** QMED is given from 4 full water years, and return periods from 10, up to half the
length of the record. The years come from the whole of `flow_file`, or from the EA's daily highest flow, which
goes back further than its 15-minute flow. These are not design floods: take those from the FEH's pooled method.
With BFIHOST in the descriptors, QMED from the 2008 equation is set beside it. BFIHOST19 is a different quantity
and is not used in its place.

**The rating in the record.** Where a gauge has both flow and level, the report reads back the rating that made
the flow and says when it changed, how much flow was made by no rating (infilled or edited), and how much came
at levels above the highest gauging. Over a twentieth above it is flagged. A flow that keeps to no one rating is
most likely measured another way, such as by ultrasonics.

**The spot gaugings.** Flow that falls as the level rises, and gaugings entered twice, are flagged. Gauging gaps,
few high gaugings and gaugings off the curve of their neighbours are only listed.

Tried on real data:

| Test | Result |
|---|---|
| Eight rivers, 2021 to 2024, as they stand | Six flagged, all from the EA's own codes. At five, half or more of the ten largest floods are doubted |
| The same with every code set to Good | None flagged |
| The highest 1% of flows marked as estimated | Found at all eight |
| Flow capped at its highest 1% | Found at all eight |
| Rating read back at four gauges over a year | One rating at three. No one rating at the fourth |
| At those three, flow raised by 10% from 1 March | Found at all three, on the day, at 10% |
| At those three, 20 days infilled by a straight line | Found at all three as flow made by no rating, and not mistaken for a new one |

The return periods have been tested on made-up floods only. The EA's daily highest flow has not been downloaded
in a real run yet.

## The proposed approach

For each river gauge the report drafts what a PDM would need:

- first, what to settle before calibrating: a rain gauge to put right, or a water balance that does not close;
- the rain gauges and their weights, with what you decided about each;
- the years to calibrate and check on. With at least four whole water years, one is for warming up and every
  third after that is held back, as is the last. A shorter record is split by date, about 70 to 30;
- how many floods fit to use fall in each, and how many are set aside;
- how fast the surface store should answer, and which groundwater store the recessions fit, if they settle it;
- the highest flow gauged, beyond which the rating is a guess.

It warns when the years are out of balance, for example when the check years hold too few floods. It knows
nothing of a gauge that moved or works on the river. What you write in `inception_words.md` goes below the draft.

**Carrying on to the model.** `use_inception()` gives the same settings to `run_catchment()`:

```r
x <- inception_report("My_River")
use_inception(x)                  # shows what it would set
use_inception(x, write = TRUE)    # sets it in rain.yml, rating.yml and site.yml
run_catchment("My_River")
```

- A value you have changed is kept, and it says so. Run it again after a new report: it updates only what it
  wrote before.
- The rain goes in `data/from_inception/`, a file for each gauge, with your decisions already made. The gauges'
  own files are not touched.
- With more than one river gauge, say which: `use_inception(x, gauge = "Mill Bridge")`. A folder's later
  modules are for one gauge.
- It says again what to settle before calibrating, but does not stop you.
- A rain gauge whose position is not known is named. Without every position the rain can only be averaged
  equally.
- SAAR factors are not carried over. `compare_rain()` has its own correction, `lta_correction` in `rain.yml`.

On the practice catchment, and on one real river with made-up evaporation and boundary, `run_catchment()` then went
from the settings to a calibrated model with nothing filled in by hand. The real river's water balance did not
close, as its rain gauges were not the catchment's own, and its model was poor: the warning was worth heeding. On eight real rivers with three water years each, it drafted an approach for all eight, and warned
at two that the check years held no flood fit to use.

## Which records can be used

Next comes every record, what the checks suggest and why:

| Suggestion | Meaning |
|---|---|
| Fix first | The rain gauge's clock is wrong, and the fix is known |
| Check first | Something needs looking into |
| Usable | The checks found nothing. That is not proof that the record is right |

Each rain gauge is checked against the others, so it takes two:

- **Its clock**, by the hour, up to 6 hours either way, in summer time and in winter. With only two gauges
  a clock that is out could be either's, and the report says so. At a gauge on the edge storms can come an
  hour sooner or later, which can hide a small fault or make a steady one look unsteady.
- **Its wet and dry days.** It is flagged if it was wet on under 80% of the days that the others were, if
  over 20% of its wet days were dry at the others, or if a month has three days or more that disagree
  badly.
- **Its catch**, for a lasting step of more than 5% that passes Pettitt's test. This needs 10 years. The
  trend is shown but not flagged: against a few neighbours most sound gauges have one.
- **Its rain against the river**, where there is flow. Rain that comes after the river rises points at a
  clock.

Tried on 47 gauges in eight parts of England, 2021 to 2024: no clock was flagged. With an hour, three hours
or summer time put into each in turn, 138 of the 141 faults were named exactly and no other gauge was
blamed. On twelve years of daily rain from 42 gauges, a 10% step put into one was found in 13, a 20% step in
31 and a 30% step in 36. A sound neighbour was flagged 7 to 9 times in the 42 trials of each size, and 2
gauges were flagged as they stood. So a step it finds is worth a look, at the gauge and its neighbours, and a
small one may be missed.

Nothing is changed until you say so. What you decide goes with the gauge in `inception.yml`, and each
needs a reason:

```yaml
rain_gauges:
  - {id: "000003", shift_hours: -3, reason: Logger clock 3 hours late}
  - {id: "000004", local_time: true, reason: Logger keeps summer time}
  - {id: "000005", leave_out: [["2011-09-28", "2012-01-02"]], reason: Funnel blocked}
  - {id: "000006", leave_out: true, reason: Under trees}
```

Run the report again. The decisions are made before the gauges are weighted, so the catchment rain, the
charts that compare the gauges and the files for PDM all use them. While a gauge has a spell left out,
the others share its weight. A gauge left out altogether gives its area to its neighbours. The report
prints each decision with its reason, and the catchment rain before and after. Each gauge's own page
still shows the record as it came. `rain.yml` does not read these decisions yet: make them there too
before `compare_rain()`.

## Adding your own words

The first run makes `My_River/inception_words.md`, a text file with the report's headings and prompts:

```
## Introduction

### Background

> Say why this catchment was chosen: what has flooded, what the forecasts get wrong, and who asked for the work.

Write here.
```

Write under a line that starts with `>` and run `inception_report()` again. What you write takes the
prompt's place in the report.

- A blank line ends a paragraph. Lines that start with `-` make a list.
- Some prompts have a table to fill in between its bars. Add rows as you need them.
- `![Its caption](picture.png)` on a line of its own adds a PNG or JPEG from the catchment's folder.
- Other Markdown, such as `**bold**`, shows as typed.

`inception_report()` never changes what is in the file. It adds a new gauge's prompts at the end. If a
heading or prompt goes from the report, say because a gauge was renamed, the words under it are left
out and flagged: move them to where they now belong.

## In Word

`word_draft: true` in `inception.yml` also writes `inception_draft.docx`, with your words in it. Running
it again never touches a draft: the new one is `inception_draft_2.docx`. It needs pandoc, which RStudio
has; elsewhere `reach.utils::has_pandoc()` says whether R can find one. Word asks to update the fields
when it opens the draft: answer Yes, and it fills in the contents list. To use a corporate template,
name it in `word_template`.

## What is filled in

| Section | Filled in | Left to write |
|---|---|---|
| Executive summary | Can it be modelled, which records can be used, what the checks flagged, and what is left out | The rest |
| Introduction | | All of it |
| Catchment overview | A map of the gauges and boundary, its area, the target areas named with the thresholds | The rivers, flood history, earlier studies |
| Gauge network | A table of the gauges, and how full each record is | Gauges not used |
| Each river gauge | Details, FEH descriptors, start and end of the record, gaps of a day or more, each water year, threshold crossings, largest events | Description, spot gaugings, what Hydrometry and Telemetry say, suitability |
| Each rain gauge | Details, start and end of the record, gaps, each water year, checks against the others | Comments, suitability |
| Rain gauges compared | Which gauge the river answers to, cumulative rain, average annual rain, double mass, weights for the sub-basin and for each river gauge | |
| Radar against the gauges | Rain from a HYRAD export against the weighted gauges, by water year and double mass, for the sub-basin and for each river gauge | |
| Potential evaporation | From a HYRAD export, by water year beside the rain, and written for PDM | |
| Water balance | Rain, flow and evaporation by water year, against what is possible, with what could be behind a gap | Say whether to trust it |
| How the catchment behaves | Response time, baseflow, flow duration, how the flow falls in dry weather | Say what it means for the model |
| Floods | Which floods to calibrate on, QMED, and how rare each threshold is | Say which to use |
| Existing forecast models | The models named, and each one's fit and flood peaks against its gauge, graded by the performance standards | How they join up, how each was made, what performance testing and duty officers say |
| Rating review | The rating in use and the one in WISKI, with spot gaugings and thresholds, whether the limbs meet, rated against archived flow | How each was developed, hydraulics, water balance |
| Proposed approach | A draft for each PDM: its rain, years, floods and stores | Say what to do, and the risks |

A threshold's crossings are counted over the years the report covers. Times at or above it that are a
day or more apart count as separate crossings.

## Rain for each river gauge

Give a river gauge a `boundary_file`, the area its PDM covers, and it gets its own Thiessen weights and
its own rain, in `pdm/rainfall_<id>.csv`. It is adjusted for SAAR as below.

A gauge with no boundary has only the whole sub-basin's rain, in `pdm/rainfall.csv`, and the report says
so. With one river gauge, its boundary is used for the sub-basin if `catchment` has none.

A boundary whose area is more than 10% from the descriptors' AREA is flagged: one of them may be for
another site.

## Adjusting for SAAR

A gauge that is drier than the area it stands for reads low for that area. Each gauge has a factor to put
it right, and there are two ways to work it out:

- **From a grid (best).** Name HadUK-Grid's average annual rain in `saar_file`: the Met Office's NetCDF, or
  a shapefile or a GeoPackage of its points or squares with a column `1991to2020` or `saar`. A gauge's
  factor is the average over its Thiessen area, over the average within the 1 km square centred on the
  gauge. `saar_dataset` says which years the grid covers. Any SAAR given by hand is not used.
- **By hand.** Give each rain gauge a `saar` and the catchment its `catchment_saar`. A river gauge with no
  `catchment_saar` takes the SAAR in `descriptors_file`, which is for 1961 to 1990, so the gauges' must be
  too. For a PDM that covers only the area between two gauges, give that area's own SAAR, as the
  descriptors are for all of the land upstream.

The rain files already have the factors in them, so use a rainfac of 1 with them in PDM. The report also
gives weights that sum to 1 and the rainfac to go with them, for weighting the gauges in PDM itself.

## The ratings

The rating in use comes from `ratings_file` or `rating_limbs`. Give the one in WISKI as `wiski_limbs`,
and the spot gaugings as `gaugings_file`. The report draws them together, with the gauge's thresholds as
lines: add QMED and bankfull to the thresholds to see them there.

It flags a WISKI rating more than 5% from the one in use at a threshold or the highest level recorded.
It also flags a limb with three or more gaugings whose middle difference from it is over 5%. Every
gauging in the file counts, whatever its date.

## The models in use

List each under `models`, with its name in IMFS and whatever else is known. With a CSV of the flow or
level it simulated and the gauge it forecasts, the report gives:

- NSE, KGE and, for flow, bias, over the times both have;
- for each of the highest peaks, the error in its size and time and, for flow, in its volume;
- a chart of the six largest events.

The simulated peak is the highest value within `match_hours` of the observed one. Use `score_from` to
pass over a warm-up, and `exclude` to leave out bad data or snowmelt, with the reason.

Each peak is graded against the performance standards, for its size, its time and its volume:

| Grade | Peak level | Timing | Peak flow and volume |
|---|---|---|---|
| Very High | 100 mm | 15 minutes | 10% |
| High | 200 mm | 30 minutes | 20% |
| Moderate | 300 mm | 45 minutes | 30% |
| Low | 400 mm | 60 minutes | 40% |
| Very Low | more | more | more |

The report gives the share of peaks that are Moderate or better, and flags a model with under 80%.
That stops nothing. It looks at the highest `performance_events` peaks, so with 10 of them one peak is
10%. On hourly data a peak one step out is already Low for time, and the report says so. If a
project has agreed other limits, put them in `performance_standards`, and the report says which were
changed.

The time at which the model crosses each of its gauge's `thresholds` is graded by the same limits for
timing, against the time the river did. Both times are found between readings by a straight line, so
hourly data are not a whole step out. A crossing the model missed is Very Low. False alarms are counted and
not graded. A model that gives flow needs its gauge's thresholds as flows, and one that gives level needs
them as levels.

`run_catchment()` grades the new PDM the same way in `5_diagnostics`, for the calibration and the
validation years apart.

## Radar rain from HYRAD

`radar_file` takes the CSV HYRAD exports for the catchment's average rain. It is compared with the
gauges' weighted rain by the day from 09:00 GMT, on the days both have. HYRAD's times are used as they
stand: the file does not say whether each is the start or the end of its step. More than 20% apart
overall is flagged.

Each river gauge can have its own `radar_file`, compared with the rain on its own catchment, so radar that
reads low over one PDM and high over another shows. It needs the gauge's `boundary_file` too. If one
export holds several catchments, name it once under `catchment` and give each river gauge its `radar_id`.

## Potential evaporation from HYRAD

`evaporation_file` takes the CSV HYRAD exports for the catchment's evaporation, such as MOSES. The report
gives each water year's total beside the rain, on the days both have, and writes `pdm/evaporation.csv` every
15 minutes for PDM for PCs. A river gauge can have its own `evaporation_file` or `evaporation_id`, written as
`pdm/evaporation_<id>.csv`.

HYRAD's time is taken as the start of each step, so a daily value at 00:00 on 1 June is for 1 June. It is
spread evenly over the 24 hours. Days with none are flagged and left blank, unless `pdm_fill` is on.

## The files for PDM for PCs

`pdm` holds each river gauge's flow and level, the rain and the evaporation, with a row for every step.

- `pdm_from` and `pdm_to` cut them to the dates you want, within `from_year` to `to_year`. The rest of the
  report still covers every year.
- `pdm_fill: true` fills gaps, because PDM takes no blanks. Missing rain becomes zero. Evaporation is joined
  in a straight line across up to 4 days, and flow and level across up to an hour. Longer gaps stay blank.
  The report counts what was filled, and flags a day or more of rain set to zero.

Rain is missing only when every gauge is, as the others stand in for one that is out. Zero is a guess all
the same: over a wet spell it will spoil a calibration, so leave those dates out of it.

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
| 7. Thiessen, SAAR and annual rain | `reach.basin::thiessen_weights()`, `reach.basin::thiessen_polygons()`, `reach.basin::saar_at_gauges()`, `reach.basin::saar_at_areas()`, `reach.basin::saar_adjusted_weights()`, `reach.forcing::average_annual_rain()` |
| 8. Hypsometric curve | `reach.basin::plot_hypsometric_curve()`, `reach.basin::elevation_weights()` |
| 6b. HYRAD rain or evaporation | `reach.io::read_hyrad()` |
| 9. Rating curves | `reach.rate::plot_rating_curves()`, `reach.rate::check_limb_continuity()` |
| 10. Rated against observed | `reach.rate::compare_rated_flow()` |
| WISKI `.all` files | `reach.io::ingest_all_file()` |

## Where the answers differ

- **Water years** are named by the year they start in: 2023/24 is 2023. The script names them by the
  year they end in.
- **Weights** that do not sum to 1 are scaled to do so in `areal_rainfall()`. Pass their sum as
  `factors` to keep the extra.
- **Rain missing at every gauge** stays missing, unless `pdm_fill` is on. The script counts it as zero.
- **Annual rain** uses water years from 1 October. The script uses years that end when the record
  does. A year with less than 90% of its readings is left out; the script keeps it.
- **Rated and observed** are matched by time. The script matches them by row.

## Not in flode yet

- The scores from the performance testing table. Its events are read; its scores are not.
- The dates, datum and survey behind each rating, which are left to write.
