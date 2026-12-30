# Design: an enhanced inception report

**Status: all four steps are built (`flode` 0.8.0).** [inception.md](inception.md) describes the report as it is.

Before step 1 the report only described the data. It said how full each record is, where the gaps are and
what the weights come to, and left "is it suitable?" as a prompt. Flode already has the tools to answer that.
This design has the report run them, suggest an answer for each record, and draft the proposed approach.

## Why

The practice catchment has a rain gauge, Hill Farm, whose clock is three hours late. It carries 38% of
the catchment rain. The report did not notice. `reach.forcing::clock_check()` finds it from data
the report has already loaded. With the clock put right, the largest hour of catchment rain goes from
9.4 mm to 14.8 mm. A PDM calibrated to the first figure would be wrong and nobody would know why.

## What stays

- One function, `inception_report()`, one `inception.yml` and one `inception_words.md`. There is no
  second report to keep in step.
- The weights, PDM files and tables come out as they do now, until you write a decision (below).
- Checks flag. They never stop the report or change the data.
- What has no data is left out, and the report says what and why.
- PDM catchments only. River network models are still described, not tested.

## What it adds

### 1. A front page that answers the question

- Can this catchment be modelled? One short paragraph, put together from the findings.
- Five answers: water balance, response time, baseflow, number of floods, rating cover.
- Every record with a suggestion and the reason: **usable**, **check first** or **fix first**.
- What to do first, the records with most weight at the top.

| Suggestion | When |
|---|---|
| Fix first | A fault that spoils the model if left: a clock out of step, where the checks know the fix |
| Check first | A flag that needs a person: a balance that does not close, a dry spell the neighbours did not have, a step in the catch, a rating that disagrees with its gaugings, doubtful readings at the peaks |
| Usable | No check found a fault |

"Usable" means that nothing was found, not that the record is right. A check that could not run is named.

### 2. The evidence behind it

| Section | Question | Existing tool | Needs |
|---|---|---|---|
| Each record | Are there spikes, flat runs or sudden drops? | `reach.io::promote_to_silver()`, shown with `reach.viz::plot_qc_heatmap()` | 15-minute data |
| Each river gauge | Are the doubtful readings at the peaks? | `reach.forcing::flow_quality()` | Quality codes |
| Each rain gauge | Is its clock right? | `reach.forcing::clock_check()` | Two or more gauges |
| Each rain gauge | Does its catch jump? | `reach.forcing::ratio_checks()` | 10 years |
| Each rain gauge | Does it agree with its neighbours day by day? | `reach.forcing::daily_agreement()` | Two or more gauges |
| Rain gauges compared | Which gauge does the river answer to? | `reach.forcing::gauge_response()` | Flow |
| Rain gauges compared | Does the average do better without one of them? | `reach.forcing::gauge_influence()` | Flow and an area |
| Water balance (new) | Do rain, flow and evaporation agree? If not, which is the suspect? | `reach.forcing::water_balance()`, `balance_diagnosis()` | Evaporation and an area |
| How the catchment behaves (new) | How fast does it respond, how much is baseflow, how does it drain? | `reach.forcing::response_time_dmca()`; `reach.hydro::recession_analysis()`, `flow_duration_curve()` | Rain and flow |
| Floods | Which events are fit to calibrate on? | `reach.forcing::find_events()`, `screen_events()` | Rain and flow |
| Floods | How rare is each threshold? | `reach.hydro::qmed_gauged()`, `feh_single_site()`, `qmed_cds()` | A long flow record, or FEH descriptors |
| Rating review | Are the gaugings sound, and how much of the record is above them? | `reach.rate::validate_gaugings()`, `check_flow_record()` | Gaugings |

### 3. A place to write your decision

A flag is no use if the report cannot act on what you decide. Each gauge may have:

```yaml
rain_gauges:
  - {id: "000003", name: Hill Farm, shift_hours: -3, reason: Logger clock three hours late}
  - {id: "000004", name: Church Green, reason: Blocked in autumn 2011,
     leave_out: [["2011-09-28", "2012-01-02"]]}
```

- `shift_hours` moves the record, and `local_time` puts a logger that keeps summer time in GMT. `leave_out: true` drops the gauge; dates blank those days, and the
  other gauges' weights are scaled up over them.
- `reason` is required, and is printed on the front page.
- The report shows the catchment rain before and after, and uses the second everywhere, PDM files
  included. The downloaded data are never changed.

### 4. A drafted approach

The "Proposed approach" section was only a table to fill in. For each river gauge it now has a draft:

- the gauges and weights to use, with the decisions made;
- calibration and check periods in whole water years, by the rules of `reach.hydro::suggest_windows()`
  (`plan_windows()` applies them to series in memory);
- the events to calibrate on, and those set aside with the reason;
- hints for the PDM: response time, baseflow, and the groundwater store the recessions point to.

`use_inception()` writes the same settings to `rain.yml`, `rating.yml` and `site.yml`, so that
`run_catchment()` starts from what the inception found. It shows what would change and never overwrites a
value you have set. `rain.yml` has no place for a clock put right or a spell left out, so the rain is
handed over as files with the decisions already made.

## Where the line is

The inception screens and `run_catchment()` decides. The report runs the quick checks on what it has.
It does not calibrate, merge radar, compare every way of building the rain, or fit ratings: those are
the later modules, which take longer and need the inception's decisions first. Both call the same
functions, so they cannot disagree about a method.

No new method goes in `flode`. Where a tool lacks something, it is changed in the package that owns it.

## What could mislead

- **Clock check with two gauges.** It shows that they disagree, not which is wrong. The report says so.
- **A nearby storm.** A gauge at the edge can differ honestly. A clock offset has to hold all summer or
  all winter to be flagged.
- **Water balance.** It is only as good as the area. A chalk catchment that loses water underground will
  look like a fault, so the diagnosis lists that as a suspect.
- **Flood frequency from a short record.** With fewer than 10 complete years no return period is given.
- **QMED from descriptors.** The 2008 equation needs `BFIHOST`; `BFIHOST19` is a different quantity and is
  not swapped in. The 2025 equation needs `SAAR9120`, `FARL2015` and `BFIHOST19SCALED`, and is not
  meant to be used without donor sites. Shown as a cross-check only.
- **Hourly and daily flow and level.** The spike and drop limits are set for 15-minute data. Until the
  others are tested, those records are marked "not checked".

## Tried so far

On the practice catchment, from the data the report already holds:

| Tool | Result | Time |
|---|---|---|
| Clock check | Hill Farm 3 hours late, the other three in step | under 1 s |
| Water balance | 825 mm rain, 534 mm flow and 548 mm evaporation a year; nothing implausible | under 1 s |
| Balance diagnosis | Closes; no suspect | under 1 s |
| Events | 108 in two years | under 1 s |
| Response time | 5 hours; 6 with the clock put right | under 1 s |
| Recessions | Closest to an exponential store | under 1 s |
| Gauging checks | One gauging off the curve | under 1 s |

All four have been run on real gauges: see [inception.md](inception.md). The flood
frequency has been tried on made-up floods only, and `gauge_influence()` not at all.

## Building it

Each step is useful by itself.

1. **Rain gauges, decisions and the front page.** Built. Clock, step, agreement and response; `shift_hours` and
   `leave_out`; the suggestions. It catches the costliest fault.
2. **Water balance and how the catchment behaves.** Built. Two new sections and the five answers.
3. **Flow, floods and ratings.** Built. Quality checks, flood frequency and gauging checks.
4. **The drafted approach**, and the settings for `run_catchment()`. Built.

Each test plants a fault of known size and checks that the report finds it, and that a clean catchment
raises no flag. Each step is run on real gauges before it is called done, to count the false alarms.
