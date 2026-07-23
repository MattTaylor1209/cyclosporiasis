# Cyclosporiasis surveillance tracker

A Shiny app for weekly *Cyclospora cayetanensis* case counts by US state: a
clickable choropleth, per-state epi curves, and a seasonality view.

```
cyclospora-tracker/
├── app.R                    # UI + server
├── R/helpers.R              # auto-sourced by Shiny; data loading, theme, palette
├── data-raw/fetch_data.R    # run manually to populate data/
├── data/                    # generated: case counts, populations, polygon cache
└── README.md
```

## Running it

```r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2", "scales",
  "sf", "leaflet", "DT", "MMWRweek", "tigris",
  # fetch script only:
  "httr2", "janitor", "purrr", "stringr"
))

shiny::runApp("cyclospora-tracker")
```

It runs immediately without any data file, on **simulated counts** — negative
binomial with a state random effect and a Gaussian seasonal kernel centred on
week 26. The app shows an amber banner whenever it is in that mode. The
structure is realistic; the numbers mean nothing.

For real data, run the fetch script **once from the console** — not from
inside `app.R`, which would re-download the whole dataset on every start and
attach packages that mask `scales` and `stats` functions:

```r
setwd("cyclospora-tracker")
source("data-raw/fetch_data.R")
# then, in a fresh session:
shiny::runApp()
```

## Data

**Cases** — CDC's NNDSS weekly tables, Socrata dataset `x9gk-5huc` on
data.cdc.gov. In February 2022 CDC consolidated 42 per-condition weekly tables
into that single dataset, so it covers 2022 onward. Earlier years live in
per-year "Table 1I. Cryptosporidiosis to Cyclosporiasis" datasets, one dataset
ID each; add them to `LEGACY_IDS` in the fetch script and the same parser
handles them.

Two things about that source are worth knowing before you draw conclusions from
any plot the app makes:

- Counts are provisional and get revised for months. Finalised annual figures
  routinely differ from the weekly provisional ones.
- Cyclosporiasis is not reportable everywhere. NNDSS flags those cells `N`/`NN`
  rather than leaving them blank, and `decode_count()` maps them to `NA`, not
  zero — so non-reporting jurisdictions render grey on the map instead of
  looking disease-free. `sum_or_na()` keeps that distinction through every
  aggregation.
- CDC assumes roughly a six-week lag between illness onset and a case landing in
  surveillance, so the right-hand edge of every epi curve is an undercount. A
  late-season downturn is an artefact until it survives another two or three
  weeks of reporting.

The weekly table also does not separate domestically acquired from
travel-associated cases; the shaded band on the epi curves (weeks 18–35) is a
seasonal proxy, not a real split. And NNDSS reports New York State and New York
City as separate reporting areas — `reporting_area_to_state()` sums them.

**Denominators** — Census Bureau Population Estimates API, fetched by the same
script. No populations are hard-coded anywhere: if the fetch fails, the app
drops the incidence metric rather than falling back on numbers typed from
memory. You can also supply `data/state_population.csv` yourself with columns
`state, year, population`; `tidycensus::get_estimates()` is the easy route.

**Geometry** — `tigris::states(cb = TRUE, resolution = "20m")`, with
`shift_geometry()` to bring Alaska and Hawaii into frame, cached to
`data/states_sf.rds` after the first run. Falls back to the `maps` package
(which has no AK, HI or DC) with a warning if tigris is unavailable.

## Design notes

The choropleth ramp is built from the blue autofluorescence *Cyclospora*
oocysts show under UV epifluorescence — dark field through oocyst blue to a
bright rim. `OOCYST_RAMP` in `R/helpers.R` if you want to swap it.

The week slider has `animationOptions()` attached, so pressing play steps the
map through a season. Clicking an already-selected state deselects it and
returns the detail panel to the national view.

## Where you'd extend it next

- **Aberration detection.** The fetch script now carries `max_52wk` (previous
  52-week max) and `cum_ytd` through into the CSV, but the app does not use
  them yet. A CUSUM or the C1/C2/C3 EARS algorithms over the
  weekly series would turn the map from descriptive to something that flags
  states worth looking at.
- **Negative binomial baseline.** Given the overdispersion in these counts, a
  `brms`/`glmmTMB` seasonal baseline with a state-level random effect and a
  harmonic seasonal term would give you proper prediction intervals to shade on
  the epi curve, and excess-case estimates for the season.
- **Reporting-lag correction.** Nowcasting the last six weeks (a simple
  reporting-triangle model) would make the current season directly comparable
  with completed ones instead of visually collapsing at the right edge.
- **Outbreak annotation.** CDC's outbreak investigation notices are separate
  from NNDSS; overlaying implicated commodities on the national trend would make
  the large multi-state seasons legible.
