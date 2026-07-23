---
editor_options: markdown: wrap: 72
---
# Cyclosporiasis surveillance tracker
A Shiny app for weekly *Cyclospora cayetanensis* case counts by US state: a
clickable choropleth, per-state epi curves, and a seasonality view.
```
cyclospora-tracker/
├── app.R                    # UI + server
├── R/helpers.R              # auto-sourced by Shiny; data loading, theme, palette
├── data-raw/fetch_data.R    # sourced to populate data
├── data-raw/fetch_population.R # sourced to fetch population
├── data/                    # generated: case counts, populations, polygon cache
└── README.md
```
## Running it
``` r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2", "scales",
  "sf", "leaflet", "DT", "MMWRweek", "tigris", "usmap"
  # fetch script only:
  "httr2", "janitor", "purrr", "stringr"
))
shiny::runApp("cyclospora-tracker")
```
If unable to source real world data, app runs immediately without any data file,
on **simulated counts** — negative binomial with a state random effect and a
Gaussian seasonal kernel centred on week 26. The app shows an amber banner
whenever it is in that mode. The structure is realistic; the numbers mean
nothing.
## Data
**Cases** — CDC's NNDSS weekly tables, Socrata dataset `x9gk-5huc` on data.cdc.gov. In February 2022 CDC consolidated 42 per-condition weekly tables into that single dataset, so it covers 2022 onward. Earlier years live in per-year "Table 1I. Cryptosporidiosis to Cyclosporiasis" datasets, one dataset ID each; add them to `LEGACY_IDS` in the fetch script and the same parser handles them.
Two things about that source are worth knowing before you draw conclusions from
any plot the app makes:
- Counts are provisional and get revised for months. Finalised annual figures routinely differ from the weekly provisional ones.
- Cyclosporiasis is not reportable everywhere. NNDSS flags those cells `N`/`NN` rather than leaving them blank, and `decode_count()` maps them to `NA`, not zero — so non-reporting jurisdictions render grey on the map instead of looking disease-free. `sum_or_na()` keeps that distinction through every aggregation.
- CDC assumes roughly a six-week lag between illness onset and a case landing in surveillance, so the right-hand edge of every epi curve is an undercount. A late-season downturn is an artefact until it survives another two or three weeks of reporting.
The weekly table also does not separate domestically acquired from
travel-associated cases; the shaded band on the epi curves (weeks 18–35) is a
seasonal proxy, not a real split. And NNDSS reports New York State and New York
City as separate reporting areas — `reporting_area_to_state()` sums them.
**Denominators** — Census Bureau Population Estimates API, fetched by the same script. No populations are hard-coded anywhere: if the fetch fails, the app drops the incidence metric rather than falling back on numbers typed from memory. You can also supply `data/state_population.csv` yourself with columns `state, year, population`; `tidycensus::get_estimates()` is the easy route.
**Geometry** — `tigris::states(cb = TRUE, resolution = "20m")`, with `shift_geometry()` to bring Alaska and Hawaii into frame, cached to `data/states_sf.rds` after the first run. Falls back to the `maps` package (which has no AK, HI or DC) with a warning if tigris is unavailable.
## Design notes
The choropleth ramp is built from the blue autofluorescence *Cyclospora* oocysts
show under UV epifluorescence — dark field through oocyst blue to a bright rim.
`OOCYST_RAMP` in `R/helpers.R` if you want to swap it.
The week slider has `animationOptions()` attached, so pressing play steps the
map through a season. Clicking an already-selected state deselects it and
returns the detail panel to the national view.
