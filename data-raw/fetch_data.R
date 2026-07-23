# ---------------------------------------------------------------------------
# data-raw/fetch_data.R
#
# Pulls two things and writes them into data/:
#   1. cyclosporiasis_weekly.csv  - CDC NNDSS weekly case counts by state
#   2. state_population.csv       - Census Bureau state population estimates
#
# Run from the app directory:  source("data-raw/fetch_data.R")
# Not sourced automatically - this file lives outside R/ on purpose.
# ---------------------------------------------------------------------------

library(httr2)
library(dplyr)
library(tibble)
library(readr)
library(janitor)
library(purrr)
library(stringr)

source("R/helpers.R")

# NNDSS consolidated its 42 per-condition weekly tables into a single Socrata
# dataset in February 2022. This ID is that table.
NNDSS_ID  <- "x9gk-5huc"
NNDSS_URL <- paste0("https://data.cdc.gov/resource/", NNDSS_ID, ".csv")

# Pre-2022 weeks live in the older per-year "Table 1I. Cryptosporidiosis to
# Cyclosporiasis" datasets, one dataset ID per year. Add them here if you need
# the longer series; the parsing below is shared.
LEGACY_IDS <- c(
  # "2020" = "8y6g-t4q9",
)

# --- 1. NNDSS weekly counts -------------------------------------------------

fetch_socrata_page <- function(url, where, limit, offset) {
  req <- request(url) |>
    req_url_query(
      `$select` = "*",
      `$where`  = where,
      `$order`  = ":id",
      `$limit`  = limit,
      `$offset` = offset
    ) |>
    req_user_agent("cyclospora-tracker (R/httr2)") |>
    req_retry(max_tries = 3)

  resp <- req_perform(req)
  read_csv(I(resp_body_string(resp)), show_col_types = FALSE, progress = FALSE)
}

fetch_socrata_all <- function(url, where, page = 50000L) {
  out <- list()
  offset <- 0L
  repeat {
    message("  fetching rows ", offset, "-", offset + page)
    pg <- fetch_socrata_page(url, where, page, offset)
    if (nrow(pg) == 0) break
    out[[length(out) + 1]] <- pg
    if (nrow(pg) < page) break
    offset <- offset + page
  }
  bind_rows(out)
}

fetch_nndss_raw <- function(url = NNDSS_URL) {
  # Socrata's SoQL dialect varies a little between datasets; try the precise
  # filter first, then a looser one, then full-text search.
  attempts <- list(
    "label = 'Cyclosporiasis'",
    "label like '%Cyclospor%'",
    "upper(label) like '%CYCLOSPOR%'"
  )
  for (w in attempts) {
    res <- try(fetch_socrata_all(url, w), silent = TRUE)
    if (!inherits(res, "try-error") && nrow(res) > 0) {
      message("  matched with: ", w)
      return(res)
    }
  }
  stop(
    "Could not retrieve cyclosporiasis rows from ", url, ". ",
    "Open https://data.cdc.gov/NNDSS/NNDSS-Weekly-Data/", NNDSS_ID,
    "/about_data and check the current field names, then adjust the ",
    "$where clause above.",
    call. = FALSE
  )
}

#' Find the first column whose cleaned name matches a pattern
#'
#' Socrata API field names for the NNDSS tables are terse and have changed more
#' than once. As of the 2022 consolidation the table is:
#'
#'   states, year, week, label,
#'   m1 / m1_flag   current week cases
#'   m2 / m2_flag   previous 52-week max
#'   m3 / m3_flag   cumulative YTD, current MMWR year
#'   m4 / m4_flag   cumulative YTD, previous MMWR year
#'   location1, location2, sort_order, geocode
#'
#' Resolving by pattern rather than hard-coding means a rename does not break
#' the script silently; it fails with the actual names instead.
pick_col <- function(df, patterns, exclude = NULL, what = "column") {
  nms <- names(df)
  for (p in patterns) {
    hit <- nms[str_detect(nms, p)]
    if (!is.null(exclude)) hit <- hit[!str_detect(hit, exclude)]
    if (length(hit)) return(hit[1])
  }
  stop(
    "Could not identify the ", what, " column. Columns present:\n  ",
    paste(nms, collapse = ", "),
    call. = FALSE
  )
}

#' Optional column lookup - returns NULL rather than erroring
pick_col_opt <- function(df, patterns, exclude = NULL) {
  res <- try(pick_col(df, patterns, exclude), silent = TRUE)
  if (inherits(res, "try-error")) NULL else res
}

#' Turn an NNDSS value + flag pair into a count
#'
#' The distinction matters. A blank cell flagged "-" means no cases were
#' reported; a cell flagged "N"/"NN"/"NP" means the condition is not reportable
#' or not notifiable in that jurisdiction. Cyclosporiasis is reportable in 47
#' states, DC and NYC - not all 50 - so treating those blanks as zeros would
#' paint genuinely non-reporting states as having no disease.
decode_count <- function(value, flag) {
  v <- suppressWarnings(as.numeric(value))
  f <- toupper(trimws(as.character(flag)))
  f[is.na(f)] <- ""

  not_reportable <- f %in% c("N", "NN", "NP", "U", "NA")
  no_cases       <- f %in% c("-", "0") & is.na(v)

  v[no_cases]       <- 0
  v[not_reportable] <- NA_real_
  v
}

normalise_nndss <- function(raw) {
  df <- clean_names(raw)

  col_area  <- pick_col(df, c("^states$", "^reporting_area$", "reporting_area"),
                        what = "reporting area")
  col_year  <- pick_col(df, c("^year$", "^current_mmwr_year$", "^mmwr_year$", "mmwr_year"),
                        exclude = "previous", what = "MMWR year")
  col_week  <- pick_col(df, c("^week$", "^mmwr_week$", "mmwr_week"),
                        exclude = "52|previous|max|flag", what = "MMWR week")
  col_cases <- pick_col(df, c("^m1$", "^current_week$"),
                        exclude = "flag", what = "current-week case count")

  col_flag  <- pick_col_opt(df, c("^m1_flag$", "^current_week_flag$"))
  col_max52 <- pick_col_opt(df, c("^m2$", "previous_52"), exclude = "flag")
  col_ytd   <- pick_col_opt(df, c("^m3$", "cumulative_ytd_current"), exclude = "flag")

  message("  column map: area=", col_area, " year=", col_year,
          " week=", col_week, " cases=", col_cases,
          " flag=", col_flag %||% "(none)",
          " max52=", col_max52 %||% "(none)",
          " ytd=", col_ytd %||% "(none)")

  out <- tibble(
    state     = reporting_area_to_state(df[[col_area]]),
    mmwr_year = as.integer(df[[col_year]]),
    mmwr_week = as.integer(df[[col_week]]),
    cases     = decode_count(df[[col_cases]],
                             if (is.null(col_flag)) NA else df[[col_flag]]),
    max_52wk  = if (is.null(col_max52)) NA_real_ else
                  decode_count(df[[col_max52]], NA),
    cum_ytd   = if (is.null(col_ytd)) NA_real_ else
                  decode_count(df[[col_ytd]], NA)
  )

  out |>
    filter(!is.na(state)) |>
    # NY State and NY City are separate reporting areas; sum them, but keep NA
    # if neither reported rather than manufacturing a zero
    group_by(state, mmwr_year, mmwr_week) |>
    summarise(
      cases    = sum_or_na(cases),
      max_52wk = sum_or_na(max_52wk),
      cum_ytd  = sum_or_na(cum_ytd),
      .groups  = "drop"
    ) |>
    mutate(source = "NNDSS") |>
    arrange(state, mmwr_year, mmwr_week)
}

message("Fetching NNDSS weekly cyclosporiasis counts...")
weekly <- fetch_nndss_raw() |> normalise_nndss()

if (length(LEGACY_IDS)) {
  legacy <- imap_dfr(LEGACY_IDS, function(id, yr) {
    message("Fetching legacy table for ", yr, " (", id, ")...")
    url <- paste0("https://data.cdc.gov/resource/", id, ".csv")
    try(fetch_socrata_all(url, "1=1") |> normalise_nndss(), silent = TRUE)
  })
  if (is.data.frame(legacy) && nrow(legacy)) {
    weekly <- bind_rows(legacy, weekly) |>
      distinct(state, mmwr_year, mmwr_week, .keep_all = TRUE)
  }
}

dir.create("data", showWarnings = FALSE)
write_csv(weekly, "data/cyclosporiasis_weekly.csv")
never_reported <- weekly |>
  group_by(state) |>
  summarise(any = any(!is.na(cases)), .groups = "drop") |>
  filter(!any) |>
  pull(state)

message("Wrote data/cyclosporiasis_weekly.csv: ", nrow(weekly), " rows, ",
        n_distinct(weekly$state), " jurisdictions, years ",
        min(weekly$mmwr_year), "-", max(weekly$mmwr_year))
if (length(never_reported)) {
  message("  never reportable in this period (will render grey, not zero): ",
          paste(never_reported, collapse = ", "))
}

# --- 2. Census population denominators --------------------------------------
#
# The Census Bureau Population Estimates API needs no key at this request
# volume. If this fails, the app simply hides the incidence metric - it will not
# fall back to hard-coded population figures.

fetch_population <- function(years = 2020:2025) {
  # The PEP variable was renamed from POP to POP_<vintage> in the 2022 vintage,
  # so try both rather than assuming.
  one_year <- function(yr, var) {
    url <- paste0("https://api.census.gov/data/", yr, "/pep/population")
    req <- request(url) |>
      req_url_query(get = paste0("NAME,", var), `for` = "state:*") |>
      req_retry(max_tries = 2)
    j <- resp_body_json(req_perform(req), simplifyVector = TRUE)
    tibble(state = j[-1, 1], population = as.numeric(j[-1, 2]), year = yr)
  }

  map_dfr(years, function(yr) {
    for (var in c("POP", paste0("POP_", yr))) {
      res <- try(one_year(yr, var), silent = TRUE)
      if (!inherits(res, "try-error") && nrow(res) > 0) return(res)
    }
    message("  no population data for ", yr)
    NULL
  })
}

message("Fetching state population estimates...")
pop <- try(fetch_population(), silent = TRUE)

if (!inherits(pop, "try-error") && is.data.frame(pop) && nrow(pop) > 0) {
  pop <- pop |>
    filter(state %in% state_lookup()$state) |>
    select(state, year, population)
  write_csv(pop, "data/state_population.csv")
  message("Wrote data/state_population.csv: ", nrow(pop), " rows")
} else {
  message(
    "Population fetch failed. The app will run without the incidence metric. ",
    "Alternatively supply data/state_population.csv yourself with columns ",
    "state, year, population - tidycensus::get_estimates() is the easy route."
  )
}

# --- 3. Warm the polygon cache ----------------------------------------------

message("Caching state polygons...")
invisible(load_states_sf())
message("Done. Run the app with shiny::runApp().")
