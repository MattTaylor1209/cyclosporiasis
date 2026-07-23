# ---------------------------------------------------------------------------
# helpers.R
#
# Everything in R/ is auto-sourced by Shiny before app.R runs (Shiny >= 1.5).
# Keep this file to pure function definitions - no side effects.
# ---------------------------------------------------------------------------

APP_DATA_DIR      <- "data"
WEEKLY_CSV        <- file.path(APP_DATA_DIR, "cyclosporiasis_weekly.csv")
POPULATION_CSV    <- file.path(APP_DATA_DIR, "state_population.csv")
STATES_SF_CACHE   <- file.path(APP_DATA_DIR, "states_sf.rds")

# Domestically acquired cyclosporiasis in the US is strongly seasonal, with
# onsets concentrated in late spring and summer. CDC's own surveillance updates
# count "domestically acquired" cases from 1 May onward, so weeks ~18-35 are the
# window worth shading on every epi curve.
SEASON_WEEKS <- c(18, 35)

# --- Reporting-area handling ------------------------------------------------

# NNDSS reports New York State and New York City as separate reporting areas,
# and interleaves census-division subtotals (NEW ENGLAND, PACIFIC, ...) and
# territories with the states. Anything not in this lookup is dropped.
state_lookup <- function() {
  tibble::tibble(
    state = c(state.name, "District of Columbia"),
    abbr  = c(state.abb, "DC")
  )
}

#' Collapse an NNDSS reporting area string onto a state name
#'
#' Returns NA for regional subtotals, territories, "TOTAL", "US RESIDENTS" etc.,
#' which is how those rows get filtered out.
reporting_area_to_state <- function(x) {
  key <- toupper(trimws(x))
  key[key == "NEW YORK CITY"] <- "NEW YORK"          # fold NYC into NY State
  key[key == "NEW YORK (EXCLUDING NEW YORK CITY)"] <- "NEW YORK"
  key[key == "DISTRICT OF COLUMBIA"] <- "DISTRICT OF COLUMBIA"

  lut <- state_lookup()
  idx <- match(key, toupper(lut$state))
  lut$state[idx]
}

# --- MMWR week handling -----------------------------------------------------

#' MMWR year + week -> the Saturday that week ends on
#'
#' Uses the MMWRweek package when available (correct by definition), otherwise
#' falls back to an approximation that is right to within a day or two. The
#' fallback is flagged so you never silently ship approximate dates.
mmwr_week_ending <- function(year, week) {
  if (requireNamespace("MMWRweek", quietly = TRUE)) {
    return(MMWRweek::MMWRweek2Date(year, week, MMWRday = 7))
  }
  warning(
    "Package 'MMWRweek' not installed - week-ending dates are approximate. ",
    "install.packages('MMWRweek') to fix.",
    call. = FALSE
  )
  jan1   <- as.Date(paste0(year, "-01-01"))
  offset <- (6 - as.integer(format(jan1, "%w"))) %% 7   # days to first Saturday
  # MMWR week 1 is the first week with >= 4 days in January, i.e. the first
  # Saturday falling on 4 January or later; otherwise week 1 ends a week later.
  week1_end <- jan1 + offset + ifelse(offset >= 3, 0, 7)
  week1_end + (week - 1) * 7
}

# --- Data loading -----------------------------------------------------------

#' Load the weekly case table, falling back to simulated data
#'
#' Expected schema of data/cyclosporiasis_weekly.csv:
#'   state         chr   full state name, e.g. "Texas"
#'   mmwr_year     int
#'   mmwr_week     int   1-53
#'   cases         int   cases reported for that week (NA where not reported)
#'   source        chr   "NNDSS" or "simulated"
load_weekly <- function(path = WEEKLY_CSV) {
  if (!file.exists(path)) {
    return(simulate_weekly())
  }

  df <- readr::read_csv(path, show_col_types = FALSE)
  required <- c("state", "mmwr_year", "mmwr_week", "cases")
  missing  <- setdiff(required, names(df))
  if (length(missing)) {
    stop(
      "data/cyclosporiasis_weekly.csv is missing column(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  if (!"source" %in% names(df)) df$source <- "NNDSS"

  df |>
    dplyr::mutate(
      mmwr_year = as.integer(mmwr_year),
      mmwr_week = as.integer(mmwr_week),
      cases     = as.numeric(cases)
    ) |>
    dplyr::filter(state %in% state_lookup()$state) |>
    dplyr::mutate(
      week_ending = mmwr_week_ending(mmwr_year, mmwr_week)
    )
}

#' Load state populations, or NULL if unavailable
#'
#' Expected schema of data/state_population.csv: state, year, population.
#' No populations are hard-coded here on purpose - run data-raw/fetch_data.R to
#' pull them from the Census Bureau rather than trusting numbers typed from
#' memory.
load_population <- function(path = POPULATION_CSV) {
  if (!file.exists(path)) return(NULL)
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::mutate(year = as.integer(year), population = as.numeric(population))
}

#' State polygons, AK/HI/DC repositioned, cached to data/states_sf.rds
#'
#' Primary source is tigris (Census cartographic boundary file). Falls back to
#' the maps package, which has no AK/HI/DC - the app warns rather than silently
#' dropping states.
load_states_sf <- function(cache = STATES_SF_CACHE) {
  if (file.exists(cache)) return(readRDS(cache))

  if (requireNamespace("tigris", quietly = TRUE)) {
    sf_states <- try(
      suppressMessages(
        tigris::states(cb = TRUE, resolution = "20m", progress_bar = FALSE)
      ),
      silent = TRUE
    )
    if (!inherits(sf_states, "try-error")) {
      sf_states <- sf_states |>
        dplyr::filter(NAME %in% state_lookup()$state) |>
        dplyr::select(state = NAME, geometry)

      if ("shift_geometry" %in% getNamespaceExports("tigris")) {
        sf_states <- tigris::shift_geometry(sf_states)
      }
      sf_states <- sf::st_transform(sf_states, 4326)
      dir.create(dirname(cache), showWarnings = FALSE, recursive = TRUE)
      saveRDS(sf_states, cache)
      return(sf_states)
    }
  }

  warning(
    "Could not build state polygons with tigris; falling back to the maps ",
    "package (no Alaska, Hawaii or DC). install.packages('tigris') and run ",
    "the app once with an internet connection to fix this permanently.",
    call. = FALSE
  )
  m <- sf::st_as_sf(maps::map("state", plot = FALSE, fill = TRUE))
  m$state <- tools::toTitleCase(sub(":.*$", "", m$ID))
  sf::st_transform(m[, c("state", "geom")], 4326)
}

# --- Simulated fallback data ------------------------------------------------

#' Plausible stand-in data so the app runs before you have fetched anything
#'
#' Negative-binomial weekly counts with a state random effect, a Gaussian
#' seasonal kernel centred on week 26, and a handful of injected outbreak years.
#' Structurally realistic; epidemiologically meaningless. Never present output
#' built on this as a description of real surveillance.
simulate_weekly <- function(years = 2019:2026, seed = 20260723) {
  set.seed(seed)
  states <- state_lookup()$state

  # relative reporting intensity per state, roughly log-normal
  intensity <- stats::setNames(
    stats::rlnorm(length(states), meanlog = -0.4, sdlog = 1.1),
    states
  )

  grid <- tidyr::expand_grid(
    state     = states,
    mmwr_year = years,
    mmwr_week = 1:52
  )

  # truncate the current year at a partially reported week
  current_year <- max(years)
  grid <- dplyr::filter(
    grid, !(mmwr_year == current_year & mmwr_week > 28)
  )

  seasonal <- function(w) exp(-((w - 26)^2) / (2 * 5.5^2))

  out <- grid |>
    dplyr::mutate(
      year_effect = dplyr::case_when(
        mmwr_year == 2020 ~ 0.45,   # reduced ascertainment
        mmwr_year == 2023 ~ 1.60,
        mmwr_year == 2026 ~ 2.30,   # large multistate season
        TRUE              ~ 1.00
      ),
      mu    = 0.9 * intensity[state] * year_effect * seasonal(mmwr_week) + 0.02,
      cases = stats::rnbinom(dplyr::n(), mu = mu, size = 1.2)
    )

  # a few states carrying a disproportionate share of the 2026 season
  hot <- c("Michigan", "Ohio", "Texas", "Illinois", "Georgia")
  out <- out |>
    dplyr::mutate(
      cases = dplyr::if_else(
        state %in% hot & mmwr_year == 2026 & dplyr::between(mmwr_week, 18, 28),
        cases + stats::rnbinom(dplyr::n(), mu = 14, size = 2),
        cases
      ),
      source = "simulated"
    ) |>
    dplyr::select(state, mmwr_year, mmwr_week, cases, source) |>
    dplyr::mutate(week_ending = mmwr_week_ending(mmwr_year, mmwr_week))

  out
}

# --- Palette ----------------------------------------------------------------

# Cyclospora oocysts are identified in the diagnostic lab by their blue
# autofluorescence under UV epifluorescence. The choropleth ramp is built from
# that: dark field, oocyst blue, bright rim.
OOCYST_RAMP <- c("#101A2B", "#16324F", "#1D5C7A", "#2E8FA8", "#5FC4D0", "#B9EDF2")

INK      <- "#0D1420"
PANEL    <- "#202A34"
RULE     <- "#243449"
TEXT     <- "#DDE7F2"
MUTED    <- "#8CA0B8"
ACCENT   <- "#5FC4D0"
FLAG     <- "#E8A33D"

#' ggplot theme matched to the app chrome
theme_surveillance <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = PANEL, colour = NA),
      panel.background   = ggplot2::element_rect(fill = PANEL, colour = NA),
      panel.grid.major   = ggplot2::element_line(colour = RULE, linewidth = 0.3),
      panel.grid.minor   = ggplot2::element_blank(),
      text               = ggplot2::element_text(colour = TEXT),
      axis.text          = ggplot2::element_text(colour = MUTED, size = base_size - 2),
      axis.title         = ggplot2::element_text(colour = MUTED, size = base_size - 2),
      plot.title         = ggplot2::element_text(colour = TEXT, face = "bold", size = base_size + 1),
      plot.subtitle      = ggplot2::element_text(colour = MUTED, size = base_size - 2),
      legend.background  = ggplot2::element_rect(fill = PANEL, colour = NA),
      legend.key         = ggplot2::element_rect(fill = PANEL, colour = NA),
      legend.text        = ggplot2::element_text(colour = MUTED, size = base_size - 3),
      legend.title       = ggplot2::element_text(colour = MUTED, size = base_size - 3),
      strip.text         = ggplot2::element_text(colour = TEXT, face = "bold")
    )
}

#' Shade the domestic-acquisition season on a week-of-year axis
season_band <- function() {
  ggplot2::annotate(
    "rect",
    xmin = SEASON_WEEKS[1], xmax = SEASON_WEEKS[2],
    ymin = -Inf, ymax = Inf,
    fill = ACCENT, alpha = 0.06
  )
}

# --- Small utilities --------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Sum that stays missing when everything is missing
#'
#' `sum(x, na.rm = TRUE)` returns 0 for an all-NA vector, which would turn "not
#' reportable in this jurisdiction" into "zero cases". This keeps the two apart.
sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
