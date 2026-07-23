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

#' State polygons in true lon/lat, cached under data/
#'
#' `shift = FALSE` (default) keeps every state where it actually is, which is
#' what a slippy map with a real basemap requires: the tiles show true
#' geography, so the polygons must too. Alaska and Hawaii sit off-screen at the
#' default view and are reached by panning or zooming out.
#'
#' `shift = TRUE` uses tigris::shift_geometry() to tuck Alaska and Hawaii below
#' the southwest. That reprojects to Albers and *translates* them, so the
#' resulting coordinates are no longer real positions - only use it with the
#' basemap turned off, or the polygons will contradict the tiles.
#'
#' Primary source is tigris (Census cartographic boundary file). Falls back to
#' the maps package, which has no AK/HI/DC - the app warns rather than silently
#' dropping states.
load_states_sf <- function(shift = FALSE, cache = NULL) {
  if (is.null(cache)) {
    cache <- file.path(
      APP_DATA_DIR,
      if (shift) "states_sf_shifted.rds" else "states_sf.rds"
    )
  }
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
      
      if (shift && "shift_geometry" %in% getNamespaceExports("tigris")) {
        sf_states <- tigris::shift_geometry(sf_states)
        sf_states <- sf::st_transform(sf_states, 4326)
      } else {
        sf_states <- sf::st_transform(sf_states, 4326)
        # The Aleutians cross the antimeridian. Left alone, Alaska renders as a
        # band smeared across the full width of the map; this splits it at 180.
        sf_states <- try(sf::st_wrap_dateline(sf_states), silent = TRUE) |>
          (\(x) if (inherits(x, "try-error")) sf::st_transform(sf_states, 4326) else x)()
      }
      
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
# autofluorescence under UV epifluorescence. Both ramps are built from that
# hue; only the direction changes. On a light panel low counts must be the pale
# end, on a dark panel they must be the dark end, or quiet states end up
# shouting.
PALETTES <- list(
  light = list(
    ink    = "#F4F6F8",
    panel  = "#FFFFFF",
    rule   = "#D9DFE6",
    text   = "#1A2430",
    muted  = "#5D6B7A",
    accent = "#10748A",   # darkened from the dark-mode cyan for contrast on white
    flag   = "#9A5B00",
    ramp   = c("#EDF5F7", "#C2E2E8", "#8ACBD6", "#4FA5B8", "#256F8C", "#0F3A52"),
    tiles  = "CartoDB.PositronNoLabels",
    band   = 0.10          # season-band alpha; needs more on white
  ),
  dark = list(
    ink    = "#0D1420",
    panel  = "#202A34",
    rule   = "#243449",
    text   = "#DDE7F2",
    muted  = "#8CA0B8",
    accent = "#5FC4D0",
    flag   = "#E8A33D",
    ramp   = c("#18222F", "#16324F", "#1D5C7A", "#2E8FA8", "#5FC4D0", "#B9EDF2"),
    tiles  = "CartoDB.DarkMatterNoLabels",
    band   = 0.06
  )
)

#' Look up a palette by mode name, defaulting to light
palette_for <- function(mode = "light") {
  PALETTES[[if (identical(mode, "dark")) "dark" else "light"]]
}

# The flat constants still exist and now point at the light palette, so
# bs_theme() and the CSS string keep working unchanged.
LIGHT <- PALETTES$light
DARK  <- PALETTES$dark

INK         <- LIGHT$ink
PANEL       <- LIGHT$panel
RULE        <- LIGHT$rule
TEXT        <- LIGHT$text
MUTED       <- LIGHT$muted
ACCENT      <- LIGHT$accent
FLAG        <- LIGHT$flag
OOCYST_RAMP <- LIGHT$ramp

#' ggplot theme matched to the app chrome
#'
#' Backgrounds are left transparent rather than filled: the PNG then shows
#' whatever the card behind it is, so the plots follow a light/dark switch for
#' free and only the ink colours need to be reactive.
theme_surveillance <- function(p = LIGHT, base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = NA, colour = NA),
      panel.background   = ggplot2::element_rect(fill = NA, colour = NA),
      panel.grid.major   = ggplot2::element_line(colour = p$rule, linewidth = 0.3),
      panel.grid.minor   = ggplot2::element_blank(),
      text               = ggplot2::element_text(colour = p$text),
      axis.text          = ggplot2::element_text(colour = p$muted, size = base_size - 2),
      axis.title         = ggplot2::element_text(colour = p$muted, size = base_size - 2),
      plot.title         = ggplot2::element_text(colour = p$text, face = "bold", size = base_size + 1),
      plot.subtitle      = ggplot2::element_text(colour = p$muted, size = base_size - 2),
      legend.background  = ggplot2::element_rect(fill = NA, colour = NA),
      legend.key         = ggplot2::element_rect(fill = NA, colour = NA),
      legend.text        = ggplot2::element_text(colour = p$muted, size = base_size - 3),
      legend.title       = ggplot2::element_text(colour = p$muted, size = base_size - 3),
      strip.text         = ggplot2::element_text(colour = p$text, face = "bold")
    )
}

#' Shade the domestic-acquisition season on a week-of-year axis
season_band <- function(p = LIGHT) {
  ggplot2::annotate(
    "rect",
    xmin = SEASON_WEEKS[1], xmax = SEASON_WEEKS[2],
    ymin = -Inf, ymax = Inf,
    fill = p$accent, alpha = p$band
  )
}

#' CSS custom-property overrides applied when Bootstrap is in dark mode
#'
#' Bootstrap 5.3 puts its colour mode on the <html> element, so this needs no
#' Sass recompile - the toggle just flips an attribute and these rules win.
#' html[data-bs-theme] outranks :root on specificity, which is why it is
#' written that way.
dark_mode_css <- function(d = DARK) {
  sprintf("
    html[data-bs-theme='dark'] {
      --bs-body-bg: %s; --bs-body-color: %s; --bs-border-color: %s;
    }
    html[data-bs-theme='dark'] .card,
    html[data-bs-theme='dark'] .bslib-value-box,
    html[data-bs-theme='dark'] .nav-tabs .nav-link.active {
      background-color: %s !important; border-color: %s !important;
    }
    html[data-bs-theme='dark'] .leaflet-container { background: %s !important; }
    html[data-bs-theme='dark'] .eyebrow,
    html[data-bs-theme='dark'] .provenance { color: %s; }
  ", d$ink, d$text, d$rule, d$panel, d$rule, d$ink, d$muted)
}

# --- Small utilities --------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Sum that stays missing when everything is missing
#'
#' `sum(x, na.rm = TRUE)` returns 0 for an all-NA vector, which would turn "not
#' reportable in this jurisdiction" into "zero cases". This keeps the two apart.
sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)