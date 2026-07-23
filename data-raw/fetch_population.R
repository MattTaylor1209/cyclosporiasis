# ---------------------------------------------------------------------------
# data-raw/fetch_population.R
#
# Writes data/state_population.csv (columns: state, year, population), which is
# what the app needs before it will offer the "Cases per 100,000" metric.
#
# Tries three sources in order and stops at the first that works:
#   1. usmap::statepop   - packaged Census estimates, no network, no API key
#   2. Census PEP API    - live, no key needed at this volume
#   3. tidycensus        - needs a Census API key, but gives you any vintage
#
# Run from the app directory:  source("data-raw/fetch_population.R")
# ---------------------------------------------------------------------------

library(dplyr)
library(readr)

source("R/helpers.R")

valid_states <- state_lookup()$state

# --- Source 1: usmap ---------------------------------------------------------

from_usmap <- function() {
  if (!requireNamespace("usmap", quietly = TRUE)) {
    message("  usmap not installed (install.packages('usmap'))")
    return(NULL)
  }
  sp <- usmap::statepop

  # The population column is named for its vintage (pop_2015, pop_2022, ...) and
  # changes between package versions, so find it rather than assume.
  col <- grep("^pop", names(sp), value = TRUE)[1]
  if (is.na(col)) {
    message("  usmap::statepop has no pop_* column; columns are: ",
            paste(names(sp), collapse = ", "))
    return(NULL)
  }
  yr <- suppressWarnings(as.integer(sub("^pop_?", "", col)))
  if (is.na(yr)) yr <- 2022L

  message("  usmap::statepop column '", col, "' -> vintage ", yr)

  tibble::tibble(
    state      = sp$full,
    year       = yr,
    population = as.numeric(sp[[col]])
  )
}

# --- Source 2: Census PEP API ------------------------------------------------

from_census <- function(years = 2019:2025) {
  if (!requireNamespace("httr2", quietly = TRUE)) return(NULL)

  one <- function(yr, var) {
    # Build the query string by hand. req_url_query() percent-encodes the "*"
    # in state:* to %2A, which some PEP vintages reject.
    url <- paste0(
      "https://api.census.gov/data/", yr, "/pep/population",
      "?get=NAME,", var, "&for=state:*"
    )
    resp <- httr2::req_perform(httr2::request(url))
    j <- httr2::resp_body_json(resp, simplifyVector = TRUE)
    tibble::tibble(
      state      = j[-1, 1],
      population = as.numeric(j[-1, 2]),
      year       = yr
    )
  }

  out <- lapply(years, function(yr) {
    for (var in c(paste0("POP_", yr), "POP")) {
      res <- try(one(yr, var), silent = TRUE)
      if (!inherits(res, "try-error") && nrow(res) > 0) {
        message("  Census vintage ", yr, " via ", var)
        return(res)
      }
    }
    NULL
  })

  out <- bind_rows(out)
  if (nrow(out) == 0) NULL else out
}

# --- Source 3: tidycensus (needs a key) --------------------------------------

from_tidycensus <- function(year = 2022) {
  if (!requireNamespace("tidycensus", quietly = TRUE)) return(NULL)
  if (!nzchar(Sys.getenv("CENSUS_API_KEY"))) {
    message("  tidycensus installed but CENSUS_API_KEY not set; ",
            "get a free key at https://api.census.gov/data/key_signup.html ",
            "then tidycensus::census_api_key('<key>', install = TRUE)")
    return(NULL)
  }
  res <- try(
    tidycensus::get_estimates(geography = "state", variables = "POPESTIMATE",
                              year = year),
    silent = TRUE
  )
  if (inherits(res, "try-error")) return(NULL)
  tibble::tibble(state = res$NAME, year = year, population = as.numeric(res$value))
}

# --- Run ---------------------------------------------------------------------

message("Looking for state population denominators...")

pop <- NULL
for (fn in list(from_usmap, from_census, from_tidycensus)) {
  res <- try(fn(), silent = TRUE)
  if (!inherits(res, "try-error") && is.data.frame(res) && nrow(res) > 0) {
    pop <- res
    break
  }
}

if (is.null(pop)) {
  stop(
    "No population source worked. Easiest fix: install.packages('usmap') and ",
    "re-run this script. Failing that, write data/state_population.csv ",
    "yourself with columns state, year, population - the app only needs ",
    "state names matching state.name plus 'District of Columbia'.",
    call. = FALSE
  )
}

pop <- pop |>
  filter(state %in% valid_states) |>
  select(state, year, population) |>
  arrange(state, year)

missing <- setdiff(valid_states, pop$state)

dir.create("data", showWarnings = FALSE)
write_csv(pop, "data/state_population.csv")

message("Wrote data/state_population.csv: ", nrow(pop), " rows, ",
        n_distinct(pop$state), " of ", length(valid_states), " jurisdictions, ",
        "vintage(s) ", paste(sort(unique(pop$year)), collapse = ", "))
if (length(missing)) {
  message("  no denominator for: ", paste(missing, collapse = ", "),
          " - these will stay blank rather than showing a wrong rate")
}
message("Restart the app to pick this up.")
