# data.R -- loading and incremental refresh of match data
# ----------------------------------------------------------------------------
# The app shows the CURRENT SEASON ONLY. Its matches are stored in
# data/current_season_cache.csv and grown incrementally: each refresh pulls the
# season from fbref and appends only matches whose MatchURL isn't already cached.
#
# data/epl_past_seasons.csv holds ~20 seasons of final league tables and is used
# ONLY to fit the relative-position regression (see R/transform.R) -- never for
# display.
# ----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

# Base-R fallback for the null-coalescing operator (added to base in R 4.4).
if (!exists("%||%")) `%||%` <- function(a, b) if (is.null(a)) b else a

# Directory that holds the data/ folder. Overridable for tests.
powerrank_data_dir <- function() {
  getOption("powerrank.data_dir", default = file.path(getwd(), "data"))
}

.cache_path  <- function() file.path(powerrank_data_dir(), "current_season_cache.csv")
.stamp_path  <- function() file.path(powerrank_data_dir(), "current_season_cache.updated")
.logos_path  <- function() file.path(powerrank_data_dir(), "team_logos.csv")
.past_path   <- function() file.path(powerrank_data_dir(), "epl_past_seasons.csv")

FOTMOB_LOGO_BASE <- "https://images.fotmob.com/image_resources/logo/teamlogo/"

# Column shape of worldfootballR::fb_match_results() (leading row-id dropped).
RESULTS_COLS <- c(
  "Competition_Name", "Gender", "Country", "Season_End_Year", "Round", "Wk",
  "Day", "Date", "Time", "Home", "HomeGoals", "Home_xG", "Away", "AwayGoals",
  "Away_xG", "Attendance", "Venue", "Referee", "Notes", "MatchURL"
)

.empty_results <- function() {
  tibble::as_tibble(
    matrix(character(), 0, length(RESULTS_COLS),
           dimnames = list(NULL, RESULTS_COLS))
  )
}

# All match-results files are read as character; the transform layer coerces the
# few columns it needs. This keeps the bundled CSVs and live fb_match_results()
# output schema-compatible regardless of readr's type guesses.
.read_results <- function(path) {
  readr::read_csv(path, col_types = cols(.default = col_character()),
                  progress = FALSE)
}

#' Season end year for "the current season" (Premier League runs Aug-May).
current_season_end_year <- function(today = Sys.Date()) {
  y <- as.integer(format(today, "%Y"))
  m <- as.integer(format(today, "%m"))
  if (m >= 7L) y + 1L else y
}

# Match data is pulled from the worldfootballR data mirror (a pre-scraped GitHub
# repo), NOT from fbref.com directly -- fbref blocks scrapers with HTTP 403, so
# worldfootballR::load_match_results() is the reliable path. The mirror is
# refreshed by its maintainer every few days, not in real time.
.load_season_results <- function(season) {
  suppressMessages(worldfootballR::load_match_results(
    country = "ENG", gender = "M", season_end_year = season, tier = "1st"))
}

#' Fetch one season of match results, stepping back a year (up to `back` times)
#' if the requested season has no played matches in the mirror yet.
#'
#' @return the results data frame with attr "season" set to the year actually
#'   loaded, or an "error" object if every attempt failed.
.fetch_season_results <- function(season, back = 3L) {
  last_err <- simpleError("No match data available.")
  for (yr in season:(season - back)) {
    res <- tryCatch(.load_season_results(yr), error = function(e) e)
    if (inherits(res, "error")) return(res)  # mirror unreachable -> same each yr
    played <- sum(!is.na(res$HomeGoals) & !is.na(res$AwayGoals))
    if (played > 0) {
      attr(res, "season") <- yr
      return(res)
    }
    last_err <- simpleError(sprintf("No matches played yet for season %d.", yr))
  }
  last_err
}

#' Fetch the current season and merge new matches into the cache.
#'
#' Returns the updated cache (character-typed data frame). On a fetch failure the
#' existing cache is returned unchanged and a warning condition is signalled so
#' the caller can surface it. Attached attributes: "new_n" (matches added) and
#' "season" (year actually loaded, NA on failure).
refresh_current_season <- function(cache, season = current_season_end_year()) {
  latest <- .fetch_season_results(season)

  if (inherits(latest, "error")) {
    warning("Could not load match data: ", conditionMessage(latest),
            " Try an earlier season in the sidebar.", call. = FALSE)
    attr(cache, "new_n") <- 0L
    attr(cache, "season") <- NA_integer_
    return(cache)
  }

  loaded_season <- attr(latest, "season") %||% season
  if (loaded_season != season) {
    warning("Season ", season, " has no matches yet; loaded ", loaded_season,
            " instead.", call. = FALSE)
  }

  latest <- latest %>%
    mutate(across(everything(), as.character)) %>%
    filter(!is.na(HomeGoals), !is.na(AwayGoals),
           HomeGoals != "NA", AwayGoals != "NA")

  # Align columns to the cache schema (cache may be an empty seed).
  cols <- union(names(cache), names(latest))
  cache  <- .fill_cols(cache, cols)
  latest <- .fill_cols(latest, cols)

  new_rows <- anti_join(latest, cache, by = "MatchURL")
  updated <- bind_rows(cache, new_rows) %>%
    distinct(MatchURL, .keep_all = TRUE)

  readr::write_csv(updated, .cache_path())
  writeLines(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), .stamp_path())

  attr(updated, "new_n") <- nrow(new_rows)
  attr(updated, "season") <- loaded_season
  updated
}

.fill_cols <- function(df, cols) {
  missing <- setdiff(cols, names(df))
  for (m in missing) df[[m]] <- NA_character_
  df[cols]
}

#' Load the current season's matches from the cache.
#'
#' @param refresh if TRUE, hit fbref first and merge new matches into the cache.
#' @param season  requested season end year. If a refresh falls back to an
#'   earlier season (because the requested one isn't published yet), the data
#'   returned -- and attr "season" -- reflect the season actually loaded.
#' @return a character-typed data frame of played matches for one season, with
#'   attrs "updated" (POSIXct/NA), "new_n" (matches added this call) and
#'   "season" (the season the rows belong to).
load_match_data <- function(refresh = FALSE, season = current_season_end_year()) {
  cache <- if (file.exists(.cache_path())) .read_results(.cache_path()) else .empty_results()

  new_n <- 0L
  eff_season <- as.integer(season)
  if (refresh) {
    cache <- refresh_current_season(cache, season)
    new_n <- attr(cache, "new_n") %||% 0L
    s <- attr(cache, "season")
    if (!is.null(s) && !is.na(s)) eff_season <- as.integer(s)
  }

  current <- cache %>%
    mutate(Season_End_Year = suppressWarnings(as.integer(Season_End_Year))) %>%
    filter(!is.na(Season_End_Year), Season_End_Year == eff_season)

  attr(current, "updated") <- .cache_updated()
  attr(current, "new_n") <- new_n
  attr(current, "season") <- eff_season
  current
}


.cache_updated <- function() {
  if (file.exists(.stamp_path())) {
    as.POSIXct(readLines(.stamp_path(), n = 1), tz = "")
  } else {
    NA   # never successfully refreshed (seed file mtime is not a refresh)
  }
}

#' team -> logo URL lookup.
load_team_logos <- function() {
  if (!file.exists(.logos_path())) {
    return(tibble::tibble(Team = character(), logo_id = character(), logo_url = character()))
  }
  readr::read_csv(.logos_path(), col_types = cols(.default = col_character()),
                  progress = FALSE) %>%
    mutate(logo_url = paste0(FOTMOB_LOGO_BASE, logo_id, ".png"))
}

#' Past-season final league tables. Used only to fit the relative-position
#' regression (R/transform.R) -- never for display. Returns NULL if absent.
load_past_seasons <- function() {
  if (!file.exists(.past_path())) return(NULL)
  readr::read_csv(.past_path(), show_col_types = FALSE, progress = FALSE)
}
