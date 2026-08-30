# build_seed_data.R
# ----------------------------------------------------------------------------
# One-off / re-runnable prep script for the bundled data/ files:
#
#   data/team_logos.csv            - team name -> fotmob logo id lookup
#   data/current_season_cache.csv  - empty seed (header only) for the
#                                    incrementally grown current-season store
#
# The app shows the current season only; historical match results are no longer
# bundled. Source of truth for the logo ids is completeresults.csv (a transformed
# export kept at the repo root).
#
# data/epl_past_seasons.csv (regression inputs) is maintained separately --
# regenerate it with data-raw/get_past_seasons.R.
# ----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

# Run from the repo root: Rscript data-raw/build_seed_data.R
app_dir <- getwd()
if (!file.exists(file.path(app_dir, "completeresults.csv"))) {
  stop("Run this from the repo root (completeresults.csv not found in ", app_dir, ")")
}
data_dir <- file.path(app_dir, "data")
dir.create(data_dir, showWarnings = FALSE, recursive = TRUE)

RESULTS_COLS <- c(
  "Competition_Name", "Gender", "Country", "Season_End_Year", "Round", "Wk",
  "Day", "Date", "Time", "Home", "HomeGoals", "Home_xG", "Away", "AwayGoals",
  "Away_xG", "Attendance", "Venue", "Referee", "Notes", "MatchURL"
)

raw <- read_csv(file.path(app_dir, "completeresults.csv"), show_col_types = FALSE)

# ---- team_logos.csv ------------------------------------------------------
# Verified team -> fotmob id pairs. Newly promoted clubs won't be here; append
# rows as needed (id = fotmob teamlogo id, from images.fotmob.com/.../teamlogo/).
logos <- raw %>%
  distinct(Team, Ids) %>%
  transmute(Team, logo_id = as.character(Ids)) %>%
  arrange(Team)

extra_logos <- tibble::tribble(
  ~Team,            ~logo_id,
  # "Luton Town",    "8191",
  # "Sheffield Utd", "8657",
  # "Burnley",       "8346",
)

logos <- bind_rows(logos, extra_logos) %>% distinct(Team, .keep_all = TRUE)
write_csv(logos, file.path(data_dir, "team_logos.csv"))
message(sprintf("wrote data/team_logos.csv (%d teams)", nrow(logos)))

# ---- current_season_cache.csv (empty seed) ------------------------------
cache_path <- file.path(data_dir, "current_season_cache.csv")
empty <- as_tibble(matrix(character(), 0, length(RESULTS_COLS),
                          dimnames = list(NULL, RESULTS_COLS)))
if (!file.exists(cache_path)) {
  write_csv(empty, cache_path)
  message("wrote data/current_season_cache.csv (empty seed)")
} else {
  message("data/current_season_cache.csv already exists - left untouched")
}
