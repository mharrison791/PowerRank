# PowerRank

A Shiny app that ranks Premier League teams by recent form, using match results
and expected-goals data originating from [fbref.com](https://fbref.com).

Data is pulled via [`worldfootballR`](https://jaseziv.github.io/worldfootballR/)'s
`load_match_results()`, which reads a **pre-scraped GitHub mirror** rather than
hitting fbref directly — fbref blocks scrapers with HTTP 403. The mirror is
refreshed by its maintainer every few days, so it is not real-time.

**The app shows the current season only.** Until every team has played at least
5 matches, it shows a notice instead of a table.

## Running the app

```r
# from the repo root
shiny::runApp()
```

Requires: `shiny`, `bslib`, `tidyverse` (`dplyr`, `tidyr`, `readr`, `ggplot2`),
`lubridate`, `reactable`, `reactablefmtr`, `scales`, `worldfootballR`.

On a fresh clone the match cache is empty, so the app opens on the
"not enough matches yet" notice. Click **Refresh current season** to pull this
season's matches from fbref.

## How data loading works

| File | Role | Refreshed? |
|------|------|-----------|
| `data/current_season_cache.csv` | The current season's matches — the only data shown | On **Refresh**: only matches whose `MatchURL` isn't already in the cache are appended |
| `data/current_season_cache.updated` | Timestamp of the last successful refresh | Written on each refresh (git-ignored) |
| `data/team_logos.csv` | Team name → fotmob logo id | Manual — add a row when a newly promoted club appears |
| `data/epl_past_seasons.csv` | ~20 seasons of final tables | Model inputs only, **never displayed**; regenerate with `data-raw/get_past_seasons.R` |

Actual league position (`Rk`, in the downloadable CSV) is computed from the
cached matches — no extra request.

The sidebar **Season (end year)** picks which season to pull and show (e.g.
`2026` = the 2025-26 season). It defaults to the current season; if the mirror
has no played matches for it yet, the refresh steps back a year (up to three)
and the selector updates to the season it actually loaded.

If the mirror is unreachable, the refresh is a no-op: a warning is shown and the
app keeps serving whatever is already cached.

## Layout

```
app.R                    Shiny UI + server
R/
  data.R                 load_match_data(), refresh_current_season(), season helpers
  transform.R            the ranking pipeline as pure functions; fits the form
                         model from data/epl_past_seasons.csv; the "enough
                         matches?" gate (MIN_MATCHES_PER_TEAM)
  table.R                reactable tables + ggplot charts
data/                    cached + model data (see table above)
data-raw/
  build_seed_data.R         regenerates data/team_logos.csv + the empty cache seed
  get_past_seasons.R        fits/refreshes the relative-position regressions
  CreateTransformRank.R     original scripts, kept for reference
  GetData.R / GetShotData.R incremental scrapers for advanced stats / shots (not used by the app)
completeresults.csv      source for build_seed_data.R (logo ids)
```

## Rebuilding the seed data

```r
# from the repo root
source("data-raw/build_seed_data.R")
```

Regenerates `data/team_logos.csv` and, if missing, an empty
`data/current_season_cache.csv`.

## The power ranking

For each team the app aggregates their most recent *N* games (default 6,
adjustable in the sidebar) into eight metrics — goals for/against, xG for/against,
points, goal difference, xG difference, and a goals-minus-xG "differential" —
ranks the league on each, and sums those ranks into a single `Power_Calc`; the
final **Power Ranking** ranks teams by that sum.

Two OLS models project a league finishing position: the **form** model
(`Rk ~ GF + GA + WP`) is fit at startup from `data/epl_past_seasons.csv`; the
**season / xG** model (`Rk ~ xG + xGA + WP`) uses frozen coefficients because the
bundled table has no xG columns (see `data-raw/get_past_seasons.R`).
