# transform.R -- the power-ranking pipeline as pure functions
# ----------------------------------------------------------------------------
# Ported from the old CreateTransformRank.R script. Takes raw match results
# (fb_match_results shape, character-typed) and produces the ranking table and
# the per-team percentile view.
# ----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(lubridate)
})

# Relative-position regression coefficients (predict league finishing position).
#
# The form model, Rk ~ GF + GA + WP, is FIT AT STARTUP from the bundled
# data/epl_past_seasons.csv (~20 seasons of final tables). The frozen values
# below are the last known fit and the fallback if that file is missing.
#
# The season model, Rk ~ xG + xGA + WP, stays frozen: the bundled table has no
# xG columns, so it can't be refit here -- see data-raw/get_past_seasons.R.
RELPOS_FORM_COEF_FROZEN <- c(
  intercept = 14.706, season_gf = -0.038, season_ga = 0.120, wp = -22.299
)
RELPOS_SEASON_COEF <- c(
  intercept = 18.687, season_xg = 0.008, season_xga = 0.052, wp = -29.141
)

#' Fit the form model from bundled past-season league tables; fall back to the
#' frozen coefficients if the data isn't available or usable.
fit_relpos_form_coef <- function() {
  past <- tryCatch(load_past_seasons(), error = function(e) NULL)
  if (is.null(past) || !all(c("Rk", "GF", "GA", "W", "MP") %in% names(past))) {
    return(RELPOS_FORM_COEF_FROZEN)
  }
  past$WP <- past$W / past$MP
  cf <- stats::coef(stats::lm(Rk ~ GF + GA + WP, data = past))
  c(intercept = unname(cf[["(Intercept)"]]), season_gf = unname(cf[["GF"]]),
    season_ga = unname(cf[["GA"]]),          wp        = unname(cf[["WP"]]))
}

# Resolved once when this file is sourced (app working dir = repo root).
RELPOS_FORM_COEF <- fit_relpos_form_coef()

RANKING_METRICS <- c("GF", "GA", "xG", "xGA", "Points", "GD", "xGD", "Differential")

MIN_MATCHES_PER_TEAM <- 5L

#' Matches played per team within a single season's match data.
#' @return named integer vector (team -> games played); empty if no data.
matches_per_team <- function(match_data) {
  if (is.null(match_data) || !nrow(match_data)) return(integer())
  played <- dplyr::filter(match_data,
                          !is.na(HomeGoals), HomeGoals != "NA",
                          !is.na(AwayGoals), AwayGoals != "NA")
  if (!nrow(played)) return(integer())
  c(table(c(played$Home, played$Away)))
}

#' TRUE once at least `min_teams` teams have each played `min_per_team`+ matches.
enough_for_table <- function(match_data, min_per_team = MIN_MATCHES_PER_TEAM,
                             min_teams = 18L) {
  mpt <- matches_per_team(match_data)
  length(mpt) >= min_teams && min(mpt) >= min_per_team
}

#' One row per team per match, with per-team chronological game numbers.
#'
#' @param match_results fb_match_results-shaped data frame (character columns ok)
team_match_rows <- function(match_results) {
  df <- match_results %>%
    mutate(
      Season_End_Year = as.integer(Season_End_Year),
      Wk        = suppressWarnings(as.numeric(Wk)),
      Date      = lubridate::ymd(Date),
      HomeGoals = suppressWarnings(as.numeric(HomeGoals)),
      AwayGoals = suppressWarnings(as.numeric(AwayGoals)),
      Home_xG   = suppressWarnings(as.numeric(Home_xG)),
      Away_xG   = suppressWarnings(as.numeric(Away_xG))
    ) %>%
    filter(!is.na(Wk), !is.na(HomeGoals), !is.na(AwayGoals)) %>%
    arrange(Season_End_Year, Wk, Date)

  long <- df %>%
    pivot_longer(c("Home", "Away"), names_to = "Location", values_to = "Team") %>%
    mutate(
      is_home = Location == "Home",
      Points = case_when(
        is_home  & HomeGoals >  AwayGoals ~ 3,
        !is_home & AwayGoals >  HomeGoals ~ 3,
        HomeGoals == AwayGoals            ~ 1,
        TRUE                              ~ 0
      ),
      Actual_GF  = if_else(is_home, HomeGoals, AwayGoals),
      Actual_GA  = if_else(is_home, AwayGoals, HomeGoals),
      Actual_xG  = if_else(is_home, Home_xG,   Away_xG),
      Actual_xGA = if_else(is_home, Away_xG,   Home_xG),
      Actual_GD  = Actual_GF - Actual_GA,
      x_GD       = Actual_xG - Actual_xGA,
      W          = if_else(Points == 3, 1, 0)
    )

  long %>%
    group_by(Team) %>%
    arrange(Season_End_Year, Wk, Date, .by_group = TRUE) %>%
    mutate(
      game_no     = row_number(),
      rev_game_no = n() - row_number() + 1L,
      cum_GF      = cumsum(Actual_GF),
      cum_xGF     = cumsum(Actual_xG)
    ) %>%
    ungroup()
}

.rank_block <- function(df) {
  df %>%
    mutate(
      Rank_GF           = rank(desc(Total_GF),   ties.method = "min"),
      Rank_GA           = rank(Total_GA,         ties.method = "min"),
      Rank_xG           = rank(desc(Total_xG),   ties.method = "min"),
      Rank_xGA          = rank(Total_xGA,        ties.method = "min"),
      Rank_Points       = rank(desc(Points),     ties.method = "min"),
      Rank_GD           = rank(desc(GD),         ties.method = "min"),
      Rank_xGD          = rank(desc(xGD),        ties.method = "min"),
      Rank_Differential = rank(desc(Differential), ties.method = "min"),
      Power_Calc = Rank_GF + Rank_GA + Rank_xG + Rank_xGA +
                   Rank_Points + Rank_GD + Rank_xGD + Rank_Differential,
      Power_Ranking = rank(Power_Calc, ties.method = "min")
    )
}

#' Aggregate a rolling window of each team's most recent games into a ranking.
#'
#' @param team_rows output of team_match_rows()
#' @param n_games   window size (games per team)
#' @param offset    games to skip from the most recent end (0 = current window,
#'                  1 = the window as it stood one game ago)
form_aggregate <- function(team_rows, n_games = 6, offset = 0L) {
  team_rows %>%
    filter(rev_game_no > offset, rev_game_no <= offset + n_games) %>%
    group_by(Team) %>%
    summarise(
      MP           = n(),
      Total_GF     = sum(Actual_GF),
      Total_GA     = sum(Actual_GA),
      Total_xG     = sum(Actual_xG),
      Total_xGA    = sum(Actual_xGA),
      Points       = sum(Points),
      GD           = sum(Actual_GD),
      xGD          = round(sum(x_GD), 1),
      Differential = sum(Actual_GD - x_GD),
      WP           = sum(W) / n(),
      .groups = "drop"
    ) %>%
    .rank_block() %>%
    mutate(
      Season_GF = (Total_GF / MP) * 38,
      Season_GA = (Total_GA / MP) * 38,
      xPosition_form = round(
        RELPOS_FORM_COEF[["intercept"]] +
          Season_GF * RELPOS_FORM_COEF[["season_gf"]] +
          Season_GA * RELPOS_FORM_COEF[["season_ga"]] +
          WP        * RELPOS_FORM_COEF[["wp"]],
        1
      )
    )
}

#' Whole-history season aggregate -> projected season finishing position.
season_aggregate <- function(team_rows) {
  team_rows %>%
    group_by(Team) %>%
    summarise(
      MP        = n(),
      Total_xG  = sum(Actual_xG),
      Total_xGA = sum(Actual_xGA),
      WP        = sum(W) / n(),
      .groups = "drop"
    ) %>%
    mutate(
      Season_xG  = (Total_xG / MP) * 38,
      Season_xGA = (Total_xGA / MP) * 38,
      xPosition_season = round(
        RELPOS_SEASON_COEF[["intercept"]] +
          Season_xG  * RELPOS_SEASON_COEF[["season_xg"]] +
          Season_xGA * RELPOS_SEASON_COEF[["season_xga"]] +
          WP         * RELPOS_SEASON_COEF[["wp"]],
        1
      )
    ) %>%
    select(Team, xPosition_season)
}

#' Actual league standings (Team, Rk) computed from every played match in the
#' data -- points, then goal difference, then goals for. No network call.
league_standings <- function(team_rows) {
  if (!nrow(team_rows)) return(tibble::tibble(Team = character(), Rk = integer()))
  team_rows %>%
    group_by(Team) %>%
    summarise(Pts = sum(Points), GDiff = sum(Actual_GD), GFor = sum(Actual_GF),
              .groups = "drop") %>%
    arrange(desc(Pts), desc(GDiff), desc(GFor)) %>%
    mutate(Rk = row_number()) %>%
    select(Team, Rk)
}

#' Build the full power-ranking table.
#'
#' @param match_data one season of fb_match_results-shaped rows
#' @param n_games    form window (games per team)
build_power_rankings <- function(match_data, n_games = 6) {
  rows <- team_match_rows(match_data)

  current <- form_aggregate(rows, n_games, offset = 0L)
  previous <- form_aggregate(rows, n_games, offset = 1L) %>%
    select(Team, Prev_Power_Ranking = Power_Ranking)

  current %>%
    left_join(previous, by = "Team") %>%
    left_join(season_aggregate(rows), by = "Team") %>%
    left_join(league_standings(rows), by = "Team") %>%
    mutate(Change = Prev_Power_Ranking - Power_Ranking) %>%
    left_join(load_team_logos(), by = "Team") %>%
    arrange(Power_Ranking)
}

#' Long team/dimension frame (metric + within-league percentile) for the
#' team-profile view.
team_percentile_long <- function(power_rankings, team = NULL) {
  pct <- function(x) rank(x) / length(x)

  scored <- power_rankings %>%
    transmute(
      Team,
      `Goals For`               = Total_GF,
      `Goals Against`           = Total_GA,
      `Expected Goals For`      = Total_xG,
      `Expected Goals Against`  = Total_xGA,
      `Points`                  = Points,
      `Goal Difference`         = GD,
      `Expected Goal Difference` = xGD,
      `Differential`            = Differential
    )

  metrics <- scored %>%
    pivot_longer(-Team, names_to = "Dimension", values_to = "Metric")

  percentiles <- power_rankings %>%
    transmute(
      Team,
      `Goals For`               = pct(Total_GF),
      `Goals Against`           = pct(desc(Total_GA)),
      `Expected Goals For`      = pct(Total_xG),
      `Expected Goals Against`  = pct(desc(Total_xGA)),
      `Points`                  = pct(Points),
      `Goal Difference`         = pct(GD),
      `Expected Goal Difference` = pct(xGD),
      `Differential`            = pct(Differential)
    ) %>%
    pivot_longer(-Team, names_to = "Dimension", values_to = "Percentile")

  out <- metrics %>%
    left_join(percentiles, by = c("Team", "Dimension")) %>%
    mutate(Dimension = factor(Dimension, levels = unique(Dimension)))

  if (!is.null(team)) out <- filter(out, Team == team)
  out
}
