# table.R -- reactable tables and the profile plot
# ----------------------------------------------------------------------------
# Ported from CreateTransformRank.R. These build display objects only; the app
# renders them live (no save_reactable_test / webshot2 here).
# ----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(reactable)
  library(reactablefmtr)
  library(scales)
})

POWERRANK_PAL     <- c("#540202", "#AB3131", "#EDE0A6", "#799163", "#507B58")
POWERRANK_PAL_REV <- rev(POWERRANK_PAL)

#' Prepare the arranged, display-ready frame behind the power-ranking table.
power_ranking_display <- function(power_rankings) {
  power_rankings %>%
    mutate(Change = paste0("(", ifelse(is.na(Change), 0, Change), ")")) %>%
    select(
      Power_Ranking, Change, logo_url, Team, Points,
      Total_GF, Total_xG, Total_GA, Total_xGA, GD, xGD, Differential,
      xPosition_form, xPosition_season
    ) %>%
    arrange(Power_Ranking)
}

#' Tidy frame for the CSV download: the table columns plus actual league
#' position and previous-week power rank, no image URLs.
power_ranking_export <- function(power_rankings) {
  power_rankings %>%
    arrange(Power_Ranking) %>%
    select(
      Power_Ranking, Prev_Power_Ranking, Change, League_Position = Rk, Team,
      Points, Total_GF, Total_xG, Total_GA, Total_xGA, GD, xGD, Differential,
      xPosition_form, xPosition_season
    )
}

#' The main power-ranking reactable.
power_ranking_reactable <- function(power_rankings,
                                    pal = POWERRANK_PAL, pal_rev = POWERRANK_PAL_REV) {
  df <- power_ranking_display(power_rankings)

  reactable(
    df,
    theme = fivethirtyeight(header_font_size = 10),
    pagination = FALSE,
    columnGroups = list(
      colGroup(name = "Actual",   columns = c("Total_GF", "Total_GA", "GD")),
      colGroup(name = "Expected", columns = c("Total_xG", "Total_xGA", "xGD")),
      colGroup(name = "Relative Performance",
               columns = c("xPosition_form", "xPosition_season"))
    ),
    columns = list(
      Power_Ranking = colDef(
        name = "Power Rank (Change)", align = "center", maxWidth = 100,
        cell = merge_column(df, "Change", merged_position = "right")
      ),
      Change = colDef(show = FALSE),
      logo_url = colDef(name = "", maxWidth = 60,
                        cell = embed_img(height = 20, width = 20)),
      Team = colDef(name = "", align = "center", maxWidth = 150),
      Points = colDef(name = "Points", maxWidth = 60, align = "center",
                      style = color_scales(df, colors = pal)),
      Total_GF = colDef(name = "GF", maxWidth = 60, align = "center",
                        style = color_scales(df, colors = pal)),
      Total_xG = colDef(name = "GF", maxWidth = 60, align = "center",
                        style = color_scales(df, colors = pal)),
      Total_GA = colDef(name = "GA", maxWidth = 60, align = "center",
                        style = color_scales(df, colors = pal_rev)),
      Total_xGA = colDef(name = "GA", maxWidth = 60, align = "center",
                         style = color_scales(df, colors = pal_rev)),
      GD = colDef(name = "GD", maxWidth = 60, align = "center",
                  style = color_scales(df, colors = pal)),
      xGD = colDef(name = "GD", maxWidth = 60, align = "center",
                   style = color_scales(df, colors = pal)),
      Differential = colDef(
        name = "Goal Differential", maxWidth = 125, align = "center",
        cell = data_bars(df, text_position = "outside-end", fill_color = pal,
                         number_fmt = number_format(accuracy = 0.1))
      ),
      xPosition_form = colDef(name = "Relative Position", maxWidth = 100,
                              align = "center",
                              style = color_scales(df, colors = pal_rev)),
      xPosition_season = colDef(name = "Season Expectation", maxWidth = 100,
                                align = "center",
                                style = color_scales(df, colors = pal_rev))
    )
  )
}

#' Per-team percentile reactable.
team_profile_reactable <- function(team_long, pal = POWERRANK_PAL) {
  reactable(
    team_long %>% select(Team, Dimension, Metric, Percentile),
    theme = fivethirtyeight(header_font_size = 10),
    pagination = FALSE,
    columns = list(
      Team = colDef(show = FALSE),
      Dimension = colDef(maxWidth = 200, name = ""),
      Metric = colDef(maxWidth = 70, name = "Total", align = "center",
                      format = colFormat(digits = 1)),
      Percentile = colDef(
        name = "Percentile",
        cell = data_bars(team_long, text_position = "inside-end",
                         number_fmt = scales::percent, fill_color = pal,
                         max_value = 1)
      )
    )
  )
}

#' Per-team percentile bar chart.
team_profile_plot <- function(team_long) {
  ggplot(team_long, aes(x = Dimension, y = Percentile)) +
    geom_col(fill = "#507B58") +
    geom_text(aes(label = scales::number(Metric, accuracy = 0.1)),
              hjust = -0.15, colour = "black", size = 3.5) +
    scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1.08),
                       breaks = c(0, 0.25, 0.5, 0.75, 1)) +
    coord_flip() +
    labs(x = NULL, y = "Percentile within league") +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank())
}

#' Cumulative goals vs expected goals, faceted by team.
cumulative_xg_plot <- function(team_rows) {
  ggplot(team_rows, aes(x = game_no, group = 1)) +
    geom_line(aes(y = cum_GF, colour = "Goals")) +
    geom_line(aes(y = cum_xGF, colour = "Expected goals")) +
    facet_wrap(~ Team) +
    scale_colour_manual(values = c("Goals" = "#EDE0A6",
                                   "Expected goals" = "#507B58")) +
    labs(x = "Game", y = "Cumulative", colour = NULL) +
    theme_dark() +
    theme(legend.position = "top")
}
