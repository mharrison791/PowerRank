# app.R -- PowerRank Shiny app
# ----------------------------------------------------------------------------
# Premier League power rankings from fbref match data -- CURRENT SEASON ONLY.
#
#   * The season's matches are cached in data/current_season_cache.csv.
#   * "Refresh current season" pulls the season from the worldfootballR data
#     mirror (fbref blocks direct scraping) and appends only new matches.
#   * Until every team has played at least MIN_MATCHES_PER_TEAM matches, the app
#     shows a notice instead of a table.
#   * data/epl_past_seasons.csv is used only to fit the relative-position model.
#
# Run with:  shiny::runApp()   (from the repo root)
# Helper functions live in R/ and are auto-sourced by Shiny.
# ----------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(dplyr)
  library(reactable)
  library(ggplot2)
})

DEFAULT_FORM_GAMES <- 6

# The tabbed content, shown once there's enough data.
rankings_tabs <- function() {
  navset_tab(
    nav_panel(
      "Power Rankings",
      card(
        full_screen = TRUE,
        card_header("Ranked by combined form over the selected window"),
        reactable::reactableOutput("ranking_table"),
        card_footer(
          class = "d-flex justify-content-between align-items-center",
          tags$span(class = "text-muted small",
                    "Table by Matt Harrison with {reactablefmtr} • Data: fbref.com"),
          downloadButton("download_csv", "Download rankings (CSV)")
        )
      )
    ),
    nav_panel(
      "Team Profile",
      layout_column_wrap(
        width = 1,
        card(
          card_header(uiOutput("team_heading")),
          reactable::reactableOutput("team_table")
        ),
        card(
          full_screen = TRUE,
          card_header("Percentile profile (current form window)"),
          plotOutput("team_plot", height = "380px")
        )
      )
    ),
    nav_panel(
      "Cumulative xG",
      card(full_screen = TRUE,
           card_header("Cumulative goals vs expected goals this season"),
           plotOutput("cum_plot", height = "720px"))
    )
  )
}

ui <- page_sidebar(
  title = "Premier League Power Rankings",
  theme = bs_theme(version = 5, bootswatch = "flatly"),

  sidebar = sidebar(
    width = 320,
    actionButton("refresh", "Refresh current season", class = "btn-primary",
                 icon = icon("rotate")),
    helpText("Pulls this season from the worldfootballR data mirror and caches",
             "only matches that aren't already stored."),
    hr(),
    sliderInput("n_games", "Form window (games per team)",
                min = 3, max = 10, value = DEFAULT_FORM_GAMES, step = 1),
    numericInput("season", "Season (end year)",
                 value = current_season_end_year(),
                 min = 2018, max = current_season_end_year() + 1, step = 1),
    selectInput("team", "Team (Profile tab)", choices = NULL),
    hr(),
    uiOutput("data_status"),
    tags$p(class = "text-muted small mt-3",
           "Source: fbref.com via the worldfootballR data mirror",
           "(updated every few days, not live)")
  ),

  uiOutput("body")
)

server <- function(input, output, session) {

  quiet_load <- function(refresh, season = current_season_end_year()) {
    msgs <- character()
    res <- withCallingHandlers(
      load_match_data(refresh = refresh, season = season),
      warning = function(w) {
        msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning")
      }
    )
    attr(res, "msgs") <- msgs
    res
  }

  match_data <- reactiveVal(isolate(quiet_load(refresh = FALSE)))

  season <- reactive({
    s <- suppressWarnings(as.integer(input$season))
    if (is.na(s)) current_season_end_year() else s
  })

  observeEvent(input$refresh, {
    res <- withProgress(message = "Loading match data…", value = 0.5, {
      quiet_load(refresh = TRUE, season = season())
    })
    match_data(res)
    loaded <- attr(res, "season") %||% season()
    if (!is.na(loaded) && loaded != season()) {
      updateNumericInput(session, "season", value = loaded)
    }
    msgs <- attr(res, "msgs")
    if (length(msgs)) {
      showNotification(paste(msgs, collapse = "\n"), type = "warning", duration = 12)
    } else {
      n <- attr(res, "new_n") %||% 0L
      showNotification(
        sprintf("Season %s: added %d new match%s.", loaded, n,
                if (n == 1) "" else "es"),
        type = "message"
      )
    }
  })

  table_ready <- reactive(enough_for_table(match_data()))

  rankings <- reactive({
    req(table_ready())
    build_power_rankings(match_data(), n_games = input$n_games)
  })

  team_rows <- reactive({
    req(table_ready())
    team_match_rows(match_data())
  })

  observeEvent(rankings(), {
    teams <- sort(rankings()$Team)
    sel <- if (!is.null(input$team) && input$team %in% teams) input$team else teams[1]
    updateSelectInput(session, "team", choices = teams, selected = sel)
  })

  # ---- main body: table tabs, or a "not enough matches" notice --------------
  output$body <- renderUI({
    if (table_ready()) rankings_tabs()
    else div(
      class = "alert alert-warning m-3 p-4", role = "alert",
      tags$h4(class = "alert-heading",
              icon("triangle-exclamation"), " Not enough matches played yet"),
      tags$p(sprintf(
        paste("A ranking table isn't shown until every team has played at",
              "least %d matches this season."),
        MIN_MATCHES_PER_TEAM)),
      tags$hr(),
      tags$p(class = "mb-0", textOutput("gate_detail", inline = TRUE))
    )
  })

  output$gate_detail <- renderText({
    mpt <- matches_per_team(match_data())
    if (!length(mpt)) {
      "No current-season match data yet - click “Refresh current season”."
    } else {
      sprintf("So far %d team%s played; fewest matches by any team: %d.",
              length(mpt), if (length(mpt) == 1) " has" else "s have", min(mpt))
    }
  })

  output$data_status <- renderUI({
    md <- match_data()
    updated <- attr(md, "updated")
    mpt <- matches_per_team(md)
    tagList(
      tags$div(tags$strong("Season: "),
               sprintf("%d-%02d", season() - 1, season() %% 100)),
      tags$div(tags$strong("Matches cached: "), nrow(md)),
      tags$div(tags$strong("Min matches / team: "),
               if (length(mpt)) min(mpt) else 0),
      tags$div(
        tags$strong("Last refresh: "),
        if (inherits(updated, "POSIXct") && !is.na(updated))
          format(updated, "%d %b %Y %H:%M") else "never"
      )
    )
  })

  output$ranking_table <- reactable::renderReactable(power_ranking_reactable(rankings()))

  output$download_csv <- downloadHandler(
    filename = function() sprintf("power_rankings_%s.csv", Sys.Date()),
    content = function(file) readr::write_csv(power_ranking_export(rankings()), file)
  )

  team_long <- reactive({
    req(input$team)
    team_percentile_long(rankings(), team = input$team)
  })

  output$team_heading <- renderUI({
    req(input$team)
    row <- dplyr::filter(load_team_logos(), Team == input$team)
    crest <- if (nrow(row) && !is.na(row$logo_url[1]))
      tags$img(src = row$logo_url[1], height = "28", class = "me-2", alt = input$team)
    tagList(crest, input$team)
  })

  output$team_table <- reactable::renderReactable(team_profile_reactable(team_long()))
  output$team_plot <- renderPlot(team_profile_plot(team_long()))
  output$cum_plot <- renderPlot(cumulative_xg_plot(team_rows()))
}

shinyApp(ui, server)
