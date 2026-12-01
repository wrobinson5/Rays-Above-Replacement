library(shiny)
library(dplyr)
library(tidyr)
library(DT)

metrics <- c("All metrics" = "Overall+", "Velocity" = "Velo+",
             "Spin rate" = "Spin rate+", "IVB" = "IVB+", "HB" = "HB+")

team_names <- c(
  "Arizona Diamondbacks" = "Diamondbacks", "Atlanta Braves" = "Braves",
  "Baltimore Orioles" = "Orioles", "Boston Red Sox" = "Red Sox",
  "Chicago Cubs" = "Cubs", "Chicago White Sox" = "White Sox",
  "Cincinnati Reds" = "Reds", "Cleveland Guardians" = "Guardians",
  "Colorado Rockies" = "Rockies", "Detroit Tigers" = "Tigers",
  "Houston Astros" = "Astros", "Kansas City Royals" = "Royals",
  "Los Angeles Angels" = "Angels", "Los Angeles Dodgers" = "Dodgers",
  "Miami Marlins" = "Marlins", "Milwaukee Brewers" = "Brewers",
  "Minnesota Twins" = "Twins", "New York Mets" = "Mets",
  "New York Yankees" = "Yankees", "Oakland Athletics" = "Athletics",
  "Philadelphia Phillies" = "Phillies", "Pittsburgh Pirates" = "Pirates",
  "San Diego Padres" = "Padres", "San Francisco Giants" = "Giants",
  "Seattle Mariners" = "Mariners", "St. Louis Cardinals" = "Cardinals",
  "Tampa Bay Rays" = "Rays", "Texas Rangers" = "Rangers",
  "Toronto Blue Jays" = "Blue Jays", "Washington Nationals" = "Nationals"
)

empty_teams <- tibble(pitcher = character(), year = character(), pitcher_team = character())

# reuse the team lookup, rebuilding it only when the pitch data changes
read_teams <- function() {
  source <- "pitches_all.rds"
  cache <- "pitcher_teams.rds"
  d <- NULL
  note <- character()

  current <- file.exists(cache)
  if (current && file.exists(source)) {
    current <- file.info(cache)$mtime >= file.info(source)$mtime
  }

  if (isTRUE(current)) {
    d <- tryCatch(readRDS(cache), error = function(e) NULL)
    if (!is.data.frame(d) || !all(c("pitcher", "year", "pitcher_team") %in% names(d))) d <- NULL
  }

  if (is.null(d)) {
    pitches <- tryCatch(readRDS(source), error = function(e) NULL)
    if (!is.data.frame(pitches) ||
        !all(c("pitcher", "season", "pitcher_team") %in% names(pitches))) {
      return(list(data = empty_teams, note = "Team information could not be loaded from pitches_all.rds"))
    }

    d <- pitches |>
      transmute(pitcher = as.character(pitcher), year = as.character(season),
                pitcher_team = trimws(as.character(pitcher_team))) |>
      distinct() |>
      filter(!is.na(pitcher_team), nzchar(pitcher_team))

    rm(pitches)
    tryCatch(saveRDS(d, cache), error = function(e) {
      note <<- "Teams loaded, but the lookup could not be saved"
    })
  }

  d <- d |>
    mutate(pitcher = as.character(pitcher), year = as.character(year),
           pitcher_team = as.character(pitcher_team)) |>
    separate_rows(pitcher_team, sep = "/") |>
    mutate(pitcher_team = trimws(pitcher_team),
           pitcher_team = coalesce(unname(team_names[pitcher_team]), pitcher_team)) |>
    filter(!is.na(pitcher_team), nzchar(pitcher_team)) |>
    distinct(pitcher, year, pitcher_team) |>
    group_by(pitcher, year) |>
    summarise(pitcher_team = paste(sort(unique(pitcher_team)), collapse = "/"), .groups = "drop")

  list(data = d, note = note)
}

read_scores <- function(role, method) {
  path <- paste0(role, if (method == "Absolute value") "_absolute" else "", "_consistency_scores.rds")
  empty <- tibble(pitcher = character(), year = character(), pitch = character(),
                  metric = character(), consistency_plus = double())
  d <- tryCatch(readRDS(path), error = function(e) NULL)
  required <- c("pitcher", "year", "scope", "pitch_type", "metric", "consistency_plus")

  if (!is.data.frame(d) || !all(required %in% names(d))) {
    return(list(data = empty, note = paste("Missing or invalid score file:", path)))
  }
  if (!is.numeric(d$consistency_plus)) {
    return(list(data = empty, note = "consistency_plus must be numeric"))
  }
  if ("role" %in% names(d) && any(!is.na(d$role) & as.character(d$role) != role)) {
    return(list(data = empty, note = paste("Wrong pitcher role in", path)))
  }

  d <- d |>
    transmute(pitcher = as.character(pitcher), year = as.character(year),
              pitch = if_else(scope == "Overall", "Overall arsenal", as.character(pitch_type)),
              metric = as.character(metric), consistency_plus) |>
    filter(year %in% as.character(2023:2025), metric %in% names(metrics))

  if (anyDuplicated(d[c("pitcher", "year", "pitch", "metric")])) {
    return(list(data = empty, note = paste("Duplicate rating rows in", path)))
  }
  list(data = d, note = character())
}

score_cache <- new.env(parent = emptyenv())

# switching filters uses saved scores rather than refitting models
cached_scores <- function(role, method) {
  key <- paste(role, method, sep = "_")
  if (!exists(key, envir = score_cache, inherits = FALSE)) {
    assign(key, read_scores(role, method), envir = score_cache)
  }
  get(key, envir = score_cache, inherits = FALSE)
}

ui <- fluidPage(
  tags$head(
    tags$title("Consistency+"),
    tags$style(HTML('
      body {background:#f2f5f9;color:#172b45;font-family:Arial,sans-serif;}
      .container-fluid {max-width:1500px;padding:24px;}
      .hero {background:#102c46;color:white;padding:25px 30px;
        border-radius:14px;margin-bottom:20px;border-left:6px solid #2dc7a5;}
      .hero h1 {margin:0 0 8px;font-weight:700;}
      .hero p {color:#c4d4e4;margin:0;}
      .well,.panel-box,.stat {background:white;border:1px solid #e0e7ee;border-radius:12px;}
      .well,.panel-box {padding:20px;}
      .cards {display:grid;grid-template-columns:repeat(3,1fr);gap:14px;margin-bottom:20px;}
      .stat {padding:18px;}
      .stat strong {display:block;font-size:28px;}
      .stat span,.help-note {color:#60748a;font-size:12px;}
      .help-note {line-height:1.6;margin-top:15px;}
      .control-label {color:#52667c;margin-top:8px;}
      .btn {border-radius:7px;}
      .btn-primary {background:#126b80;border-color:#126b80;}
      .notice {background:#fff5dc;border-radius:8px;padding:12px;margin-bottom:15px;}
      table.dataTable thead th {background:#edf3f7;color:#183c56;}
      @media(max-width:768px){.container-fluid{padding:12px}.cards{gap:7px}.stat{padding:10px}}
    '))
  ),

  div(class = "hero", h1("Consistency+"),
      p("Explore pitcher ratings by method, role, season, team and pitch")),

  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons("method", "Consistency method", c("Signed", "Absolute value"), inline = TRUE),
      radioButtons("role", "Pitcher role", c("Starters" = "SP", "Relievers" = "RP"), inline = TRUE),
      selectizeInput("years", "Seasons", 2023:2025, selected = 2023:2025, multiple = TRUE),
      selectizeInput("selected_teams", "Teams (empty = all)", choices = NULL, multiple = TRUE),
      selectizeInput("pitches", "Pitch / arsenal", "Overall arsenal", selected = "Overall arsenal", multiple = TRUE),
      selectizeInput("metrics", "Rating columns", setNames(names(metrics), unname(metrics)),
                     selected = names(metrics), multiple = TRUE),
      selectizeInput("players", "Players (empty = all)", choices = NULL, multiple = TRUE),
      selectInput("rank_metric", "Sort by", setNames(names(metrics), unname(metrics))),
      radioButtons("direction", "Order", c("Highest first" = "high", "Lowest first" = "low"), inline = TRUE),
      actionButton("reload", "Reload saved scores", class = "btn-primary"),
      hr(),
      downloadButton("download", "Download filtered CSV"),
      uiOutput("method_note"),
      p(class = "help-note", "100 is the qualifying seasonal average. Filters do not recalculate scores.")
    ),

    mainPanel(width = 9,
      uiOutput("status"),
      uiOutput("summary"),
      div(class = "panel-box", DTOutput("leaderboard")),
      p(class = "help-note",
        "Rank follows the selected Sort by metric and filters. Multiple teams are separated by /.
        Team filters include the player's full-season rating, not a separate team-stint score.")
    )
  )
)

server <- function(input, output, session) {
  teams <- reactiveVal(list(data = empty_teams, note = "Loading team information..."))
  refresh <- reactiveVal(0L)

  session$onFlushed(function() {
    withProgress(message = "Loading team information", value = 0.2, {
      teams(read_teams())
      incProgress(0.8)
    })
  }, once = TRUE)

  observeEvent(input$reload, {
    rm(list = ls(envir = score_cache), envir = score_cache)
    withProgress(message = "Refreshing saved data", value = 0.2, {
      teams(read_teams())
      refresh(refresh() + 1L)
      incProgress(0.8)
    })
  })

  saved <- reactive({
    refresh()
    cached_scores(input$role, input$method)
  })

  observe({
    d <- saved()$data
    choices <- c("Overall arsenal", sort(setdiff(unique(d$pitch), "Overall arsenal")))
    keep <- intersect(isolate(input$pitches), choices)
    updateSelectizeInput(session, "pitches", choices = choices,
                         selected = if (length(keep)) keep else "Overall arsenal")

    players <- sort(unique(d$pitcher))
    updateSelectizeInput(session, "players", choices = players,
                         selected = intersect(isolate(input$players), players), server = TRUE)
  })

  # split combined team labels so a traded player matches either team
  team_membership <- reactive({
    teams()$data |>
      separate_rows(pitcher_team, sep = "/") |>
      distinct(pitcher, year, pitcher_team)
  })

  observe({
    choices <- sort(unique(team_membership()$pitcher_team))
    updateSelectizeInput(session, "selected_teams", choices = choices,
                         selected = intersect(isolate(input$selected_teams), choices))
  })

  observeEvent(input$metrics, {
    choices <- names(metrics)[names(metrics) %in% input$metrics]
    current <- isolate(input$rank_metric)
    selected <- if (length(current) == 1 && current %in% choices) {
      current
    } else if (length(choices)) {
      choices[1]
    } else {
      character()
    }

    updateSelectInput(session, "rank_metric",
                      choices = setNames(choices, unname(metrics[choices])), selected = selected)
  }, ignoreNULL = FALSE)

  filtered <- reactive({
    d <- saved()$data |>
      filter(year %in% input$years, pitch %in% input$pitches, metric %in% input$metrics) |>
      left_join(teams()$data, by = c("pitcher", "year"), relationship = "many-to-one") |>
      mutate(pitcher_team = replace_na(pitcher_team, "Unknown"))

    if (length(input$selected_teams)) {
      matching <- team_membership() |>
        filter(pitcher_team %in% input$selected_teams) |>
        distinct(pitcher, year)
      d <- d |> semi_join(matching, by = c("pitcher", "year"))
    }

    if (length(input$players)) d <- d |> filter(pitcher %in% input$players)
    d
  })

  output$method_note <- renderUI({
    text <- if (input$method == "Signed") {
      "Signed scores reward more positive slopes; numerical increases do not always mean better pitch quality."
    } else {
      "Absolute-value scores reward smaller changes in either direction."
    }
    p(class = "help-note", text)
  })

  output$status <- renderUI({
    notes <- c(saved()$note, teams()$note)
    if (length(notes)) div(class = "notice", tags$ul(lapply(notes, tags$li)))
  })

  output$summary <- renderUI({
    d <- filtered() |> filter(is.finite(consistency_plus))
    card <- function(value, label) {
      div(class = "stat", strong(format(value, big.mark = ",", trim = TRUE)), span(label))
    }

    div(class = "cards",
        card(n_distinct(d$pitcher), "Players with ratings"),
        card(nrow(distinct(d, pitcher, year)), "Player-seasons"),
        card(nrow(distinct(d, pitcher, year, pitch)), "Player-season profiles"))
  })

  table_data <- reactive({
    d <- filtered()
    validate(
      need(length(input$metrics) > 0, "Select at least one rating column."),
      need(nrow(d) > 0, "No matching results. Check your filters and saved score files.")
    )

    columns <- names(metrics)[names(metrics) %in% input$metrics]
    wide <- d |>
      select(pitcher, pitcher_team, year, pitch, metric, consistency_plus) |>
      pivot_wider(names_from = metric, values_from = consistency_plus)

    for (m in setdiff(columns, names(wide))) wide[[m]] <- NA_real_

    sort_metric <- input$rank_metric
    if (length(sort_metric) != 1 || !sort_metric %in% columns) sort_metric <- columns[1]

    score <- wide[[sort_metric]]
    wide <- wide[order(if (input$direction == "high") -score else score,
                       wide$pitcher, wide$year, wide$pitch, na.last = TRUE), ]

    # number the filtered list after applying the chosen order
    wide <- wide |>
      mutate(Rank = row_number()) |>
      select(Rank, pitcher, pitcher_team, year, pitch, all_of(columns))

    names(wide) <- c("Rank", "Player", "Pitcher team", "Season",
                     "Pitch / arsenal", unname(metrics[columns]))
    wide
  })

  output$leaderboard <- renderDT({
    d <- table_data()
    columns <- intersect(unname(metrics), names(d))

    datatable(d, rownames = FALSE, selection = "none", class = "stripe hover compact",
      options = list(
        pageLength = 20, lengthMenu = c(10, 20, 50, 100), scrollX = TRUE,
        order = list(list(0, "asc")),
        language = list(search = "Find player:", emptyTable = "No ratings available")
      )) |>
      formatRound(columns = columns, digits = 1) |>
      formatStyle(columns = columns, fontWeight = "600",
        backgroundColor = styleInterval(c(90, 100, 110),
                                         c("#fce5e5", "#fff2df", "#e6f3f2", "#c6e9df")))
  }, server = TRUE)

  output$download <- downloadHandler(
    filename = function() {
      paste0("consistency_", input$role, "_",
             gsub(" ", "_", tolower(input$method)), "_", Sys.Date(), ".csv")
    },
    content = function(file) write.csv(table_data(), file, row.names = FALSE, na = "")
  )
}

shinyApp(ui, server)