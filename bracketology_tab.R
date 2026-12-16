# bracketology_tab.R  --  drop-in Shiny module for the Bracketology tab (only needs shiny + readr + jsonlite)
#
#   source("bracketology_tab.R")                       # near the top of app.R
#   bracketology_ui("bracket")                         # a tab, placed right after "Today's Games"
#   bracketology_server("bracket")                     # once, inside server()
#
# It downloads the files from data/bracketology/ on GitHub and re-checks every 30 minutes.

library(shiny)

BRACKET_BASE <- getOption("bracket_base",
  "https://raw.githubusercontent.com/Crice1620/March_Madness_Sim/main/data/bracketology/")

bracketology_ui <- function(id, title = "Bracketology") {
  ns <- NS(id)
  tabPanel(title, value = "bracketology",
    tags$style(HTML("
      .bk-region{border:1px solid #ddd;border-radius:8px;padding:8px 10px;margin-bottom:14px;background:#fff}
      .bk-region h4{margin:0 0 6px 0;font-weight:700}
      .bk-row{display:flex;align-items:center;gap:6px;padding:2px 0;font-size:13px;border-bottom:1px solid #f2f2f2}
      .bk-seed{width:20px;text-align:right;font-weight:700;color:#555}
      .bk-row img{width:20px;height:20px;object-fit:contain}
      .bk-name{flex:1;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
      .bk-tag{font-size:10px;color:#888}
      .bk-open{background:#fafafa;padding-left:26px;font-style:italic}
      .bk-table{width:100%;font-size:13px;border-collapse:collapse}
      .bk-table th,.bk-table td{padding:3px 6px;border-bottom:1px solid #eee;text-align:right;white-space:nowrap}
      .bk-table th:first-child,.bk-table td:first-child,.bk-table th:nth-child(2),.bk-table td:nth-child(2){text-align:left}
      .bk-scroll{overflow-x:auto}
    ")),
    uiOutput(ns("status")),
    uiOutput(ns("regions")),
    h4("Opening round"), uiOutput(ns("opening")),
    h4("Bubble"), div(class = "bk-scroll", uiOutput(ns("bubble"))),
    h4("Team sheets"),
    textInput(ns("search"), NULL, placeholder = "Search team or conference"),
    div(class = "bk-scroll", uiOutput(ns("sheet")))
  )
}

bracketology_server <- function(id, base_url = BRACKET_BASE) {
  moduleServer(id, function(input, output, session) {
    rd <- function(f) readr::read_csv(paste0(base_url, f), show_col_types = FALSE,
                                      col_types = readr::cols(team_id = readr::col_character(), .default = readr::col_guess()))
    meta_now <- function() tryCatch(jsonlite::fromJSON(paste0(base_url, "bracketology_meta.json")), error = function(e) NULL)

    dat <- reactivePoll(30 * 60 * 1000, session,
      checkFunc = function() { m <- meta_now(); if (is.null(m)) "" else m$updated_at },
      valueFunc = function() tryCatch(list(meta = meta_now(), teams = rd("bracketology_teams.csv"),
                                           bubble = rd("bracketology_bubble.csv"), sheet = rd("bracketology_sheet.csv")),
                                      error = function(e) NULL))

    need_data <- function() { d <- dat(); validate(need(!is.null(d), "Bracketology data isn't available yet.")); d }
    pct <- function(x) sprintf("%.0f%%", 100 * x)
    team_cell <- function(logo, name) tagList(if (!is.na(logo)) tags$img(src = logo, width = 18, height = 18), " ", name)

    output$status <- renderUI({
      m <- need_data()$meta
      p("Season ", m$season, " \u2022 ", m$status, " \u2022 through games on ", m$as_of, " \u2022 ",
        m$field_size, " teams (", m$automatic_qualifiers, " automatic, ", m$at_large, " at-large). ",
        m$ratings_source, "; quadrants: ", m$quads_source %||% "n/a", ". Automatic bids go to each conference leader.", style = "color:#666;font-size:13px")
    })

    row_ui <- function(r, extra = NULL) div(class = paste("bk-row", extra),
      span(class = "bk-seed", r$seed),
      if (!is.na(r$logo)) tags$img(src = r$logo),
      span(class = "bk-name", r$team),
      span(class = "bk-tag", if (r$bid_type == "Automatic") "AQ" else ""))

    output$regions <- renderUI({
      t <- need_data()$teams
      regs <- unique(t$region)
      fluidRow(lapply(regs, function(rg) {
        d <- t[t$region == rg, ]
        d <- d[order(d$seed, -d$selection_probability), ]
        column(3, div(class = "bk-region", h4(rg),
          lapply(seq_len(nrow(d)), function(i) {
            r <- d[i, ]; row_ui(r, if (isTRUE(r$opening_round)) "bk-open")
          })))
      }))
    })

    output$opening <- renderUI({
      t <- need_data()$teams; o <- t[t$opening_round %in% TRUE, ]
      if (!nrow(o)) return(p("No opening-round games."))
      games <- split(o, o$opening_round_group)
      games <- games[order(as.integer(sub(".* ", "", names(games))))]
      fluidRow(lapply(names(games), function(g) {
        d <- games[[g]]
        column(3, div(class = "bk-region", tags$b(g), tags$span(class = "bk-tag", paste0(" \u2022 ", d$region[1], " ", d$seed[1], "-seed line")),
          lapply(seq_len(nrow(d)), function(i) div(class = "bk-row", if (!is.na(d$logo[i])) tags$img(src = d$logo[i]),
                                                   span(class = "bk-name", d$team[i]), span(class = "bk-tag", d$record[i])))))
      }))
    })

    output$bubble <- renderUI({
      b <- need_data()$bubble
      tags$table(class = "bk-table",
        tags$thead(tags$tr(lapply(c("Status", "Team", "Rec", "Rank", "WAB", "Q1", "Q2", "Q3", "Q4", "Sel. prob"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(b)), function(i) { r <- b[i, ]
          tags$tr(tags$td(r$status), tags$td(team_cell(r$logo, r$team)), tags$td(r$record), tags$td(r$net_rank),
                  tags$td(sprintf("%.1f", r$wab)), tags$td(r$q1), tags$td(r$q2), tags$td(r$q3), tags$td(r$q4),
                  tags$td(pct(r$selection_probability))) })))
    })

    output$sheet <- renderUI({
      s <- need_data()$sheet
      q <- trimws(tolower(input$search %||% ""))
      if (nzchar(q)) s <- s[grepl(q, tolower(paste(s$team, s$abbrev, s$conference)), fixed = TRUE), ]
      s <- head(s, 120)
      tags$table(class = "bk-table",
        tags$thead(tags$tr(lapply(c("Rk", "Team", "Conf", "Rec", "Conf rec", "WAB", "SOS", "Q1", "Q2", "Q3", "Q4", "In field"), tags$th))),
        tags$tbody(lapply(seq_len(nrow(s)), function(i) { r <- s[i, ]
          tags$tr(tags$td(r$net_rank), tags$td(team_cell(r$logo, r$team)), tags$td(r$conference), tags$td(r$record),
                  tags$td(r$conf_record), tags$td(sprintf("%.1f", r$wab)), tags$td(sprintf("%.1f", r$sos_net)),
                  tags$td(r$q1), tags$td(r$q2), tags$td(r$q3), tags$td(r$q4), tags$td(if (isTRUE(r$in_field)) "\u2713" else "")) })))
    })
  })
}

`%||%` <- function(a, b) if (is.null(a)) b else a
