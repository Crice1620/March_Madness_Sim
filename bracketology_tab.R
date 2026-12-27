# bracketology_tab.R -- national seed-line board for the Bracketology tab
library(shiny)

BRACKET_BASE <- getOption(
  "bracket_base",
  "https://raw.githubusercontent.com/Crice1620/March_Madness_Sim/main/data/bracketology/output/"
)

bracketology_ui <- function(id, title = "Bracketology") {
  ns <- NS(id)
  tabPanel(title, value = "bracketology",
    tags$style(HTML("
      .bk-status{font-size:12px;color:#68717d;margin:2px 0 12px}
      .bk-board{display:grid;grid-template-columns:repeat(4,minmax(230px,1fr));gap:8px;align-items:start}
      .bk-column{min-width:0}
      .bk-seedline{display:grid;grid-template-columns:38px minmax(0,1fr);border:1px solid #737b86;margin-bottom:2px;background:#fff;min-height:104px;height:auto}
      .bk-seednum{display:flex;align-items:center;justify-content:center;background:#e9edf3;border-right:1px solid #737b86;font-size:25px;font-weight:800;color:#18212d}
      .bk-teams{min-width:0}
      .bk-team{display:flex;align-items:center;gap:6px;min-height:29px;padding:3px 6px;border-bottom:1px solid #edf0f3;font-size:14px;font-weight:700;line-height:1.15}
      .bk-team:nth-child(even){background:#f4f6f9}
      .bk-team:last-child{border-bottom:0}
      .bk-logo{width:26px;height:26px;object-fit:contain;flex:0 0 26px}
      .bk-teamname{min-width:0;flex:1;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
      .bk-trophy{font-size:14px;flex:0 0 auto}
      .bk-playin{font-size:9px;color:#737b86;font-weight:800;white-space:nowrap}
      .bk-rank{font-size:11px;color:#737b86;font-weight:750;min-width:40px;text-align:right}
      .bk-bottom{display:grid;grid-template-columns:1fr 1fr minmax(300px,1.45fr);gap:8px;margin-top:10px}
      .bk-panel{border:1px solid #9aa1aa;background:#fff;padding:7px 9px;min-width:0}
      .bk-panel h4{font-size:13px;font-weight:800;text-align:center;margin:0 0 5px}
      .bk-bubble-row{display:flex;align-items:center;gap:5px;padding:3px 0;border-bottom:1px solid #edf0f3;font-size:12px}
      .bk-bubble-row:last-child{border-bottom:0}
      .bk-bubble-row img{width:21px;height:21px;object-fit:contain}
      .bk-bubble-name{flex:1;min-width:0;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;font-weight:650}
      .bk-bubble-rank{color:#737b86;font-size:11px}
      .bk-inputs{font-size:10px;line-height:1.35;max-height:330px;overflow-y:auto}
      .bk-input-head,.bk-input-row{display:grid;grid-template-columns:minmax(105px,1.15fr) minmax(88px,1fr) minmax(88px,1fr);gap:4px;align-items:center}
      .bk-input-head{position:sticky;top:0;background:#fff;font-weight:800;border-bottom:1px solid #9aa1aa;padding:3px 2px}
      .bk-input-row{border-bottom:1px solid #edf0f3;padding:3px 2px}
      .bk-input-feature{font-weight:700;overflow-wrap:anywhere}
      .bk-input-value{text-align:right;font-variant-numeric:tabular-nums;white-space:nowrap}
      .bk-input-note{font-size:9px;color:#68717d;margin:0 0 4px}
      @media(max-width:1000px){.bk-board{grid-template-columns:repeat(2,minmax(220px,1fr))}.bk-bottom{grid-template-columns:1fr 1fr}.bk-bottom .bk-panel:last-child{grid-column:1/-1}}
      @media(max-width:560px){.bk-board{grid-template-columns:1fr}.bk-bottom{grid-template-columns:1fr}.bk-bottom .bk-panel:last-child{grid-column:auto}}
    ")),
    uiOutput(ns("status")),
    uiOutput(ns("board")),
    uiOutput(ns("bottom"))
  )
}

bracketology_server <- function(id, base_url = BRACKET_BASE) {
  moduleServer(id, function(input, output, session) {
    read_data <- function(file) {
      readr::read_csv(
        paste0(base_url, file), show_col_types = FALSE,
        col_types = readr::cols(.default = readr::col_guess())
      )
    }
    meta_now <- function() {
      tryCatch(jsonlite::fromJSON(paste0(base_url, "bracketology_meta.json")),
               error = function(e) NULL)
    }
    data_now <- reactivePoll(
      30 * 60 * 1000, session,
      checkFunc = function() {
        m <- meta_now()
        if (is.null(m)) "" else m$updated_at
      },
      valueFunc = function() {
        tryCatch(list(
          meta = meta_now(),
          teams = read_data("bracketology_teams.csv"),
          bubble = read_data("bracketology_bubble.csv")
        ), error = function(e) NULL)
      }
    )
    need_data <- function() {
      d <- data_now()
      validate(need(!is.null(d), "Bracketology data is not available yet."))
      d
    }

    output$status <- renderUI({
      d <- need_data()
      m <- d$meta
      div(class = "bk-status",
        paste0("Season ", m$season, "  •  PEARatings snapshot: ", m$snapshot_date,
               "  •  ", m$field_size, " teams (", m$automatic_qualifiers,
               " projected conference champions, ", m$at_large, " at-large)."))
    })

    team_row <- function(r) {
      has_logo <- !is.na(r$logo) && nzchar(r$logo)
      is_aq <- identical(as.character(r$bid_type), "Automatic")
      is_playin <- isTRUE(r$opening_round)
      rank_value <- if ("NET" %in% names(r) && is.finite(suppressWarnings(as.numeric(r$NET)))) {
        paste0("NET #", as.integer(round(as.numeric(r$NET))))
      } else ""
      div(class = "bk-team",
        if (has_logo) tags$img(class = "bk-logo", src = r$logo),
        span(class = "bk-teamname", r$team),
        if (is_aq) span(class = "bk-trophy", title = "Projected conference champion", "\U0001F3C6"),
        if (is_playin) span(class = "bk-playin", "PLAY-IN"),
        span(class = "bk-rank", rank_value)
      )
    }

    output$board <- renderUI({
      t <- need_data()$teams
      validate(need(all(c("overall_seed", "regional_seed", "team") %in% names(t)),
                    "Seed-line fields are missing. Rerun the daily bracketology script."))
      t <- t[order(t$overall_seed, !is.na(t$opening_round_game), t$opening_round_game, t$team, na.last = TRUE), ]
      div(class = "bk-board",
        lapply(seq(1L, 16L, by = 4L), function(first_seed) {
          seed_group <- first_seed:min(first_seed + 3L, 16L)
          div(class = "bk-column",
            lapply(seed_group, function(seed_line) {
              d <- t[t$regional_seed == seed_line, , drop = FALSE]
              div(class = "bk-seedline",
                div(class = "bk-seednum", seed_line),
                div(class = "bk-teams",
                  if (nrow(d)) lapply(seq_len(nrow(d)), function(i) team_row(d[i, , drop = FALSE]))
                  else div(class = "bk-team", "No team assigned")
                )
              )
            })
          )
        })
      )
    })

    output$bottom <- renderUI({
      d <- need_data()
      b <- d$bubble
      bubble_panel <- function(label, rows) {
        div(class = "bk-panel",
          h4(label),
          if (!nrow(rows)) p("No teams listed.") else
            lapply(seq_len(nrow(rows)), function(i) {
              r <- rows[i, , drop = FALSE]
              has_logo <- !is.na(r$logo) && nzchar(r$logo)
              div(class = "bk-bubble-row",
                if (has_logo) tags$img(src = r$logo),
                span(class = "bk-bubble-name", r$team),
                span(class = "bk-bubble-rank",
                     if (is.finite(suppressWarnings(as.numeric(r$NET)))) paste0("NET #", as.integer(round(as.numeric(r$NET)))) else "")
              )
            })
        )
      }
      ffo <- b[b$status == "First Four Out", , drop = FALSE]
      nfo <- b[b$status == "Next Four Out", , drop = FALSE]
      div(class = "bk-bottom",
        bubble_panel("FIRST FOUR OUT", ffo),
        bubble_panel("NEXT FOUR OUT", nfo),
        div(class = "bk-panel",
          h4("MODEL WEIGHTS & IMPACTS"),
          p(class = "bk-input-note", "β is the effect of a 1-SD change. Impact columns show one metric improvement."),
          {
            effects <- m$model_effects
            if (is.null(effects) || !nrow(effects)) {
              div(class = "bk-inputs", "Model effects will appear after the next daily run.")
            } else {
              div(class = "bk-inputs",
                div(class = "bk-input-head",
                  span("PREDICTOR"),
                  span(class = "bk-input-value", "AT-LARGE β / OR"),
                  span(class = "bk-input-value", "SEED β / Δ")
                ),
                lapply(seq_len(nrow(effects)), function(i) {
                  r <- effects[i, , drop = FALSE]
                  feature_label <- gsub("_", " ", r$feature)
                  selection_text <- if (is.finite(r$selection_beta_per_sd)) {
                    sprintf("%+.2f / %.2fx", r$selection_beta_per_sd, r$selection_odds_ratio_per_improvement)
                  } else "—"
                  seed_text <- if (is.finite(r$seed_beta_per_sd)) {
                    sprintf("%+.2f / %+.2f", r$seed_beta_per_sd, r$seed_change_per_improvement)
                  } else "—"
                  div(class = "bk-input-row",
                    span(class = "bk-input-feature", title = r$improvement_unit, feature_label),
                    span(class = "bk-input-value", selection_text),
                    span(class = "bk-input-value", seed_text)
                  )
                })
              )
            }
          }
        )
      )
    })
  })
}
