# mbb_model_lib.R
# Shared by mbb_train.R, any daily prediction script, and the Shiny app.
# Keeping feature construction in ONE place guarantees training and prediction match.

# Per-team, as-of-game features produced by mbb_backfill.R (games_*.csv.gz has them as home_*/away_*;
# team_current_*.csv.gz has them unprefixed)
feat_cols <- c("gp", "adj_off_pre", "adj_def_pre", "adj_net_pre", "off_eff_pre", "def_eff_pre",
               "rec_off_pre", "rec_def_pre", "rec_margin_pre",
               "fg3a_rate_pre", "tov_rate_pre", "orb_rate_pre", "ftr_pre", "drb_rate_pre", "pace_pre",
               "road_margin_pre", "road_wp_pre", "sos_pre", "rest_days", "prior_net",
               "roster_bpm")

# h, a: data frames (same number of rows) with the feat_cols for the home / away team.
# neutral: 0/1 scalar or vector. Returns the model's feature data frame.
matchup_features <- function(h, a, neutral) {
  cols <- setdiff(feat_cols, "gp")
  out <- lapply(cols, function(cn) h[[cn]] - a[[cn]])
  names(out) <- paste0(cols, "_diff")
  out <- as.data.frame(out)
  out$min_gp     <- pmin(h$gp, a$gp)            # how much to trust the in-season numbers
  out$pace_avg   <- (h$pace_pre + a$pace_pre) / 2
  out$is_neutral <- as.numeric(neutral)
  out
}

# Predicted home margin. For neutral games "home" is arbitrary, so average both orientations.
predict_margin <- function(model, feature_names, h, a, neutral = FALSE) {
  f <- function(x, y) {
    m <- as.matrix(matchup_features(x, y, as.numeric(neutral))[, feature_names, drop = FALSE])
    predict(model, xgboost::xgb.DMatrix(m))
  }
  if (isTRUE(as.logical(neutral))) (f(h, a) - f(a, h)) / 2 else f(h, a)
}

# Model-based team rating: expected margin vs. an average D1 team on a neutral floor.
# team_current: rows from team_current_<season>.csv.gz
model_ratings <- function(model, feature_names, team_current) {
  tc  <- as.data.frame(team_current)
  avg <- as.data.frame(lapply(tc[feat_cols], function(x) mean(x, na.rm = TRUE)))
  avg <- avg[rep(1, nrow(tc)), , drop = FALSE]
  tc$rating <- predict_margin(model, feature_names, tc[feat_cols], avg, neutral = TRUE)
  tc[order(-tc$rating), c("team_id", "team_abbrev", "team_name", "rating")]
}

# ---- Team valuation (minute-weighted player value) --------------------------------------------
# Team Value = sum_i( Player Value_i x M_i ),  M_i = minutes_i / 200   (40-minute game, 5 x 40 = 200)
#   value   : player BPM
#   minutes : the player's minutes per TEAM game (an injured/out player is simply given 0 via `out`)
#   out     : logical, TRUE = injured / out of the rotation -> M_i = 0, so the team value drops by that
#             player's share and is NOT re-normalised (the missing minutes count as an average, 0-BPM player).
# The result is a minutes-weighted average BPM. Multiply by 5 to read it as points per 100 possessions
# better than an average D1 team (five players on the floor).
team_value <- function(value, minutes, out = FALSE, game_minutes = 200) {
  m <- dplyr::coalesce(as.numeric(minutes), 0) / game_minutes
  m <- m * (!as.logical(out))
  sum(dplyr::coalesce(as.numeric(value), 0) * m)
}

# Shift a team's roster_bpm feature (from team_current) when some players are out:
# removes exactly their value x minute-share, leaving everyone else's share where it was.
roster_bpm_after_outs <- function(base_roster_bpm, value, minutes, out) {
  base_roster_bpm - (team_value(value, minutes) - team_value(value, minutes, out = out))
}


# ---------------------------------------------------------------------------
# Shared hoopR game-level résumé and efficiency metrics
# ---------------------------------------------------------------------------
# All metrics are calculated only from games completed on/before as_of.
# WAB/SOR/KPI are transparent model approximations, not NCAA proprietary values.
bracketology_hoopr_metrics <- function(team_box, net, as_of, year) {
  required <- c("game_id", "game_date", "team_id", "team_location",
    "team_home_away", "team_score", "opponent_team_id", "opponent_team_location",
    "opponent_team_score", "field_goals_attempted", "offensive_rebounds",
    "free_throws_attempted", "turnovers", "team_winner")
  missing <- setdiff(required, names(team_box))
  if (length(missing)) stop("hoopR team box is missing columns: ",
                            paste(missing, collapse = ", "))
  games <- as.data.frame(team_box) |>
    dplyr::mutate(game_date = as.Date(game_date)) |>
    dplyr::filter(!is.na(game_date), game_date <= as.Date(as_of),
                  !is.na(team_score), !is.na(opponent_team_score)) |>
    dplyr::mutate(
      team_key = bracketology_team_key(team_location),
      opponent_key = bracketology_team_key(opponent_team_location),
      poss = pmax(1, field_goals_attempted - dplyr::coalesce(offensive_rebounds, 0) +
                   dplyr::coalesce(turnovers, 0) +
                   0.475 * dplyr::coalesce(free_throws_attempted, 0)),
      win = as.integer(team_score > opponent_team_score),
      home_adv = dplyr::case_when(team_home_away == "home" ~ 1,
                                  team_home_away == "away" ~ -1, TRUE ~ 0)
    )
  # Match opponent box score possessions within the same game.
  opp_poss <- games |>
    dplyr::select(game_id, team_id, opp_poss = poss)
  games <- games |>
    dplyr::left_join(opp_poss, by = c("game_id", "opponent_team_id" = "team_id")) |>
    dplyr::mutate(opp_poss = dplyr::coalesce(opp_poss, poss),
      oe = 100 * team_score / poss, de = 100 * opponent_team_score / opp_poss,
      margin = team_score - opponent_team_score)
  net_lookup <- net |>
    dplyr::transmute(team_key = team_key, NET = as.numeric(NET)) |>
    dplyr::distinct(team_key, .keep_all = TRUE)
  games <- games |>
    dplyr::left_join(net_lookup |> dplyr::rename(opponent_NET = NET),
                     by = c("opponent_key" = "team_key"))
  if (anyNA(games$opponent_NET)) {
    bad <- unique(games$opponent_location[is.na(games$opponent_NET)])
    stop("hoopR opponents did not match NET snapshot: ",
         paste(head(bad, 20), collapse = "; "))
  }
  bubble_rank <- 45
  bubble_strength <- net_lookup$NET[match(bubble_rank, net_lookup$NET)]
  if (length(bubble_strength) != 1L || is.na(bubble_strength))
    stop("Could not identify NET No.45 as the season bubble reference.")
  # Logistic win model against the NET-45 reference. Home court adds 3.5 points.
  # NET ranks are converted to a smooth rating scale, with rank 45 = 0.
  rating <- function(rank) -0.075 * (rank - bubble_rank)
  games <- games |>
    dplyr::mutate(
      opp_rating = rating(opponent_NET),
      expected_win = stats::plogis((0 - opp_rating + 3.5 * home_adv) / 5.5),
      top25_win_prob = stats::plogis((rating(25) - opp_rating + 3.5 * home_adv) / 5.5),
      quality_score = (2 * win - 1) * (1 + pmax(-0.5, pmin(1.5, -opp_rating / 12)))
    )
  team_metrics <- games |>
    dplyr::group_by(team_key) |>
    dplyr::summarise(
      hoopr_team = dplyr::first(team_location),
      games_played = dplyr::n(),
      adj_oe = mean(oe, na.rm = TRUE),
      adj_de = mean(de, na.rm = TRUE),
      adj_net = adj_oe - adj_de,
      barthag = stats::plogis(adj_net / 11),
      wab = sum(win - expected_win, na.rm = TRUE),
      sor = mean(top25_win_prob, na.rm = TRUE),
      kpi = mean(quality_score, na.rm = TRUE),
      sos = mean(opponent_NET, na.rm = TRUE),
      last10_margin = mean(tail(margin[order(game_date)], 10), na.rm = TRUE),
      last15_margin = mean(tail(margin[order(game_date)], 15), na.rm = TRUE),
      margin_sd = stats::sd(margin, na.rm = TRUE),
      close_win_pct = ifelse(sum(abs(margin) <= 5) > 0,
        mean(win[abs(margin) <= 5]), 0.5),
      .groups = "drop"
    )
  team_metrics
}
bracketology_team_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[’']", "", x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  x <- sub(" state$", " st", x)
  aliases <- c("uconn"="connecticut","ole miss"="mississippi",
    "pitt"="pittsburgh","fau"="florida atlantic","usc"="southern california",
    "ucsb"="uc santa barbara","mcneese"="mcneese st","omaha"="nebraska omaha",
    "utah state"="utah st","san diego state"="san diego st",
    "boise state"="boise st","wichita state"="wichita st",
    "iowa state"="iowa st","michigan state"="michigan st",
    "north carolina state"="nc state","north dakota state"="north dakota st",
    "new mexico state"="new mexico st","florida international"="fiu",
    "texas a and m"="texas am","jacksonville state"="jacksonville st",
    "long beach state"="long beach st","georgia state"="georgia st",
    "georgia southern"="ga southern","east tennessee state"="etsu",
    "north florida"="north fla","western kentucky"="western ky",
    "southern miss"="southern mississippi","ut rio grande valley"="utrgv")
  ix <- match(x, names(aliases)); x[!is.na(ix)] <- unname(aliases[ix[!is.na(ix)]])
  x
}
