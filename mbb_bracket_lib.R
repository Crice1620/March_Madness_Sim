# mbb_bracket_lib.R
# Shared helpers for the bracketology scripts. Everything is built from the repo's own files
# (data/mbb/<season>/games.csv.gz + data/mbb_app/teams.csv), so team ids, names and logos
# match the rest of the app and no outside site is needed.

suppressPackageStartupMessages({ library(dplyr); library(readr); library(tidyr) })

BRACKET_CFG <- list(
  field_size        = 76L,   # new 76-team format
  opening_per_type  = 12L,   # lowest 12 automatic + lowest 12 at-large teams play opening-round games
  bubble_rank       = 50L,   # WAB: "bubble team" = the team rated this highly
  hca_pts           = 3,     # home-court points
  pts_per_net       = 0.68,  # net rating (per 100 poss) -> points in a ~68-possession game
  margin_sd         = 11,    # SD of a game margin (your XGBoost LOSO RMSE is ~11.3)
  regions           = c("South", "Midwest", "East", "West")
)

# Rank-based on purpose: a rating rank and a WAB rank mean the same thing whether they come from Bart Torvik
# or from your own games, so the model trained on history works with either source (86% held-out hit rate,
# same as a 7-feature version).
MODEL_FEATURES <- c("net_rank", "wab_rank")

# Selection Sunday = the Sunday between Mar 11 and Mar 17 (true for every year 2008-2026)
selection_sunday <- function(season) {
  d <- as.Date(sprintf("%d-03-11", season))
  d + ((7L - as.integer(format(d, "%w"))) %% 7L)
}

read_games <- function(path) {
  readr::read_csv(path, show_col_types = FALSE,
                  col_types = cols(game_id = col_character(), home_id = col_character(),
                                   away_id = col_character(), .default = col_guess()))
}

# Who actually made the NCAA field, inferred from neutral-site games in the games file:
# the 64 teams in the Thu/Fri first-round games, plus the First Four losers (they lost to a team
# that then plays Thu/Fri). Returns NULL unless the count is exactly right (65 through 2010, 68 after).
tournament_field <- function(games, season) {
  ss <- selection_sunday(season)
  n <- games %>%
    filter(neutral == 1, !is.na(home_score), !is.na(away_score)) %>%
    mutate(d = as.Date(game_date))
  r1 <- n %>% filter(d >= ss + 4, d <= ss + 5)
  main <- unique(c(r1$home_id, r1$away_id))
  ff <- n %>% filter(d >= ss + 2, d <= ss + 3) %>%
    mutate(w = if_else(home_score > away_score, home_id, away_id),
           l = if_else(home_score > away_score, away_id, home_id)) %>%
    filter(w %in% main, !(l %in% main))
  field <- unique(c(main, ff$l))
  expected <- if (season <= 2010) 65L else 68L
  if (length(field) != expected) return(NULL)
  field
}

# One row per team: the "team sheet" as of `cutoff` (games on or before that date).
#  - ratings = each team's latest pre-game rating from games.csv.gz
#  - quadrants use NET-style location cutoffs, with YOUR rating rank standing in for NET
#  - wab = wins above a bubble-rated team, using a normal win-prob on rating difference
#  - conf_map (team_id, conference) is optional; when given, conference record is added
build_team_sheets <- function(games, cutoff, conf_map = NULL, ext = NULL, cfg = BRACKET_CFG) {
  g <- games %>% mutate(d = as.Date(game_date)) %>%
    filter(d <= cutoff, !is.na(home_score), !is.na(away_score))
  if (!nrow(g)) stop("No completed games on or before ", cutoff)

  side <- function(self, opp, loc_when_not_neutral, pf, pa) {
    g %>% transmute(
      d, game_id, team_id = .data[[paste0(self, "_id")]], opp_id = .data[[paste0(opp, "_id")]],
      loc = if_else(neutral == 1, "N", loc_when_not_neutral),
      win = .data[[pf]] > .data[[pa]],
      net_pre = .data[[paste0(self, "_adj_net_pre")]],
      off_pre = .data[[paste0(self, "_adj_off_pre")]],
      def_pre = .data[[paste0(self, "_adj_def_pre")]])
  }
  long <- bind_rows(side("home", "away", "H", "home_score", "away_score"),
                    side("away", "home", "A", "away_score", "home_score"))

  latest <- long %>% arrange(team_id, d, game_id) %>% group_by(team_id) %>%
    slice_tail(n = 1) %>% ungroup() %>%
    transmute(team_id, net = net_pre, off = off_pre, def = def_pre)
  latest$src <- "computed"; latest$wab_ext <- NA_real_; latest$barthag <- NA_real_; latest$trank <- NA_real_
  if (is.null(ext)) {
    latest$net_rank <- as.integer(rank(-latest$net, ties.method = "min"))
  } else {
    # Official Bart Torvik values where we have them (ext: team_id, net, off, def, trank, wab, barthag);
    # teams Torvik didn't match keep their computed rating and are slotted into Torvik's ordering.
    m <- match(latest$team_id, ext$team_id); hit <- !is.na(m)
    own_net <- latest$net
    latest$net[hit] <- ext$net[m[hit]]; latest$off[hit] <- ext$off[m[hit]]; latest$def[hit] <- ext$def[m[hit]]
    latest$wab_ext[hit] <- ext$wab[m[hit]]; latest$barthag[hit] <- ext$barthag[m[hit]]; latest$trank[hit] <- ext$trank[m[hit]]
    latest$net_rank <- as.integer(ifelse(hit, ext$trank[m],
                                         1L + vapply(own_net, function(x) sum(ext$net > x, na.rm = TRUE), 1L)))
    latest$src[hit] <- "torvik"
  }
  bubble_net <- sort(latest$net, decreasing = TRUE)[min(cfg$bubble_rank, nrow(latest))]

  long <- long %>%
    left_join(latest %>% select(opp_id = team_id, opp_net = net, opp_rank = net_rank), by = "opp_id") %>%
    mutate(
      opp_rank = coalesce(opp_rank, 999L),
      opp_net  = coalesce(opp_net, min(latest$net)),
      hca      = case_when(loc == "H" ~ cfg$hca_pts, loc == "A" ~ -cfg$hca_pts, TRUE ~ 0),
      p_bubble = pnorm(((bubble_net - opp_net) * cfg$pts_per_net + hca) / cfg$margin_sd),
      q1 = unname(c(H = 30, N = 50, A = 75)[loc]),
      q2 = unname(c(H = 75, N = 100, A = 135)[loc]),
      q3 = unname(c(H = 160, N = 200, A = 240)[loc]),
      quad = case_when(opp_rank <= q1 ~ 1L, opp_rank <= q2 ~ 2L, opp_rank <= q3 ~ 3L, TRUE ~ 4L))

  if (!is.null(conf_map)) {
    cm <- conf_map %>% transmute(team_id = as.character(team_id), conf = conference)
    long <- long %>%
      left_join(cm, by = "team_id") %>%
      left_join(rename(cm, opp_id = team_id, opp_conf = conf), by = "opp_id") %>%
      mutate(conf_game = !is.na(conf) & !is.na(opp_conf) & conf == opp_conf)
  } else long$conf_game <- FALSE

  sheet <- long %>% group_by(team_id) %>% summarise(
    gp = n(), w = sum(win), l = sum(!win), wab = sum(win - p_bubble), sos_net = mean(opp_net),
    q1_w = sum(quad == 1L & win), q1_l = sum(quad == 1L & !win),
    q2_w = sum(quad == 2L & win), q2_l = sum(quad == 2L & !win),
    q3_w = sum(quad == 3L & win), q3_l = sum(quad == 3L & !win),
    q4_w = sum(quad == 4L & win), q4_l = sum(quad == 4L & !win),
    conf_w = sum(conf_game & win), conf_l = sum(conf_game & !win), .groups = "drop") %>%
    left_join(latest, by = "team_id") %>%
    mutate(
      wab = coalesce(wab_ext, wab),          # official Torvik WAB when available
      win_pct = w / gp,
      conf_wp = if_else(conf_w + conf_l > 0, conf_w / (conf_w + conf_l), NA_real_),
      wab_rank = as.integer(rank(-wab, ties.method = "min")),
      seed_score = 0.5 * net_rank + 0.5 * wab_rank)   # lower = better (blend of rating + resume)
  sheet
}

predict_selection <- function(sheet, model) {
  coefs <- unlist(model$coefficients)
  x <- as.matrix(sheet[, names(coefs)])
  as.numeric(plogis(model$intercept + x %*% coefs))
}

# =============================================================================
# Bart Torvik ratings (via hoopR) -> ESPN team ids
# =============================================================================

# Torvik name -> ESPN location, for names the automatic matcher can't resolve. Extend as needed, or put
# overrides in data/bracketology/torvik_team_map.csv (columns: torvik_team, team_id) - those win.
TORVIK_ALIASES <- c(
  "Connecticut" = "UConn", "Mississippi" = "Ole Miss", "Miami FL" = "Miami", "Miami OH" = "Miami (OH)",
  "Louisiana Monroe" = "UL Monroe", "Illinois Chicago" = "UIC", "Appalachian St." = "App State",
  "McNeese St." = "McNeese", "Nebraska Omaha" = "Omaha", "Cal Baptist" = "California Baptist",
  "Fort Wayne" = "Purdue Fort Wayne", "IUPUI" = "IU Indianapolis", "UMKC" = "Kansas City",
  "Sam Houston St." = "Sam Houston", "Southeast Missouri St." = "Southeast Missouri State",
  "Texas A&M Corpus Chris" = "Texas A&M-Corpus Christi", "Loyola MD" = "Loyola Maryland",
  "St. Francis PA" = "Saint Francis", "Southern Miss" = "Southern Miss", "Detroit" = "Detroit Mercy",
  "N.C. State" = "NC State", "Louisiana" = "Louisiana", "East Tennessee St." = "East Tennessee State")

nkey <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("\\bst\\.?\\s*$", "state", x)      # "Michigan St."  -> "michigan state"
  x <- gsub("\\bst\\.?\\s+", "saint ", x)      # "St. John's"    -> "saint john's"
  gsub("[^a-z0-9]", "", x)
}

torvik_fetch <- function(season) {
  if (!requireNamespace("hoopR", quietly = TRUE)) stop("hoopR is not installed")
  d <- as.data.frame(hoopR::torvik_ratings(year = season))
  if (!nrow(d)) stop("hoopR::torvik_ratings() returned no rows for ", season)
  names(d) <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(names(d))))
  # Header-less file: fall back to Torvik's fixed column order for the first seven columns.
  if (!"team" %in% names(d) && ncol(d) >= 7 && all(grepl("^v[0-9]+$", names(d)[1:7])))
    names(d)[1:7] <- c("rank", "team", "conf", "record", "adjoe", "adjde", "barthag")
  pick <- function(cands, required = TRUE) {
    h <- cands[cands %in% names(d)]
    if (length(h)) h[[1]] else if (required) stop("Torvik file has no '", cands[[1]], "' column. Columns: ",
                                                  paste(names(d), collapse = ", ")) else NULL
  }
  tcol <- pick("team"); ocol <- pick(c("adjoe", "adj_o", "adj_oe")); dcol <- pick(c("adjde", "adj_d", "adj_de"))
  bcol <- pick("barthag", FALSE); wcol <- pick("wab", FALSE); rcol <- pick(c("rank", "rk", "t_rank"), FALSE)
  num <- function(x) suppressWarnings(as.numeric(x))
  out <- tibble::tibble(torvik_team = as.character(d[[tcol]]), off = num(d[[ocol]]), def = num(d[[dcol]]),
                        barthag = if (is.null(bcol)) NA_real_ else num(d[[bcol]]),
                        wab = if (is.null(wcol)) NA_real_ else num(d[[wcol]]),
                        trank = if (is.null(rcol)) NA_real_ else num(d[[rcol]])) %>%
    filter(!is.na(torvik_team), is.finite(off), is.finite(def)) %>%
    mutate(net = off - def)
  if (!any(is.finite(out$trank))) out$trank <- if (any(is.finite(out$barthag))) rank(-out$barthag, ties.method = "min") else rank(-out$net, ties.method = "min")
  if (!any(is.finite(out$wab))) warning("Torvik file has no WAB column; WAB will be computed from game results instead.")
  out
}

# Match Torvik teams to ESPN ids: manual overrides -> exact name -> fuzzy name confirmed by rating.
torvik_to_ext <- function(tv, teams, own_net, override_path = NULL) {
  tv <- tv %>% mutate(key = nkey(if_else(torvik_team %in% names(TORVIK_ALIASES), unname(TORVIK_ALIASES[torvik_team]), torvik_team)))
  var <- do.call(rbind, lapply(seq_len(nrow(teams)), function(i) {
    w <- strsplit(teams$team_name[i], "\\s+")[[1]]; n <- length(w)
    if (n < 2) return(data.frame(team_id = teams$team_id[i], vkey = nkey(teams$team_name[i])))
    data.frame(team_id = teams$team_id[i], vkey = vapply(seq_len(min(3, n - 1)), function(k) nkey(paste(w[seq_len(n - k)], collapse = " ")), ""))
  }))
  tv$team_id <- NA_character_
  if (!is.null(override_path) && file.exists(override_path)) {
    ov <- readr::read_csv(override_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
    tv$team_id[match(ov$torvik_team, tv$torvik_team)] <- ov$team_id
  }
  net_of <- function(id) own_net$net[match(id, own_net$team_id)]
  for (i in which(is.na(tv$team_id))) {
    cand <- unique(var$team_id[var$vkey == tv$key[i]])
    if (length(cand) > 1) cand <- cand[which.min(abs(net_of(cand) - tv$net[i]))]
    if (length(cand) == 1) tv$team_id[i] <- cand
  }
  # one ESPN team per Torvik team: keep the closest rating if two Torvik names claim the same id
  dup <- suppressWarnings(tv %>% filter(!is.na(team_id)) %>% group_by(team_id) %>% filter(n() > 1) %>%
    mutate(d = abs(net_of(team_id) - net)) %>% filter(d != min(d)) %>% pull(torvik_team))
  tv$team_id[tv$torvik_team %in% dup] <- NA_character_
  # fuzzy pass for the rest (edit distance on names AND a close rating, so it can't pair the wrong schools)
  free <- setdiff(teams$team_id, tv$team_id)
  for (i in which(is.na(tv$team_id))) {
    v <- var[var$team_id %in% free, ]
    if (!nrow(v)) break
    dist <- as.numeric(adist(tv$key[i], v$vkey)); best <- tapply(dist, v$team_id, min)
    ok <- names(best)[best <= max(2, ceiling(0.15 * nchar(tv$key[i])))]
    ok <- ok[abs(net_of(ok) - tv$net[i]) <= 4]
    if (length(ok)) { pick <- ok[which.min(best[ok])]; tv$team_id[i] <- pick; free <- setdiff(free, pick) }
  }
  list(ext = tv %>% filter(!is.na(team_id)) %>% select(team_id, net, off, def, trank, wab, barthag),
       unmatched = tv %>% filter(is.na(team_id)) %>% select(torvik_team, trank, net),
       n_torvik = nrow(tv))
}
