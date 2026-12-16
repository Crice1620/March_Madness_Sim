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

# Resume features shared by BOTH models (who gets in at-large, and what seed everyone gets): rating rank, WAB
# rank, the full Q1-Q4 records (wins AND losses), schedule strength and win %. Quad counts are scaled toward a
# 31-game season (square-root damped) so mid-season resumes are comparable to Selection Sunday ones.
MODEL_FEATURES <- c("net_rank", "wab_rank", "q1w", "q1l", "q2w", "q2l", "q3w", "q3l", "q4w", "q4l", "sos_net", "win_pct")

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

# Conferences inferred from who plays whom twice before March (home-and-home), clustered with Louvain. Used only to
# label past automatic bids (the winner of each conference's last conference game on/before Selection Sunday is the
# tournament champion). Needs the igraph package.
historical_auto_bids <- function(games, season, field) {
  g <- games %>% mutate(d = as.Date(game_date)) %>% filter(!is.na(home_score))
  early <- g %>% filter(d < as.Date(sprintf("%d-03-01", season)))
  pr <- early %>% transmute(a = pmin(home_id, away_id), b = pmax(home_id, away_id)) %>% count(a, b) %>% filter(n >= 2)
  gr <- igraph::graph_from_data_frame(pr %>% transmute(from = a, to = b, weight = n), directed = FALSE)
  set.seed(1); cl <- igraph::cluster_louvain(gr, resolution = 1.3)
  comp <- tibble(team_id = igraph::V(gr)$name, comp = as.character(igraph::membership(cl)))
  comp <- comp %>% filter(as.integer(table(comp)[comp]) >= 4)
  champs <- g %>% filter(d <= selection_sunday(season)) %>%
    left_join(rename(comp, hc = comp), by = c("home_id" = "team_id")) %>%
    left_join(rename(comp, ac = comp), by = c("away_id" = "team_id")) %>%
    filter(!is.na(hc), hc == ac) %>% arrange(hc, d, game_id) %>% group_by(hc) %>% slice_tail(n = 1) %>% ungroup() %>%
    mutate(w = if_else(home_score > away_score, home_id, away_id))
  intersect(champs$w, field)       # an inferred champion that isn't in the real field was an inference miss
}

# One row per team: the "team sheet" as of `cutoff` (games on or before that date).
#  - ratings = each team's latest pre-game rating from games.csv.gz
#  - quadrants use NET-style location cutoffs, with YOUR rating rank standing in for NET
#  - wab = wins above a bubble-rated team, using a normal win-prob on rating difference
#  - conf_map (team_id, conference) is optional; when given, conference record is added
build_team_sheets <- function(games, cutoff, conf_map = NULL, ext = NULL, quad_ranks = NULL, cfg = BRACKET_CFG) {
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
  # Quadrants are defined on the NCAA NET. When the official NET rank is supplied (team_id, quad_rank) we use it
  # as the opponent rank; otherwise the rating rank above stands in for it.
  latest$quad_rank <- latest$net_rank
  if (!is.null(quad_ranks)) {
    m2 <- match(latest$team_id, quad_ranks$team_id)
    latest$quad_rank <- as.integer(ifelse(is.na(m2), latest$net_rank, quad_ranks$quad_rank[m2]))
  }
  bubble_net <- sort(latest$net, decreasing = TRUE)[min(cfg$bubble_rank, nrow(latest))]

  long <- long %>%
    left_join(latest %>% select(opp_id = team_id, opp_net = net, opp_rank = quad_rank), by = "opp_id") %>%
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
      scale = pmin(3, sqrt(31 / gp)),                 # damped so early-season resumes aren't overstated
      q1w = q1_w * scale, q1l = q1_l * scale, q2w = q2_w * scale, q2l = q2_l * scale,
      q3w = q3_w * scale, q3l = q3_l * scale, q4w = q4_w * scale, q4l = q4_l * scale,
      seed_score = 0.5 * net_rank + 0.5 * wab_rank)   # simple fallback ordering if no seed model exists
  sheet
}

predict_selection <- function(sheet, model, link = FALSE) {
  coefs <- unlist(model$coefficients)
  z <- as.numeric(model$intercept + as.matrix(sheet[, names(coefs)]) %*% coefs)
  if (link) z else plogis(z)      # link = TRUE returns the raw prediction (used for the predicted seed)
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

# Match a table of outside team names to ESPN ids. `src` needs `name` and `val`; `own_val` is the same quantity from
# our own data (team_id, val) and is used to break ties and to confirm fuzzy matches within `tol`.
# Order: manual overrides -> exact name (fewest mascot words dropped wins) -> fuzzy name confirmed by `val`.
match_names <- function(src, teams, own_val = NULL, tol = Inf, aliases = TORVIK_ALIASES, override_path = NULL, override_col = "torvik_team") {
  src <- src %>% mutate(key = nkey(if_else(name %in% names(aliases), unname(aliases[name]), name)), team_id = NA_character_)
  var <- do.call(rbind, lapply(seq_len(nrow(teams)), function(i) {
    w <- strsplit(teams$team_name[i], "\\s+")[[1]]; n <- length(w)
    if (n < 2) return(data.frame(team_id = teams$team_id[i], vkey = nkey(teams$team_name[i]), k = 0L))
    ks <- seq_len(min(3, n - 1))
    data.frame(team_id = teams$team_id[i], vkey = vapply(ks, function(k) nkey(paste(w[seq_len(n - k)], collapse = " ")), ""), k = ks)
  }))
  if (!is.null(override_path) && file.exists(override_path)) {
    ov <- readr::read_csv(override_path, show_col_types = FALSE, col_types = readr::cols(.default = readr::col_character()))
    src$team_id[match(ov[[override_col]], src$name)] <- ov$team_id
  }
  val_of <- function(id) if (is.null(own_val)) rep(0, length(id)) else own_val$val[match(id, own_val$team_id)]
  for (i in which(is.na(src$team_id))) {
    hit <- var[var$vkey == src$key[i], ]
    if (!nrow(hit)) next
    cand <- unique(hit$team_id[hit$k == min(hit$k)])          # "Michigan" = Wolverines, not Michigan State
    if (length(cand) > 1) cand <- cand[which.min(abs(val_of(cand) - src$val[i]))]
    if (length(cand) == 1) src$team_id[i] <- cand
  }
  dup <- suppressWarnings(src %>% filter(!is.na(team_id)) %>% group_by(team_id) %>% filter(n() > 1) %>%
    mutate(d = abs(val_of(team_id) - val)) %>% filter(d != min(d)) %>% pull(name))
  src$team_id[src$name %in% dup] <- NA_character_
  free <- setdiff(teams$team_id, src$team_id)
  for (i in which(is.na(src$team_id))) {
    v <- var[var$team_id %in% free, ]
    if (!nrow(v)) break
    dist <- as.numeric(adist(src$key[i], v$vkey)); best <- tapply(dist, v$team_id, min)
    ok <- names(best)[best <= max(2, ceiling(0.15 * nchar(src$key[i])))]
    ok <- ok[abs(val_of(ok) - src$val[i]) <= tol]
    if (length(ok)) { pick <- ok[which.min(best[ok])]; src$team_id[i] <- pick; free <- setdiff(free, pick) }
  }
  src
}

torvik_to_ext <- function(tv, teams, own_net, override_path = NULL) {
  m <- match_names(tv %>% transmute(name = torvik_team, val = net), teams, own_net %>% transmute(team_id, val = net),
                   tol = 4, override_path = override_path)
  tv$team_id <- m$team_id
  list(ext = tv %>% filter(!is.na(team_id)) %>% select(team_id, net, off, def, trank, wab, barthag),
       unmatched = tv %>% filter(is.na(team_id)) %>% select(torvik_team, trank, net), n_torvik = nrow(tv))
}

# Official NCAA NET ranks (ncaa.com, via hoopR) -> ESPN ids. Returns data.frame(team_id, quad_rank).
net_fetch <- function(teams, own_rank, override_path = NULL) {
  if (!requireNamespace("hoopR", quietly = TRUE)) stop("hoopR is not installed")
  d <- as.data.frame(hoopR::ncaa_mbb_NET_rankings())
  if (!nrow(d)) stop("ncaa_mbb_NET_rankings() returned no rows")
  names(d) <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(names(d))))
  nc <- c("team", "school", "name")[c("team", "school", "name") %in% names(d)][1]
  rc <- c("rank", "net", "net_rank")[c("rank", "net", "net_rank") %in% names(d)][1]
  if (is.na(nc) || is.na(rc)) stop("NET table columns not recognised: ", paste(names(d), collapse = ", "))
  src <- tibble::tibble(name = as.character(d[[nc]]), val = suppressWarnings(as.numeric(d[[rc]]))) %>% filter(!is.na(name), is.finite(val))
  m <- match_names(src, teams, own_rank %>% transmute(team_id, val = rank), tol = 80, aliases = TORVIK_ALIASES,
                   override_path = override_path, override_col = "ncaa_team")
  list(ranks = m %>% filter(!is.na(team_id)) %>% transmute(team_id, quad_rank = as.integer(val)),
       unmatched = m %>% filter(is.na(team_id)) %>% select(name, val), n = nrow(src))
}
