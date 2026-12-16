# mbb_bracket.R  --  daily bracketology projection (mbb_bracket.yml)
# Inputs : data/mbb/<season>/games.csv.gz, data/mbb_app/teams.csv, data/bracketology/model/selection_model.json
# Outputs: data/bracketology/bracketology_teams.csv   (the 76-team field with seed/region/opening-round game)
#          data/bracketology/bracketology_bubble.csv  (last four in, first four out, next four out)
#          data/bracketology/bracketology_sheet.csv   (team sheet for every team)
#          data/bracketology/bracketology_meta.json

suppressPackageStartupMessages({ library(dplyr); library(readr); library(jsonlite) })
source("mbb_bracket_lib.R")
missing_fns <- setdiff(c("match_names", "net_fetch", "torvik_fetch", "build_team_sheets"), ls())
if (length(missing_fns)) stop("mbb_bracket_lib.R in the repo is out of date (missing: ", paste(missing_fns, collapse = ", "), "). Replace it with the latest version.")

# Fail early and clearly if mbb_bracket_lib.R in the repo is an older copy than these scripts expect.
.need <- c("historical_auto_bids", "match_names", "net_fetch", "build_team_sheets", "tournament_field", "predict_selection")
.missing <- .need[!vapply(.need, exists, logical(1))]
if (length(.missing)) stop("mbb_bracket_lib.R in the repo is out of date (missing: ", paste(.missing, collapse = ", "),
                           "). Replace it with the latest mbb_bracket_lib.R and run again.")
cfg <- BRACKET_CFG
out_dir <- "data/bracketology"; dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

model_path <- file.path(out_dir, "model", "selection_model.json")
if (!file.exists(model_path)) stop("Selection model not found. Run historical_bracketology.R first.")
model <- fromJSON(model_path, simplifyVector = FALSE)
if (!all(names(model$coefficients) %in% MODEL_FEATURES)) stop("Selection model is out of date. Run the 'Bracketology - Train Models' workflow.")

cur_year <- as.integer(format(Sys.Date(), "%Y")); cur_month <- as.integer(format(Sys.Date(), "%m"))
season <- if (cur_month >= 11) cur_year + 1L else cur_year
games_path <- file.path("data/mbb", season, "games.csv.gz")
if (!file.exists(games_path)) { season <- season - 1L; games_path <- file.path("data/mbb", season, "games.csv.gz") }
if (!file.exists(games_path)) stop("No games file found for ", season)
season_label <- sprintf("%d-%02d", season - 1L, season %% 100L)

# The bracket freezes at Selection Sunday. Torvik's numbers are only valid until the tournament starts
# (Tuesday), so from then on we keep the last bracket instead of overwriting it with post-tournament ratings.
ss <- selection_sunday(season)
cutoff <- min(Sys.Date(), ss)
status <- if (Sys.Date() > ss) "Final (as of Selection Sunday)" else "Projected"
meta_path <- file.path(out_dir, "bracketology_meta.json")
if (Sys.Date() >= ss + 2 && file.exists(meta_path) && file.exists(file.path(out_dir, "bracketology_teams.csv")) &&
    identical(as.integer(fromJSON(meta_path)$season_year), as.integer(season))) {
  message("Selection Sunday has passed; keeping the final ", season_label, " bracket.")
  quit(save = "no", status = 0)
}
use_torvik <- Sys.Date() < ss + 2

teams <- read_csv("data/mbb_app/teams.csv", show_col_types = FALSE,
                  col_types = cols(team_id = col_character(), .default = col_guess()))
games <- read_games(games_path)

# --- Ratings: official Bart Torvik numbers (T-Rank, AdjOE/AdjDE, Barthag, WAB) when we can get them --------
ext <- NULL; ratings_source <- "Computed from game results (Torvik not used)"
if (use_torvik) {
  tc <- read_csv(file.path("data/mbb", season, "team_current.csv.gz"), show_col_types = FALSE,
                 col_types = cols(team_id = col_character(), .default = col_guess()))
  own_net <- tc %>% transmute(team_id, net = adj_net_pre)
  tv <- tryCatch(torvik_fetch(season), error = function(e) { message("Torvik fetch failed: ", conditionMessage(e)); NULL })
  if (!is.null(tv)) {
    mp <- tryCatch(torvik_to_ext(tv, teams, own_net, file.path(out_dir, "torvik_team_map.csv")),
                   error = function(e) { message("Torvik matching failed: ", conditionMessage(e)); NULL })
    if (!is.null(mp)) {
      message("Torvik: matched ", nrow(mp$ext), " of ", mp$n_torvik, " teams to ESPN ids.")
      if (nrow(mp$unmatched)) {
        message("Unmatched Torvik teams (add to data/bracketology/torvik_team_map.csv as torvik_team,team_id): ",
                paste(head(mp$unmatched$torvik_team, 40), collapse = " | "))
        write_csv(mp$unmatched, file.path(out_dir, "torvik_unmatched.csv"))
      }
      if (nrow(mp$ext) >= 0.9 * mp$n_torvik) {
        ext <- mp$ext; ratings_source <- sprintf("Bart Torvik (%d of %d teams matched)", nrow(mp$ext), mp$n_torvik)
      } else message("Too few Torvik teams matched; using computed ratings instead.")
    }
  }
}
message("Ratings source: ", ratings_source)

# Quadrants are defined on the official NCAA NET, so pull it from ncaa.com (via hoopR) when we can.
quad_ranks <- NULL; quads_source <- "rating rank standing in for NET"
if (use_torvik) {
  own_rank <- if (exists("own_net")) own_net %>% transmute(team_id, rank = as.numeric(rank(-net, ties.method = "min"))) else NULL
  nt <- tryCatch(net_fetch(teams, own_rank, file.path(out_dir, "ncaa_team_map.csv")),
                 error = function(e) { message("NET fetch failed: ", conditionMessage(e)); NULL })
  if (!is.null(nt)) {
    message("NET: matched ", nrow(nt$ranks), " of ", nt$n, " teams.")
    if (nrow(nt$unmatched)) {
      message("Unmatched NET teams (add to data/bracketology/ncaa_team_map.csv as ncaa_team,team_id): ", paste(head(nt$unmatched$name, 40), collapse = " | "))
      write_csv(nt$unmatched, file.path(out_dir, "ncaa_unmatched.csv"))
    }
    if (nrow(nt$ranks) >= 0.9 * nt$n) { quad_ranks <- nt$ranks; quads_source <- "official NCAA NET" }
  }
}
message("Quadrants based on: ", quads_source)

sheet <- build_team_sheets(games, cutoff, conf_map = teams %>% select(team_id, conference), ext = ext, quad_ranks = quad_ranks) %>%
  inner_join(teams, by = "team_id")
# Both models always use the full resume (rank, WAB, Q1-Q4 records, SOS, win %), so the bracket moves as results come in.
model_link <- function(m, what) {
  if (is.null(m) || !all(names(m$coefficients) %in% names(sheet)))
    stop(what, " model is missing or out of date. Run the 'Bracketology - Train Models' workflow.")
  predict_selection(sheet, m, link = TRUE)
}
read_model <- function(f) { p <- file.path(out_dir, "model", f); if (file.exists(p)) fromJSON(p, simplifyVector = FALSE) else NULL }
# P(an at-large team makes the field): trained on non-auto-bid teams only, applied to teams that did not win a bid below.
sheet$selection_probability <- pmin(0.999, pmax(0.001, plogis(model_link(model, "Selection"))))
# Predicted seed for EVERY team, auto bids included (trained on all seeded teams), used after the 76 are chosen.
seed_m <- read_model("seed_model.json")
if (!is.null(seed_m) && all(names(seed_m$coefficients) %in% names(sheet))) {
  sheet$seed_score <- predict_selection(sheet, seed_m, link = TRUE)
} else { message("No usable seed model yet; seeding with a rank blend."); sheet$seed_score <- sheet$seed_score }

# --- Automatic bids: the conference leader (conference win %, ties broken by rating) ---------------
aq <- sheet %>% filter(!is.na(conference)) %>%
  group_by(conference) %>%
  arrange(desc(coalesce(conf_wp, 0)), desc(conf_w), desc(net), .by_group = TRUE) %>%
  slice_head(n = 1) %>% ungroup() %>% mutate(bid_type = "Automatic")

# --- At-large bids: best remaining teams by selection probability ---------------------------------
n_at_large <- cfg$field_size - nrow(aq)
at_large <- sheet %>% filter(!team_id %in% aq$team_id) %>%
  arrange(desc(selection_probability), net_rank) %>% slice_head(n = n_at_large) %>%
  mutate(bid_type = "At-Large")
field <- bind_rows(aq, at_large) %>% arrange(seed_score, net_rank)
if (nrow(field) != cfg$field_size) stop("Field has ", nrow(field), " teams, expected ", cfg$field_size)

# --- Opening round: lowest-ranked automatic + at-large teams, paired into games ---------------------
n_open <- cfg$opening_per_type
pair_games <- function(df, label) {
  df <- df %>% arrange(seed_score) %>% slice_tail(n = n_open) %>%      # worst n_open by seed score
    arrange(seed_score) %>% mutate(game_key = paste(label, ceiling(row_number() / 2)))
  df
}
open_df <- bind_rows(pair_games(field %>% filter(bid_type == "Automatic"), "AQ"),
                     pair_games(field %>% filter(bid_type == "At-Large"), "AL"))
games_tbl <- open_df %>% group_by(game_key) %>%
  summarise(strength = mean(seed_score), .groups = "drop") %>%
  arrange(strength) %>% mutate(k = row_number(),
    seed = 14L + (k - 1L) %/% 4L,
    j = (k - 1L) %% 4L + 1L,
    region = cfg$regions[if_else(seed == 15L, 5L - j, j)],       # snake the regions on each line
    opening_round_group = paste("Opening Round Game", k))
open_df <- open_df %>% left_join(games_tbl %>% select(game_key, seed, region, opening_round_group), by = "game_key") %>%
  mutate(opening_round = TRUE) %>% select(-game_key)

# --- Everyone else gets a bye: S-curve across the four regions ----------------------------------------
byes <- field %>% filter(!team_id %in% open_df$team_id) %>% arrange(seed_score, net_rank) %>%
  mutate(i = row_number(), seed = (i - 1L) %/% 4L + 1L, p = (i - 1L) %% 4L + 1L,
         region = cfg$regions[if_else(seed %% 2L == 1L, p, 5L - p)],
         opening_round = FALSE, opening_round_group = NA_character_) %>% select(-i, -p)

fmt <- function(w, l) paste0(w, "-", l)
decorate <- function(d) d %>% mutate(
  record = fmt(w, l), conf_record = fmt(conf_w, conf_l),
  q1 = fmt(q1_w, q1_l), q2 = fmt(q2_w, q2_l), q3 = fmt(q3_w, q3_l), q4 = fmt(q4_w, q4_l))

bracket <- bind_rows(byes, open_df) %>% decorate() %>%
  transmute(team_id, team = team_name, abbrev = team_abbrev, conference, logo, seed, region, bid_type,
            opening_round, opening_round_group, selection_probability, predicted_seed = round(seed_score, 2), net_rank, wab, sos_net,
            record, conf_record, q1, q2, q3, q4, season_year = season, season = season_label) %>%
  arrange(factor(region, levels = cfg$regions), seed, desc(selection_probability))

# --- Bubble ---------------------------------------------------------------------------------------------
last_in <- at_large %>% arrange(selection_probability) %>% slice_head(n = 4) %>% mutate(status = "Last Four In")
outside <- sheet %>% filter(!team_id %in% field$team_id) %>% arrange(desc(selection_probability), net_rank) %>%
  slice_head(n = 8) %>% mutate(status = c(rep("First Four Out", 4), rep("Next Four Out", 4)))
bubble <- bind_rows(last_in, outside) %>% decorate() %>%
  transmute(team_id, team = team_name, abbrev = team_abbrev, conference, logo, status,
            selection_probability, net_rank, wab, record, q1, q2, q3, q4)

team_sheet <- sheet %>% decorate() %>% arrange(net_rank) %>%
  transmute(team_id, team = team_name, abbrev = team_abbrev, conference, logo, net_rank, net, off, def, barthag,
            rating_source = src, wab, wab_rank, sos_net, record, conf_record, q1, q2, q3, q4, selection_probability,
            in_field = team_id %in% field$team_id)

write_csv(bracket, file.path(out_dir, "bracketology_teams.csv"))
write_csv(bubble, file.path(out_dir, "bracketology_bubble.csv"))
write_csv(team_sheet %>% mutate(across(where(is.double), ~ round(.x, 4))), file.path(out_dir, "bracketology_sheet.csv"))
write_json(list(
  season = season_label, season_year = season, status = status, as_of = as.character(cutoff),
  ratings_source = ratings_source, quads_source = quads_source,
  updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  field_size = nrow(bracket), automatic_qualifiers = nrow(aq), at_large = nrow(at_large),
  opening_round_games = nrow(games_tbl),
  model_trained_at = tryCatch(fromJSON(file.path(out_dir, "model", "selection_model_meta.json"))$trained_at, error = function(e) NA)),
  meta_path, auto_unbox = TRUE, pretty = TRUE, na = "null")   # written last
message("Bracketology ", season_label, " (", status, ", as of ", cutoff, "): ", nrow(bracket), " teams, ",
        nrow(aq), " AQ, ", nrow(at_large), " at-large, ", nrow(games_tbl), " opening-round games.")
