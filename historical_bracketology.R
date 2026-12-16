# historical_bracketology.R  --  trains the two bracketology models. Runs by itself every April (see the workflow).
#
#  1. AT-LARGE SELECTION MODEL: among teams that did NOT earn an automatic bid, who got in? Past auto bids are
#     identified from your own game files (the winner of each conference's last conference game before Selection
#     Sunday), so the model only learns what separates at-large teams.
#  2. SEED MODEL: what seed did the committee give each tournament team (auto bids included), given its resume?
#     Past seeds come from the NCAA bracket API and are cached in data/bracketology/historical/tourney_seeds.csv;
#     each run fetches any season that is missing, so nobody has to update that file by hand.
#
# Both use the same resume features: rating rank, WAB rank, full Q1-Q4 records, SOS and win %.

suppressPackageStartupMessages({ library(dplyr); library(readr); library(jsonlite); library(glmnet); library(httr) })
source("mbb_bracket_lib.R")
missing_fns <- setdiff(c("historical_auto_bids", "match_names", "build_team_sheets"), ls())
if (length(missing_fns)) stop("mbb_bracket_lib.R in the repo is out of date (missing: ", paste(missing_fns, collapse = ", "), "). Replace it with the latest version.")

# Fail early and clearly if mbb_bracket_lib.R in the repo is an older copy than these scripts expect.
.need <- c("historical_auto_bids", "match_names", "net_fetch", "build_team_sheets", "tournament_field", "predict_selection")
.missing <- .need[!vapply(.need, exists, logical(1))]
if (length(.missing)) stop("mbb_bracket_lib.R in the repo is out of date (missing: ", paste(.missing, collapse = ", "),
                           "). Replace it with the latest mbb_bracket_lib.R and run again.")
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

out_dir <- "data/bracketology"; hist_dir <- file.path(out_dir, "historical"); model_dir <- file.path(out_dir, "model")
dir.create(hist_dir, recursive = TRUE, showWarnings = FALSE); dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

cur_year <- as.integer(format(Sys.Date(), "%Y")); cur_month <- as.integer(format(Sys.Date(), "%m"))
current_season <- if (cur_month >= 11) cur_year + 1L else cur_year
# A season is "complete" once Selection Sunday + a week has passed (2020 had no tournament; 2021 was a bubble).
complete <- function(s) Sys.Date() > selection_sunday(s) + 7
seasons <- setdiff(Filter(complete, 2009:current_season), c(2020L, 2021L))

teams <- read_csv("data/mbb_app/teams.csv", show_col_types = FALSE,
                  col_types = cols(team_id = col_character(), .default = col_guess()))

save_model <- function(fit_cv, feats, path) {
  b <- as.matrix(coef(fit_cv, s = "lambda.min"))
  write_json(list(intercept = as.numeric(b["(Intercept)", 1]),
                  coefficients = as.list(setNames(as.numeric(b[feats, 1]), feats))),
             path, auto_unbox = TRUE, pretty = TRUE, digits = 8)
}

# ---- 1. Per-season resume sheets, real fields, and past auto bids --------------------------------------------
info <- list()
for (s in seasons) {
  p <- file.path("data/mbb", s, "games.csv.gz")
  if (!file.exists(p)) { message(s, ": no games file, skipping"); next }
  games <- read_games(p)
  sheet <- build_team_sheets(games, selection_sunday(s))
  field <- tournament_field(games, s)                       # NULL if the field can't be rebuilt exactly
  aq <- if (!is.null(field)) tryCatch(historical_auto_bids(games, s, field), error = function(e) { message(s, ": auto-bid inference failed: ", conditionMessage(e)); NULL }) else NULL
  info[[as.character(s)]] <- list(sheet = sheet, field = field, aq = aq)
  message(s, ": field ", length(field), " | inferred auto bids ", length(aq))
}

# ---- 2. Seeds: cached file + automatic fetch of anything missing ---------------------------------------------
seed_path <- file.path(hist_dir, "tourney_seeds.csv")
seed_cache <- if (file.exists(seed_path)) read_csv(seed_path, show_col_types = FALSE, col_types = cols(team_id = col_character(), .default = col_guess())) else
  tibble(season = integer(), team_id = character(), seed = integer(), team = character())

fetch_ncaa_seeds <- function(year, field_ids) {
  resp <- GET(paste0("https://ncaa-api.henrygd.me/brackets/basketball-men/d1/", year), timeout(30)); stop_for_status(resp)
  games <- fromJSON(content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)$championships[[1]]$games
  rows <- bind_rows(lapply(games, function(gm) bind_rows(lapply(gm$teams, function(t)
    tibble(name = as.character(t$nameShort %||% t$nameFull %||% NA_character_), seed = suppressWarnings(as.integer(t$seed %||% NA)))))))
  rows <- rows %>% filter(!is.na(name), !is.na(seed)) %>% distinct(name, .keep_all = TRUE)
  if (nrow(rows) != length(field_ids)) stop("API returned ", nrow(rows), " seeded teams; expected ", length(field_ids))
  # match only against the real field, so similar names (Michigan / Michigan St.) can't be confused
  m <- match_names(rows %>% mutate(val = 0), teams %>% filter(team_id %in% field_ids), own_val = NULL)
  if (anyNA(m$team_id) || anyDuplicated(m$team_id)) stop("could not match every seeded team to an ESPN id: ", paste(m$name[is.na(m$team_id)], collapse = ", "))
  tibble(season = as.integer(year), team_id = m$team_id, seed = m$seed, team = m$name)
}
for (s in setdiff(seasons, seed_cache$season)) {
  f <- info[[as.character(s)]]$field
  if (is.null(f)) next
  got <- tryCatch(fetch_ncaa_seeds(s, f), error = function(e) { message(s, ": seed fetch skipped (", conditionMessage(e), ")"); NULL })
  if (!is.null(got)) { seed_cache <- bind_rows(seed_cache, got); message(s, ": fetched ", nrow(got), " seeds") }
}
write_csv(seed_cache %>% arrange(season, seed), seed_path)

# ---- 3. At-large selection model ------------------------------------------------------------------------------
sel_rows <- lapply(names(info), function(k) {
  x <- info[[k]]; if (is.null(x$field) || is.null(x$aq)) return(NULL)
  x$sheet %>% filter(net_rank <= 100, !team_id %in% x$aq) %>% mutate(season = as.integer(k), selected = as.integer(team_id %in% x$field))
})
if (!length(Filter(Negate(is.null), sel_rows))) stop("No season produced a field plus inferred auto bids; check the messages above.")
train <- bind_rows(sel_rows) %>% filter(if_all(all_of(MODEL_FEATURES), ~ is.finite(.x)))
if (length(unique(train$season)) < 5) stop("Only ", length(unique(train$season)), " usable seasons for the selection model; need at least 5.")
fold_sel <- match(train$season, sort(unique(train$season)))              # leave-one-season-out
cv <- cv.glmnet(as.matrix(train[, MODEL_FEATURES]), train$selected, family = "binomial", alpha = 0, foldid = fold_sel,
                keep = TRUE, type.measure = "deviance")
oof <- cv$fit.preval[, which(cv$lambda == cv$lambda.min)]
check <- train %>% mutate(oof = oof) %>% group_by(season) %>%
  summarise(n_at_large = sum(selected), hit = sum(selected[order(-oof)][seq_len(n_at_large)]), .groups = "drop") %>%
  mutate(hit_rate = round(hit / n_at_large, 3))
print(as.data.frame(check))
save_model(cv, MODEL_FEATURES, file.path(model_dir, "selection_model.json"))
write_csv(train %>% select(season, team_id, all_of(MODEL_FEATURES), selected), file.path(hist_dir, "historical_selection_data.csv"))
write_json(list(trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE), seasons = sort(unique(train$season)),
                training_rows = nrow(train), features = MODEL_FEATURES,
                model_type = "at-large only (auto bids excluded); ridge logistic regression, leave-one-season-out",
                mean_holdout_hit_rate = round(sum(check$hit) / sum(check$n_at_large), 3)),
           file.path(model_dir, "selection_model_meta.json"), auto_unbox = TRUE, pretty = TRUE)
message("Selection model: ", length(unique(train$season)), " seasons, held-out hit rate ", round(sum(check$hit) / sum(check$n_at_large), 3))

# ---- 4. Seed model ---------------------------------------------------------------------------------------------
st <- bind_rows(lapply(unique(seed_cache$season), function(s) {
  sh <- info[[as.character(s)]]$sheet
  if (is.null(sh)) { p <- file.path("data/mbb", s, "games.csv.gz"); if (!file.exists(p)) return(NULL); sh <- build_team_sheets(read_games(p), selection_sunday(s)) }
  sh %>% inner_join(seed_cache %>% filter(season == s) %>% select(team_id, seed), by = "team_id") %>% mutate(season = s)
})) %>% filter(if_all(all_of(MODEL_FEATURES), ~ is.finite(.x)))
if (length(unique(st$season)) < 4) {
  message("Only ", length(unique(st$season)), " seasons of seeds available; skipping the seed model (the daily script will use a simple rank blend).")
} else {
  fs <- match(st$season, sort(unique(st$season)))
  cvs <- cv.glmnet(as.matrix(st[, MODEL_FEATURES]), st$seed, family = "gaussian", alpha = 0, foldid = fs, keep = TRUE)
  pr <- cvs$fit.preval[, which(cvs$lambda == cvs$lambda.min)]
  sc <- st %>% mutate(pred = pr) %>% group_by(season) %>%
    mutate(line = ceiling(rank(pred, ties.method = "first") * 16 / n() - 1e-9)) %>%
    summarise(mae = mean(abs(line - seed)), within1 = mean(abs(line - seed) <= 1), .groups = "drop")
  print(as.data.frame(sc))
  save_model(cvs, MODEL_FEATURES, file.path(model_dir, "seed_model.json"))
  write_json(list(trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE), seasons = sort(unique(st$season)), rows = nrow(st),
                  features = MODEL_FEATURES, mean_abs_error_lines = round(mean(sc$mae), 3), within_one_line = round(mean(sc$within1), 3)),
             file.path(model_dir, "seed_model_meta.json"), auto_unbox = TRUE, pretty = TRUE)
  message("Seed model: ", length(unique(st$season)), " seasons, held-out error ", round(mean(sc$mae), 2), " seed lines.")
}
