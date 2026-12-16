# historical_bracketology.R  --  run once a year (after the tournament) via historical_bracketology.yml
# Trains the at-large selection model from YOUR OWN season files (data/mbb/<season>/games.csv.gz):
#   * resume as of each Selection Sunday (rating, WAB, Q1 wins, bad losses, SOS ...)
#   * label = did the team make the NCAA field (inferred from tournament-week neutral-site games)
# No outside website is used. Seasons whose field can't be reconstructed exactly are skipped.

suppressPackageStartupMessages({ library(dplyr); library(readr); library(jsonlite); library(glmnet) })
source("mbb_bracket_lib.R")

out_dir <- "data/bracketology"
hist_dir <- file.path(out_dir, "historical"); model_dir <- file.path(out_dir, "model")
dir.create(hist_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

cur_year <- as.integer(format(Sys.Date(), "%Y")); cur_month <- as.integer(format(Sys.Date(), "%m"))
current_season <- if (cur_month >= 11) cur_year + 1L else cur_year
seasons <- setdiff(2009:(current_season - 1L), c(2020L, 2021L))   # no 2020 tournament; 2021 was a bubble

rows <- list()
for (s in seasons) {
  p <- file.path("data/mbb", s, "games.csv.gz")
  if (!file.exists(p)) { message(s, ": no games file, skipping"); next }
  games <- read_games(p)
  field <- tournament_field(games, s)
  if (is.null(field)) { message(s, ": could not reconstruct the NCAA field exactly, skipping"); next }
  sheet <- build_team_sheets(games, selection_sunday(s))
  # Bubble-zone teams only: small-conference champions rated far outside the bubble would otherwise
  # teach the model "bad teams get in", which is an auto-bid effect, not an at-large one.
  rows[[as.character(s)]] <- sheet %>% filter(net_rank <= 100) %>%
    mutate(season = s, selected = as.integer(team_id %in% field))
  message(s, ": field of ", length(field), " | bubble-zone rows ", nrow(rows[[as.character(s)]]),
          " | selected in zone ", sum(rows[[as.character(s)]]$selected))
}
train <- bind_rows(rows)
if (length(rows) < 5) stop("Only ", length(rows), " usable seasons; need at least 5.")
train <- train %>% filter(if_all(all_of(MODEL_FEATURES), ~ is.finite(.x)))

x <- as.matrix(train[, MODEL_FEATURES]); y <- train$selected
foldid <- match(train$season, sort(unique(train$season)))           # leave-one-season-out
cv <- cv.glmnet(x, y, family = "binomial", alpha = 0, foldid = foldid, keep = TRUE,
                type.measure = "deviance")
b <- as.matrix(coef(cv, s = "lambda.min"))
coefs <- setNames(as.numeric(b[MODEL_FEATURES, 1]), MODEL_FEATURES)

# Out-of-season check: in each held-out season, how many of the actual field (inside the bubble zone)
# are in the model's top-N, where N = the number of real selections in that zone?
oof <- cv$fit.preval[, which(cv$lambda == cv$lambda.min)]
check <- train %>% mutate(oof = oof) %>% group_by(season) %>%
  summarise(n_field = sum(selected),
            hit = sum(selected[order(-oof)][seq_len(n_field)]), .groups = "drop") %>%
  mutate(hit_rate = round(hit / n_field, 3))
print(as.data.frame(check))

write_csv(train %>% select(season, team_id, all_of(MODEL_FEATURES), net_rank, selected),
          file.path(hist_dir, "historical_selection_data.csv"))
write_json(list(intercept = as.numeric(b["(Intercept)", 1]), coefficients = as.list(coefs)),
           file.path(model_dir, "selection_model.json"), auto_unbox = TRUE, pretty = TRUE, digits = 8)
write_json(list(
  trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  seasons = sort(unique(train$season)), training_rows = nrow(train),
  features = MODEL_FEATURES, model_type = "ridge logistic regression (glmnet), leave-one-season-out lambda",
  mean_loso_hit_rate = round(mean(check$hit_rate), 3)),
  file.path(model_dir, "selection_model_meta.json"), auto_unbox = TRUE, pretty = TRUE)
message("Saved selection model trained on ", length(unique(train$season)), " seasons.")
