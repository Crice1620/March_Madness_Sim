    rank = suppressWarnings(as.numeric(rank)),
    barthag = suppressWarnings(as.numeric(barthag)),
    adjoe = suppressWarnings(as.numeric(adjoe)),
    adjde = suppressWarnings(as.numeric(adjde)),
    wab = suppressWarnings(as.numeric(wab))
  )
  out
}

# =============================================================================
# SCRIPT
# =============================================================================

# Historical bracketology backfill + model training.
# Run annually after the NCAA tournament has concluded.


base_dir <- "data/bracketology"
historical_dir <- file.path(base_dir, "historical")
model_dir <- file.path(base_dir, "model")
dir.create(historical_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

# Selection Sunday dates are the information cutoff for each historical season.
selection_sundays <- c(
  `2019` = "2019-03-17",
  `2021` = "2021-03-14",
  `2022` = "2022-03-13",
  `2023` = "2023-03-12",
  `2024` = "2024-03-17",
  `2025` = "2025-03-16",
  `2026` = "2026-03-15"
)

current_calendar_year <- as.integer(format(Sys.Date(), "%Y"))
current_month <- as.integer(format(Sys.Date(), "%m"))
active_season_year <- if (current_month >= 7L) current_calendar_year + 1L else current_calendar_year
completed_years <- as.integer(names(selection_sundays))
completed_years <- completed_years[completed_years < active_season_year]

historical_file <- file.path(historical_dir, "historical_selection_data.csv")
existing <- if (file.exists(historical_file)) {
  readr::read_csv(historical_file, show_col_types = FALSE)
} else {
  tibble::tibble()
}
if (nrow(existing) && !all(c("tournament_year", "team", "selected") %in% names(existing))) {
  stop("Existing historical_selection_data.csv has an unexpected schema. Move it aside and rerun backfill.")
}
existing_years <- if (nrow(existing)) unique(existing$tournament_year) else integer(0)

new_rows <- list()
for (yr in completed_years) {
  if (yr %in% existing_years) {
    message("Historical season ", yr, " already exists; skipping.")
    next
  }

  message("Building historical training rows for ", yr, "...")
  cutoff <- as.Date(selection_sundays[[as.character(yr)]])
  daily <- read_torvik_daily_archive(yr)
  snapshot_cutoff <- max(daily$snapshot_date[daily$snapshot_date <= cutoff], na.rm = TRUE)
  if (!is.finite(as.numeric(snapshot_cutoff))) stop("No Torvik snapshot on or before Selection Sunday for ", yr)
  snapshot <- daily %>% filter(snapshot_date == snapshot_cutoff) %>%
    arrange(rank) %>% distinct(team, .keep_all = TRUE)

  bracket <- fetch_ncaa_tournament_teams(yr)
  selected_keys <- unique(normalize_team(apply_team_aliases(bracket$team_short)))
  snapshot <- snapshot %>% mutate(team_key = normalize_team(apply_team_aliases(team)))
  snapshot$selected <- as.integer(snapshot$team_key %in% selected_keys)

  # Retain every D-I team in the Torvik snapshot, not just tournament participants.
  snapshot <- snapshot %>% mutate(
    tournament_year = as.integer(yr),
    season = sprintf("%d-%02d", yr - 1L, yr %% 100L)
  ) %>% select(tournament_year, season, snapshot_date, team, rank, barthag, adjoe, adjde, wab, selected)

  if (sum(snapshot$selected, na.rm = TRUE) < 64) {
    unmatched <- bracket$team_short[!normalize_team(apply_team_aliases(bracket$team_short)) %in% snapshot$team_key]
    stop("Only ", sum(snapshot$selected), " tournament teams matched in ", yr,
         ". Unmatched tournament names: ", paste(unmatched, collapse = ", "))
  }
  new_rows[[as.character(yr)]] <- snapshot
  message("  Snapshot: ", snapshot_cutoff, " | teams: ", nrow(snapshot),
          " | tournament teams matched: ", sum(snapshot$selected))
}

if (length(new_rows)) existing <- bind_rows(existing, bind_rows(new_rows))
if (!nrow(existing)) stop("No historical training data exists after backfill.")
existing <- existing %>% distinct(tournament_year, team, .keep_all = TRUE) %>% arrange(tournament_year, rank)
readr::write_csv(existing, historical_file)

# Fit a transparent logistic selection model using only pre-tournament Torvik metrics.
train <- prepare_features(existing) %>% filter(if_all(all_of(feature_columns), ~ !is.na(.x)))
if (nrow(train) < 500 || length(unique(train$selected)) < 2) {
  stop("Not enough complete historical team-season rows to train the selection model.")
}
selection_model <- stats::glm(
  selected ~ rank + barthag + adjoe + adjde + wab,
  data = train,
  family = stats::binomial(link = "logit")
)

saveRDS(selection_model, file.path(model_dir, "selection_model.rds"))
metadata <- list(
  trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  seasons = sort(unique(train$tournament_year)),
  training_rows = nrow(train),
  selected_rows = sum(train$selected),
  features = feature_columns,
  model_type = "logistic_regression",
  torvik_cutoff = "Selection Sunday snapshot"
)
jsonlite::write_json(metadata, file.path(model_dir, "selection_model_meta.json"), auto_unbox = TRUE, pretty = TRUE)

message("Historical backfill and model training complete.")
message("Saved: ", historical_file)
message("Saved: ", file.path(model_dir, "selection_model.rds"))
