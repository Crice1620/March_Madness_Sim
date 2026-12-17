# Daily NCAA bracketology projection.
# Pulls the current-season Bart Torvik committee sheets and conference standings.
# Uses the models created by historical_bracketology.R.
#
# Outputs:
#   data/bracketology/daily/torvik_today.csv
#   data/bracketology/bracketology_teams.csv
#   data/bracketology/bracketology_bubble.csv
#   data/bracketology/bracketology_meta.json

required_packages <- c("toRvik", "dplyr", "readr", "stringr", "jsonlite", "purrr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing_packages, dependencies = TRUE)
}
still_missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(still_missing)) {
  stop("Could not install required packages: ",
       paste(still_missing, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(purrr)
})

# College basketball seasons are labeled by ending year.
today <- Sys.Date()
year_now <- as.integer(format(today, "%Y"))
month_now <- as.integer(format(today, "%m"))
season_year <- if (month_now >= 7L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)

base_dir <- "data/bracketology"
daily_dir <- file.path(base_dir, "daily")
historical_dir <- file.path(base_dir, "historical")
model_dir <- file.path(base_dir, "model")
dir.create(daily_dir, recursive = TRUE, showWarnings = FALSE)

model_file <- file.path(model_dir, "bracketology_models.rds")
meta_file <- file.path(model_dir, "model_meta.json")
if (!file.exists(model_file)) {
  stop("Model file not found. Run historical_bracketology.R first: ", model_file)
}
models <- readRDS(model_file)
model_meta <- if (file.exists(meta_file)) {
  jsonlite::read_json(meta_file, simplifyVector = TRUE)
} else {
  list()
}

# Current team-sheet metrics.
raw_sheet <- tryCatch(
  toRvik::bart_tourney_sheets(year = season_year),
  error = function(e) {
    stop("Could not retrieve current Torvik team sheets for ", season_year,
         ": ", conditionMessage(e), call. = FALSE)
  }
)
ratings <- as.data.frame(raw_sheet, stringsAsFactors = FALSE)
names(ratings) <- tolower(names(ratings))

required_sheet_columns <- c(
  "team", "seed", "net", "kpi", "sor", "res_avg", "bpi", "kp", "sag",
  "qual_avg", "q1a", "q1", "q2", "q1_2", "q3", "q4"
)
missing_sheet_columns <- setdiff(required_sheet_columns, names(ratings))
if (length(missing_sheet_columns)) {
  stop("Current Torvik sheet is missing columns: ",
       paste(missing_sheet_columns, collapse = ", "))
}

parse_record <- function(x) {
  x <- as.character(x)
  m <- stringr::str_match(x, "^\\s*(\\d+)\\s*-\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}

for (q in c("q1a", "q1", "q2", "q3", "q4")) {
  rec <- parse_record(ratings[[q]])
  ratings[[paste0(q, "_wins")]] <- rec$wins
  ratings[[paste0(q, "_losses")]] <- rec$losses
}

ratings <- ratings %>%
  mutate(
    team = as.character(team),
    across(
      c(net, kpi, sor, res_avg, bpi, kp, sag, qual_avg,
        q1a_wins, q1a_losses, q1_wins, q1_losses,
        q2_wins, q2_losses, q3_wins, q3_losses, q4_wins, q4_losses),
      ~ suppressWarnings(as.numeric(.x))
    )
  ) %>%
  distinct(team, .keep_all = TRUE)

if (nrow(ratings) < 300L) {
  stop("Only ", nrow(ratings),
       " teams returned in the current Torvik sheet; expected a full Division I table.")
}

# Attach current conference abbreviations from T-Rank ratings.
trank <- tryCatch(
  toRvik::bart_ratings(year = season_year),
  error = function(e) {
    stop("Could not retrieve current Torvik conference ratings: ",
         conditionMessage(e), call. = FALSE)
  }
) %>%
  as.data.frame(stringsAsFactors = FALSE) %>%
  select(team, conf) %>%
  distinct(team, .keep_all = TRUE)

ratings <- ratings %>% left_join(trank, by = "team")
if (sum(!is.na(ratings$conf)) < 300L) {
  stop("Could not match conference abbreviations to most current team sheets.")
}

# Identify the current conference standings leader in each conference.
# Conference record is the primary sort; conference Barthag breaks ties.
parse_conf_record <- function(x) {
  x <- as.character(x)
  m <- stringr::str_match(x, "^\\s*(\\d+)\\s*-\\s*(\\d+)\\s*$")
  w <- suppressWarnings(as.numeric(m[, 2]))
  l <- suppressWarnings(as.numeric(m[, 3]))
  ifelse(is.na(w) | is.na(l), NA_real_, w / pmax(1, w + l))
}

conference_codes <- sort(unique(stats::na.omit(trank$conf)))
conference_tables <- purrr::map_dfr(conference_codes, function(conf_code) {
  x <- tryCatch(
    toRvik::bart_conf_stats(year = season_year, conf = conf_code),
    error = function(e) {
      stop("Could not retrieve conference standings for ", conf_code, ": ",
           conditionMessage(e), call. = FALSE)
    }
  )
  as.data.frame(x, stringsAsFactors = FALSE) %>%
    mutate(
      conf = conf_code,
      conf_win_pct = parse_conf_record(conf_rec),
      conf_barthag = suppressWarnings(as.numeric(conf_barthag))
    )
})

conference_leaders <- conference_tables %>%
  filter(!is.na(team), !is.na(conf)) %>%
  group_by(conf) %>%
  arrange(desc(conf_win_pct), desc(conf_barthag), .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(team, conf, conf_win_pct, conf_barthag) %>%
  distinct(conf, .keep_all = TRUE)

if (nrow(conference_leaders) != 32L) {
  stop("Expected 32 conference leaders, but found ", nrow(conference_leaders),
       ". Check the current Torvik conference list/standings before generating a field.")
}

ratings <- ratings %>%
  left_join(
    conference_leaders %>% transmute(team, is_auto = TRUE),
    by = "team"
  ) %>%
  mutate(is_auto = if_else(is.na(is_auto), FALSE, is_auto))

# Save the current committee sheet after adding conference and AQ information.
readr::write_csv(ratings, file.path(daily_dir, "torvik_today.csv"))

feature_columns <- models$feature_columns
for (v in feature_columns) {
  if (!v %in% names(ratings)) {
    stop("Current team sheet is missing model feature: ", v)
  }
  ratings[[v]] <- suppressWarnings(as.numeric(ratings[[v]]))
  med <- models$impute_values[[v]]
  if (is.null(med) || !is.finite(med)) med <- 0
  ratings[[v]][is.na(ratings[[v]])] <- med
}

ratings$selection_probability <- pmin(
  0.999,
  pmax(0.001, as.numeric(stats::predict(
    models$selection_model,
    newdata = ratings[, feature_columns, drop = FALSE],
    type = "response"
  )))
)

ratings$predicted_seed <- as.numeric(stats::predict(
  models$seed_model,
  newdata = ratings[, feature_columns, drop = FALSE]
))
ratings$predicted_seed <- pmin(16, pmax(1, ratings$predicted_seed))

# Automatic qualifiers are guaranteed a place; select 44 at-large teams
# from everyone else using the selection model.
automatic <- ratings %>%
  filter(is_auto) %>%
  arrange(desc(selection_probability), predicted_seed)

if (nrow(automatic) != 32L) {
  stop("Matched ", nrow(automatic), " automatic qualifiers; expected 32.")
}

at_large <- ratings %>%
  filter(!is_auto) %>%
  arrange(desc(selection_probability)) %>%
  slice_head(n = 44)

if (nrow(at_large) != 44L) {
  stop("Could only identify ", nrow(at_large), " at-large teams; expected 44.")
}

field <- bind_rows(
  automatic %>% mutate(bid_type = "Automatic"),
  at_large %>% mutate(bid_type = "At-Large")
) %>%
  distinct(team, .keep_all = TRUE)

if (nrow(field) != 76L) {
  stop("Expected a 76-team field but generated ", nrow(field), " unique teams.")
}

# Rank all 76 teams on one overall seed list before regional placement.
# The 12 lowest-ranked automatic qualifiers and 12 lowest-ranked at-large
# teams enter the 12-game Opening Round (six AQ games, six at-large games).
# The remaining 52 teams receive direct places in the 64-team first round.
regions <- c("South", "Midwest", "East", "West")

field <- field %>%
  arrange(predicted_seed, desc(selection_probability), team) %>%
  group_by(bid_type) %>%
  mutate(
    bid_type_rank = row_number(),
    bid_type_n = n(),
    opening_round = bid_type_rank > bid_type_n - 12L
  ) %>%
  ungroup() %>%
  arrange(predicted_seed, desc(selection_probability), team) %>%
  mutate(
    overall_seed = row_number(),
    # Interleave the overall list across regions to balance the top of the bracket.
    region = regions[((overall_seed - 1L) %% 4L) + 1L]
  ) %>%
  group_by(region) %>%
  arrange(overall_seed, .by_group = TRUE) %>%
  mutate(
    regional_seed = row_number(),
    opening_round_slot = if_else(
      opening_round,
      paste0("Opening Round - ", bid_type),
      NA_character_
    )
  ) %>%
  ungroup() %>%
  mutate(
    season_year = season_year,
    season = season_label,
    logo = NA_character_
  ) %>%
  select(
    team, overall_seed, regional_seed, region, bid_type,
    opening_round, opening_round_slot, bid_type_rank,
    selection_probability, predicted_seed,
    net, kpi, sor, res_avg, bpi, kp, sag, qual_avg,
    q1a, q1, q2, q1_2, q3, q4,
    logo, season_year, season
  ) %>%
  arrange(overall_seed)

if (sum(field$opening_round & field$bid_type == "Automatic") != 12L ||
    sum(field$opening_round & field$bid_type == "At-Large") != 12L ||
    sum(!field$opening_round) != 52L) {
  stop("Opening Round validation failed: expected 12 AQ, 12 at-large, and 52 direct-entry teams.")
}


bubble <- ratings %>%
  filter(!team %in% field$team) %>%
  arrange(desc(selection_probability)) %>%
  slice_head(n = 8) %>%
  mutate(
    status = if_else(row_number() <= 4L, "First Four Out", "Next Four Out")
  ) %>%
  transmute(
    team, status, selection_probability, predicted_seed,
    net, kpi, sor, res_avg, bpi, kp, sag, qual_avg, conf
  )

readr::write_csv(field, file.path(base_dir, "bracketology_teams.csv"))
readr::write_csv(bubble, file.path(base_dir, "bracketology_bubble.csv"))

jsonlite::write_json(
  list(
    season = season_label,
    season_year = season_year,
    updated_at = format(Sys.time(), tz = "America/Chicago", usetz = TRUE),
    source = "Bart Torvik committee-style team sheets and T-Rank conference standings",
    team_sheet_function = "toRvik::bart_tourney_sheets",
    conference_function = "toRvik::bart_conf_stats",
    model_trained_at = if (!is.null(model_meta$trained_at_utc)) model_meta$trained_at_utc else NA_character_,
    field_size = nrow(field),
    automatic_qualifiers = sum(field$bid_type == "Automatic"),
    at_large = sum(field$bid_type == "At-Large"),
    first_four_teams = sum(field$opening_round)
  ),
  file.path(base_dir, "bracketology_meta.json"),
  auto_unbox = TRUE, pretty = TRUE, na = "null"
)

message("Daily bracketology saved for ", season_label, ".")
message("Torvik sheet rows: ", nrow(ratings))
message("Field: ", nrow(field), " | Automatic: ",
        sum(field$bid_type == "Automatic"), " | At-large: ",
        sum(field$bid_type == "At-Large"))
message("First Four teams: ", sum(field$opening_round))
