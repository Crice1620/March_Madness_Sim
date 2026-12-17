# Historical NCAA bracketology model training.
# Uses Bart Torvik committee-style team sheets for 2019 and 2021-2026.
# 2020 is excluded because the NCAA Tournament was canceled.
#
# Outputs:
#   data/bracketology/historical/torvik_YYYY.csv
#   data/bracketology/historical/historical_selection_data.csv
#   data/bracketology/model/bracketology_models.rds
#   data/bracketology/model/model_meta.json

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

# Season years are ending years: 2019 means 2018-19.
selection_years <- c(2019L, 2021L, 2022L, 2023L, 2024L, 2025L, 2026L)

base_dir <- "data/bracketology"
historical_dir <- file.path(base_dir, "historical")
model_dir <- file.path(base_dir, "model")
dir.create(historical_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

# Parse a Torvik quadrant record such as "8-3" into wins/losses.
parse_record <- function(x) {
  x <- as.character(x)
  m <- stringr::str_match(x, "^\\s*(\\d+)\\s*-\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}

prepare_sheet <- function(raw, year) {
  dat <- as.data.frame(raw, stringsAsFactors = FALSE)
  names(dat) <- tolower(names(dat))

  required <- c("team", "seed", "net", "kpi", "sor", "res_avg",
                "bpi", "kp", "sag", "qual_avg", "q1a", "q1", "q2", "q1_2", "q3", "q4")
  missing <- setdiff(required, names(dat))
  if (length(missing)) {
    stop("Torvik team sheet for ", year, " is missing columns: ",
         paste(missing, collapse = ", "))
  }

  dat <- dat %>%
    mutate(
      tournament_year = as.integer(year),
      season = sprintf("%d-%02d", year - 1L, year %% 100L),
      team = as.character(team),
      seed = suppressWarnings(as.numeric(seed)),
      selected = as.integer(!is.na(seed) & seed >= 1 & seed <= 16)
    )

  for (q in c("q1a", "q1", "q2", "q3", "q4")) {
    rec <- parse_record(dat[[q]])
    dat[[paste0(q, "_wins")]] <- rec$wins
    dat[[paste0(q, "_losses")]] <- rec$losses
  }

  dat %>%
    select(
      tournament_year, season, team, seed, selected,
      net, kpi, sor, res_avg, bpi, kp, sag, qual_avg,
      q1a_wins, q1a_losses, q1_wins, q1_losses,
      q2_wins, q2_losses, q3_wins, q3_losses, q4_wins, q4_losses,
      q1a, q1, q2, q1_2, q3, q4
    ) %>%
    mutate(across(
      c(net, kpi, sor, res_avg, bpi, kp, sag, qual_avg,
        q1a_wins, q1a_losses, q1_wins, q1_losses,
        q2_wins, q2_losses, q3_wins, q3_losses, q4_wins, q4_losses),
      ~ suppressWarnings(as.numeric(.x))
    )) %>%
    distinct(tournament_year, team, .keep_all = TRUE)
}

for (yr in selection_years) {
  season_file <- file.path(historical_dir, paste0("torvik_", yr, ".csv"))

  # Re-fetch each season so the historical files are reproducible from source.
  message("Downloading Bart Torvik committee sheets for ", yr, "...")
  raw <- tryCatch(
    toRvik::bart_tourney_sheets(year = yr),
    error = function(e) {
      stop("Could not retrieve Torvik team sheets for ", yr, ": ",
           conditionMessage(e), call. = FALSE)
    }
  )

  season_data <- prepare_sheet(raw, yr)
  if (nrow(season_data) < 300L) {
    stop("Only ", nrow(season_data), " teams returned for ", yr,
         "; expected a full Division I team-sheet table.")
  }
  if (sum(season_data$selected, na.rm = TRUE) < 64L) {
    stop("Only ", sum(season_data$selected, na.rm = TRUE),
         " tournament seeds were detected for ", yr,
         ". Check the seed column before training.")
  }

  readr::write_csv(season_data, season_file)
  message("  Saved ", nrow(season_data), " teams; ",
          sum(season_data$selected), " tournament teams.")
}

historical_files <- file.path(
  historical_dir, paste0("torvik_", selection_years, ".csv")
)
historical <- purrr::map_dfr(
  historical_files,
  ~ readr::read_csv(.x, show_col_types = FALSE)
) %>%
  distinct(tournament_year, team, .keep_all = TRUE) %>%
  arrange(tournament_year, net)

historical_file <- file.path(historical_dir, "historical_selection_data.csv")
readr::write_csv(historical, historical_file)

# Do not use the actual seed as a selection-model predictor.
# Rankings and quadrant records are the predictors for both models.
feature_columns <- c(
  "net", "kpi", "sor", "bpi", "kp", "sag",
  "q1a_wins", "q1a_losses",
  "q1_wins", "q1_losses",
  "q2_wins", "q2_losses",
  "q3_wins", "q3_losses",
  "q4_wins", "q4_losses"
)

training <- historical %>%
  mutate(across(all_of(feature_columns), ~ suppressWarnings(as.numeric(.x))))

# Median-impute predictors, saving the medians for the daily script.
impute_values <- vapply(feature_columns, function(v) {
  z <- training[[v]]
  m <- stats::median(z, na.rm = TRUE)
  if (!is.finite(m)) 0 else m
}, numeric(1))

for (v in feature_columns) {
  training[[v]][is.na(training[[v]])] <- impute_values[[v]]
}

selection_training <- training %>%
  filter(!is.na(selected), selected %in% c(0L, 1L))

if (nrow(selection_training) < 1500L ||
    length(unique(selection_training$selected)) < 2L) {
  stop("Insufficient historical rows to train selection model. Rows: ",
       nrow(selection_training))
}

selection_formula <- stats::as.formula(
  paste("selected ~", paste(feature_columns, collapse = " + "))
)
selection_model <- stats::glm(
  selection_formula,
  data = selection_training,
  family = stats::binomial(link = "logit"),
  control = stats::glm.control(maxit = 100)
)

# Train the seed model only on teams that made the tournament.
seed_training <- training %>%
  filter(selected == 1L, !is.na(seed), seed >= 1, seed <= 16)

if (nrow(seed_training) < 400L) {
  stop("Insufficient selected teams to train seed model. Rows: ",
       nrow(seed_training))
}

seed_formula <- stats::as.formula(
  paste("seed ~", paste(feature_columns, collapse = " + "))
)
seed_model <- stats::lm(seed_formula, data = seed_training)

models <- list(
  selection_model = selection_model,
  seed_model = seed_model,
  feature_columns = feature_columns,
  impute_values = impute_values,
  historical_years = selection_years,
  training_rows = nrow(selection_training),
  selected_rows = sum(selection_training$selected == 1L),
  seed_training_rows = nrow(seed_training)
)

saveRDS(models, file.path(model_dir, "bracketology_models.rds"))

meta <- list(
  trained_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  source = "Bart Torvik committee-style team sheets",
  source_function = "toRvik::bart_tourney_sheets",
  historical_years = selection_years,
  excluded_year = 2020,
  selection_model = "logistic regression",
  seed_model = "multiple linear regression, fit only on selected teams",
  selection_predictors = feature_columns,
  selection_training_rows = nrow(selection_training),
  selected_training_rows = sum(selection_training$selected == 1L),
  seed_training_rows = nrow(seed_training)
)
jsonlite::write_json(
  meta, file.path(model_dir, "model_meta.json"),
  auto_unbox = TRUE, pretty = TRUE
)

message("Historical bracketology training complete.")
message("Historical data: ", historical_file)
message("Models: ", file.path(model_dir, "bracketology_models.rds"))
