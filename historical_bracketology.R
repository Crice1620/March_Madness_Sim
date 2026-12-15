# Historical NCAA bracketology backfill.
# Retrieves ONLY each season's Selection Sunday snapshot from the public DuckDB archive.
# Season years are ending years (2019 = 2018-19). 2020 is intentionally excluded.

# Install any required packages that are missing in the execution environment.
required_packages <- c("dplyr", "readr", "stringr", "jsonlite", "DBI", "duckdb", "httr")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages)) {
  message("Installing missing R packages: ", paste(missing_packages, collapse = ", "))
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing_packages, dependencies = TRUE)
}

still_missing <- required_packages[!vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(still_missing)) {
  stop("Could not install required R packages: ", paste(still_missing, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(jsonlite)
  library(DBI)
  library(duckdb)
  library(httr)
})

NCAAM_DB_URL <- "https://basketball-data.billmill.org/ncaam/ncaam.duckdb"
NCAA_API_BASE <- "https://ncaa-api.henrygd.me/brackets/basketball-men/d1/"

team_aliases <- c(
  "Ole Miss" = "Mississippi",
  "UConn" = "Connecticut",
  "McNeese" = "McNeese St.",
  "Omaha" = "Nebraska Omaha"
)

normalize_team <- function(x) {
  x <- as.character(x)
  stringr::str_replace_all(stringr::str_to_lower(x), "[^a-z0-9]", "")
}

apply_team_aliases <- function(x) {
  x <- as.character(x)
  hit <- x %in% names(team_aliases)
  x[hit] <- unname(team_aliases[x[hit]])
  x
}

clean_colnames <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  make.unique(x, sep = "_")
}

connect_torvik_db <- function() {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  tryCatch({
    DBI::dbExecute(con, "INSTALL httpfs")
    DBI::dbExecute(con, "LOAD httpfs")
    DBI::dbExecute(con, paste0("ATTACH '", NCAAM_DB_URL, "' AS ncaam (READ_ONLY)"))
  }, error = function(e) {
    DBI::dbDisconnect(con, shutdown = TRUE)
    stop("Could not connect to the public college basketball DuckDB archive: ", conditionMessage(e), call. = FALSE)
  })
  con
}

get_torvik_snapshot <- function(con, year, cutoff_date) {
  cutoff_sql <- as.character(as.Date(cutoff_date))
  sql <- paste0(
    "SELECT * FROM ncaam.torvik_ratings_daily ",
    "WHERE season = ", as.integer(year), " ",
    "AND date = (SELECT MAX(date) FROM ncaam.torvik_ratings_daily ",
    "WHERE season = ", as.integer(year), " AND date <= DATE '", cutoff_sql, "')"
  )
  dat <- DBI::dbGetQuery(con, sql)
  if (!nrow(dat)) stop("No Torvik daily snapshot found for season ", year,
                       " on or before ", cutoff_sql, ".")
  names(dat) <- clean_colnames(names(dat))
  required <- c("team", "date", "barthag", "adj_oe", "adj_de", "wab")
  missing <- setdiff(required, names(dat))
  if (length(missing)) stop("Torvik archive is missing expected columns for ", year, ": ", paste(missing, collapse = ", "))

  out <- dat %>% transmute(
    snapshot_date = as.Date(date),
    team = as.character(team),
    rank = NA_real_,
    barthag = suppressWarnings(as.numeric(barthag)),
    adjoe = suppressWarnings(as.numeric(adj_oe)),
    adjde = suppressWarnings(as.numeric(adj_de)),
    wab = suppressWarnings(as.numeric(wab))
  ) %>%
    arrange(desc(barthag), team) %>%
    mutate(rank = as.numeric(base::rank(-barthag, ties.method = "min"))) %>%
    distinct(team, .keep_all = TRUE)

  if (nrow(out) < 300) stop("Only ", nrow(out), " teams returned for ", year, "; expected a full Division I snapshot.")
  out
}

fetch_ncaa_tournament_teams <- function(year) {
  url <- paste0(NCAA_API_BASE, year)
  response <- httr::GET(url, httr::timeout(45), httr::user_agent("Mozilla/5.0 bracketology research"))
  httr::stop_for_status(response)
  payload <- jsonlite::fromJSON(httr::content(response, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  games <- payload$championships[[1]]$games
  if (is.null(games) || !length(games)) stop("NCAA API returned no bracket games for ", year)
  rows <- lapply(games, function(game) {
    lapply(game$teams, function(team) data.frame(
      tournament_year = as.integer(year),
      team = as.character(team$nameFull),
      team_short = as.character(team$nameShort),
      seed = suppressWarnings(as.integer(team$seed)),
      stringsAsFactors = FALSE
    )) %>% bind_rows()
  }) %>% bind_rows() %>% distinct(tournament_year, team_short, .keep_all = TRUE)
  if (nrow(rows) < 64 || anyNA(rows$seed)) stop("NCAA bracket data looks incomplete for ", year)
  rows
}

# Selection Sunday dates. Add the next completed season here after its tournament.
selection_sundays <- c(
  `2019` = "2019-03-17",
  `2021` = "2021-03-14",
  `2022` = "2022-03-13",
  `2023` = "2023-03-12",
  `2024` = "2024-03-17",
  `2025` = "2025-03-16",
  `2026` = "2026-03-15"
)

base_dir <- "data/bracketology"
historical_dir <- file.path(base_dir, "historical")
model_dir <- file.path(base_dir, "model")
dir.create(historical_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

current_year <- as.integer(format(Sys.Date(), "%Y"))
current_month <- as.integer(format(Sys.Date(), "%m"))
active_season_year <- if (current_month >= 7L) current_year + 1L else current_year
completed_years <- as.integer(names(selection_sundays))
completed_years <- completed_years[completed_years < active_season_year]

con <- connect_torvik_db()

for (yr in completed_years) {
  season_file <- file.path(historical_dir, paste0("torvik_", yr, ".csv"))
  if (file.exists(season_file)) {
    message("Historical Selection Sunday snapshot already exists for ", yr, "; skipping download.")
    next
  }

  message("Downloading Selection Sunday snapshot for ", yr, "...")
  cutoff <- as.Date(selection_sundays[[as.character(yr)]])
  snapshot <- get_torvik_snapshot(con, yr, cutoff)
  bracket <- fetch_ncaa_tournament_teams(yr)

  selected_keys <- unique(normalize_team(apply_team_aliases(bracket$team_short)))
  snapshot <- snapshot %>% mutate(team_key = normalize_team(apply_team_aliases(team)))
  snapshot$selected <- as.integer(snapshot$team_key %in% selected_keys)

  unmatched <- bracket$team_short[!normalize_team(apply_team_aliases(bracket$team_short)) %in% snapshot$team_key]
  if (sum(snapshot$selected, na.rm = TRUE) < 64 || length(unmatched) > 4) {
    stop("Tournament-team matching failed for ", yr, ". Matched ", sum(snapshot$selected),
         " teams; unmatched: ", paste(unmatched, collapse = ", "))
  }

  snapshot <- snapshot %>% mutate(
    tournament_year = as.integer(yr),
    season = sprintf("%d-%02d", yr - 1L, yr %% 100L)
  ) %>% select(tournament_year, season, snapshot_date, team, rank, barthag, adjoe, adjde, wab, selected)

  readr::write_csv(snapshot, season_file)
  message("  Saved ", nrow(snapshot), " teams | snapshot ", unique(snapshot$snapshot_date),
          " | tournament teams matched: ", sum(snapshot$selected))
}

DBI::dbDisconnect(con, shutdown = TRUE)

# Rebuild the combined training file from the per-season Selection Sunday files.
season_files <- file.path(historical_dir, paste0("torvik_", completed_years, ".csv"))
season_files <- season_files[file.exists(season_files)]
if (!length(season_files)) stop("No historical Selection Sunday CSVs are available.")
historical <- bind_rows(lapply(season_files, readr::read_csv, show_col_types = FALSE)) %>%
  distinct(tournament_year, team, .keep_all = TRUE) %>%
  arrange(tournament_year, rank)

historical_file <- file.path(historical_dir, "historical_selection_data.csv")
readr::write_csv(historical, historical_file)

feature_columns <- c("rank", "barthag", "adjoe", "adjde", "wab")
train <- historical %>%
  mutate(across(all_of(feature_columns), ~ suppressWarnings(as.numeric(.x)))) %>%
  filter(if_all(all_of(feature_columns), ~ !is.na(.x)))
if (nrow(train) < 500 || length(unique(train$selected)) < 2) {
  stop("Not enough complete historical team-season rows to train the selection model. Training rows: ", nrow(train))
}

selection_model <- stats::glm(
  selected ~ rank + barthag + adjoe + adjde + wab,
  data = train,
  family = stats::binomial(link = "logit")
)
saveRDS(selection_model, file.path(model_dir, "selection_model.rds"))
jsonlite::write_json(list(
  trained_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
  seasons = sort(unique(train$tournament_year)),
  training_rows = nrow(train),
  selected_rows = sum(train$selected),
  features = feature_columns,
  model_type = "logistic_regression",
  torvik_cutoff = "Selection Sunday snapshot"
), file.path(model_dir, "selection_model_meta.json"), auto_unbox = TRUE, pretty = TRUE)

message("Historical backfill and model training complete.")
message("Saved per-season Selection Sunday files in: ", historical_dir)
message("Saved combined training data: ", historical_file)
message("Saved model: ", file.path(model_dir, "selection_model.rds"))
