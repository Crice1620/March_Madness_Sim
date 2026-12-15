# Shared helpers for NCAA bracketology scripts.
# Data sources: Bart Torvik daily archive / hoopR Torvik ratings and NCAA API bracket endpoint.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(jsonlite)
})

BT_ARCHIVE_BASE <- "https://barttorvik.com/timemachine/bundles/"
NCAA_API_BASE <- "https://ncaa-api.henrygd.me/brackets/basketball-men/d1/"

team_aliases <- c(
  "Ole Miss" = "Mississippi",
  "UConn" = "Connecticut",
  "McNeese" = "McNeese St.",
  "Omaha" = "Nebraska Omaha"
)

normalize_team <- function(x) {
  x <- stringr::str_to_lower(as.character(x))
  stringr::str_replace_all(x, "[^a-z0-9]", "")
}

clean_colnames <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  make.unique(x, sep = "_")
}

find_col <- function(data, candidates, required = TRUE, label = candidates[[1]]) {
  nms <- clean_colnames(names(data))
  names(data) <- nms
  hit <- candidates[candidates %in% nms]
  if (length(hit)) return(hit[[1]])
  if (required) stop("Could not identify ", label, " column. Available columns: ", paste(nms, collapse = ", "))
  NULL
}

parse_torvik_date <- function(x) {
  x <- as.character(x)
  out <- suppressWarnings(lubridate::ymd(x, quiet = TRUE))
  missing <- is.na(out)
  if (any(missing)) out[missing] <- suppressWarnings(lubridate::mdy(x[missing], quiet = TRUE))
  missing <- is.na(out)
  if (any(missing)) {
    digits <- gsub("[^0-9]", "", x[missing])
    out[missing] <- suppressWarnings(lubridate::ymd(digits, quiet = TRUE))
  }
  as.Date(out)
}

read_torvik_daily_archive <- function(year) {
  url <- paste0(BT_ARCHIVE_BASE, year, "_team_results_daily.zip")
  zip_path <- tempfile(fileext = ".zip")

  # Bart Torvik can reject the default R download user-agent. Use a browser-like
  # request and retry transient failures before stopping with the HTTP status.
  response <- httr::RETRY(
    "GET",
    url,
    httr::user_agent("Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 Chrome/131.0.0.0 Safari/537.36"),
    httr::add_headers(Referer = "https://barttorvik.com/", Accept = "application/zip,application/octet-stream,*/*"),
    httr::timeout(180),
    times = 4,
    pause_base = 2,
    pause_cap = 15,
    terminate_on = c(400, 401, 403, 404)
  )

  if (httr::status_code(response) != 200L) {
    detail <- tryCatch(
      substr(httr::content(response, "text", encoding = "UTF-8"), 1, 400),
      error = function(e) "No response body was available."
    )
    stop(
      "Bart Torvik archive request failed for ", year,
      " (HTTP ", httr::status_code(response), "). ",
      "The hosted runner may be blocked by Torvik. Response: ", detail,
      call. = FALSE
    )
  }

  writeBin(httr::content(response, "raw"), zip_path)
  members <- utils::unzip(zip_path, list = TRUE)$Name
  csv_member <- members[grepl("\\.csv$", members, ignore.case = TRUE)][1]
  if (is.na(csv_member)) stop("No CSV found in Torvik archive for ", year)
  extract_dir <- tempfile("torvik_")
  dir.create(extract_dir)
  utils::unzip(zip_path, files = csv_member, exdir = extract_dir)
  csv_path <- file.path(extract_dir, csv_member)
  dat <- readr::read_csv(csv_path, show_col_types = FALSE, progress = FALSE)
  unlink(c(zip_path, extract_dir), recursive = TRUE)
  names(dat) <- clean_colnames(names(dat))

  team_col <- find_col(dat, c("team", "team_name", "school"), label = "team")
  date_col <- find_col(dat, c("date", "snapshot_date", "as_of", "day"), label = "snapshot date")
  rank_col <- find_col(dat, c("rank", "rk", "trank", "current_rank"), label = "rank")
  barthag_col <- find_col(dat, c("barthag", "bar_thag"), label = "barthag")
  off_col <- find_col(dat, c("adjoe", "adj_o", "adj_off", "adjusted_offense"), label = "adjusted offense")
  def_col <- find_col(dat, c("adjde", "adj_d", "adj_def", "adjusted_defense"), label = "adjusted defense")
  wab_col <- find_col(dat, c("wab", "wins_above_bubble"), required = FALSE, label = "WAB")

  out <- dat %>% transmute(
    team = as.character(.data[[team_col]]),
    snapshot_date = parse_torvik_date(.data[[date_col]]),
    rank = suppressWarnings(as.numeric(.data[[rank_col]])),
    barthag = suppressWarnings(as.numeric(.data[[barthag_col]])),
    adjoe = suppressWarnings(as.numeric(.data[[off_col]])),
    adjde = suppressWarnings(as.numeric(.data[[def_col]])),
    wab = if (is.null(wab_col)) NA_real_ else suppressWarnings(as.numeric(.data[[wab_col]]))
  ) %>% filter(!is.na(team), !is.na(snapshot_date))

  if (!nrow(out)) stop("Torvik daily archive for ", year, " contained no usable dated team rows.")
  out
}

fetch_ncaa_tournament_teams <- function(year) {
  url <- paste0(NCAA_API_BASE, year)
  response <- httr::GET(url, httr::timeout(30))
  httr::stop_for_status(response)
  payload <- jsonlite::fromJSON(httr::content(response, "text", encoding = "UTF-8"), simplifyVector = FALSE)
  games <- payload$championships[[1]]$games
  if (is.null(games) || !length(games)) stop("NCAA API returned no bracket games for ", year)

  rows <- lapply(games, function(game) {
    lapply(game$teams, function(team) {
      data.frame(
        tournament_year = as.integer(year),
        team = as.character(team$nameFull),
        team_short = as.character(team$nameShort),
        seed = suppressWarnings(as.integer(team$seed)),
        stringsAsFactors = FALSE
      )
    }) %>% bind_rows()
  }) %>% bind_rows() %>%
    distinct(tournament_year, team_short, .keep_all = TRUE)

  if (nrow(rows) < 64 || anyNA(rows$seed)) stop("NCAA bracket data looks incomplete for ", year)
  rows
}

apply_team_aliases <- function(x) {
  x <- as.character(x)
  hit <- x %in% names(team_aliases)
  x[hit] <- unname(team_aliases[x[hit]])
  x
}

feature_columns <- c("rank", "barthag", "adjoe", "adjde", "wab")

prepare_features <- function(data) {
  out <- data
  out$rank <- suppressWarnings(as.numeric(out$rank))
  out$barthag <- suppressWarnings(as.numeric(out$barthag))
  out$adjoe <- suppressWarnings(as.numeric(out$adjoe))
  out$adjde <- suppressWarnings(as.numeric(out$adjde))
  out$wab <- suppressWarnings(as.numeric(out$wab))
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
