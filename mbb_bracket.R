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

# Daily bracketology projection.
# Uses current Bart Torvik ratings from hoopR and the annually trained selection model.

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

base_dir <- "data/bracketology"
model_dir <- file.path(base_dir, "model")
dir.create(base_dir, recursive = TRUE, showWarnings = FALSE)

model_file <- file.path(model_dir, "selection_model.rds")
meta_file <- file.path(model_dir, "selection_model_meta.json")
if (!file.exists(model_file)) stop("Selection model not found. Run historical_bracketology.R first.")
selection_model <- readRDS(model_file)
model_meta <- if (file.exists(meta_file)) jsonlite::read_json(meta_file, simplifyVector = TRUE) else list()

# College basketball seasons are labeled by ending year.
today <- Sys.Date()
year_now <- as.integer(format(today, "%Y"))
month_now <- as.integer(format(today, "%m"))
season_year <- if (month_now >= 7L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)

if (!requireNamespace("hoopR", quietly = TRUE)) stop("hoopR is not installed. The workflow must install the SportsDataverse development version.")
message("Downloading Bart Torvik ratings for ", season_label, "...")
ratings <- hoopR::torvik_ratings(year = season_year) %>% as.data.frame()
names(ratings) <- clean_colnames(names(ratings))

# Align hoopR's field names with the historical training features.
if (!"rank" %in% names(ratings)) {
  rank_candidate <- intersect(c("rank_2", "current_rank", "rk"), names(ratings))
  if (!length(rank_candidate)) stop("hoopR ratings did not contain a rank field.")
  ratings$rank <- ratings[[rank_candidate[[1]]]]
}
if (!"adjoe" %in% names(ratings)) {
  candidate <- intersect(c("adj_o", "adj_off"), names(ratings)); if (!length(candidate)) stop("Missing adjusted offense in hoopR ratings.")
  ratings$adjoe <- ratings[[candidate[[1]]]]
}
if (!"adjde" %in% names(ratings)) {
  candidate <- intersect(c("adj_d", "adj_def"), names(ratings)); if (!length(candidate)) stop("Missing adjusted defense in hoopR ratings.")
  ratings$adjde <- ratings[[candidate[[1]]]]
}
if (!"wab" %in% names(ratings)) ratings$wab <- NA_real_
if (!"conf" %in% names(ratings)) stop("hoopR ratings did not contain conference labels.")
if (!"team" %in% names(ratings)) stop("hoopR ratings did not contain team names.")

ratings <- prepare_features(ratings) %>%
  mutate(team = as.character(team), team_key = normalize_team(apply_team_aliases(team))) %>%
  filter(!is.na(team), !is.na(team_key)) %>%
  distinct(team_key, .keep_all = TRUE)

# WAB is sometimes missing in the current-season feed; use the historical training median in that case.
training <- readr::read_csv(file.path(base_dir, "historical", "historical_selection_data.csv"), show_col_types = FALSE)
for (v in feature_columns) {
  med <- stats::median(training[[v]], na.rm = TRUE)
  if (!is.finite(med)) med <- 0
  ratings[[v]][is.na(ratings[[v]])] <- med
}
ratings$selection_probability <- pmin(0.999, pmax(0.001, as.numeric(stats::predict(selection_model, newdata = ratings, type = "response"))))
ratings <- ratings %>% arrange(desc(selection_probability), rank)

# Identify one projected automatic qualifier per conference using projected conference win rate.
# Prefer Torvik's conference win percentage; fall back to projected conference record.
if ("conf_win_percent" %in% names(ratings)) {
  ratings$aq_metric <- suppressWarnings(as.numeric(ratings$conf_win_percent))
} else if (all(c("pro_con_w", "pro_con_l") %in% names(ratings))) {
  ratings$aq_metric <- suppressWarnings(as.numeric(ratings$pro_con_w)) /
    pmax(1, suppressWarnings(as.numeric(ratings$pro_con_w)) + suppressWarnings(as.numeric(ratings$pro_con_l)))
} else if ("con_rec" %in% names(ratings)) {
  rec <- stringr::str_match(as.character(ratings$con_rec), "(\\d+)\\s*[-–]\\s*(\\d+)")
  wins <- suppressWarnings(as.numeric(rec[, 2])); losses <- suppressWarnings(as.numeric(rec[, 3]))
  ratings$aq_metric <- wins / pmax(1, wins + losses)
} else {
  ratings$aq_metric <- NA_real_
}

conf_leaders <- ratings %>% filter(!is.na(conf), conf != "") %>%
  group_by(conf) %>% arrange(desc(aq_metric), desc(selection_probability), rank, .by_group = TRUE) %>%
  slice_head(n = 1) %>% ungroup()
if (nrow(conf_leaders) < 30) {
  stop("Only ", nrow(conf_leaders), " conference leaders were identified. Check the current hoopR conference/record fields before creating a 76-team bracket.")
}
if (nrow(conf_leaders) > 32) conf_leaders <- conf_leaders %>% arrange(desc(aq_metric), desc(selection_probability)) %>% slice_head(n = 32)
conf_leaders <- conf_leaders %>% mutate(bid_type = "Automatic")

# At-large field: highest selection probabilities excluding automatic qualifiers.
aq_keys <- conf_leaders$team_key
at_large <- ratings %>% filter(!team_key %in% aq_keys) %>% arrange(desc(selection_probability)) %>% slice_head(n = 44) %>%
  mutate(bid_type = "At-Large")

field <- bind_rows(conf_leaders, at_large) %>%
  arrange(desc(selection_probability), rank) %>%
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76) {
  stop("Expected a 76-team field but generated ", nrow(field), " teams (", nrow(conf_leaders), " automatic qualifiers and ", nrow(at_large), " at-large teams).")
}

# Twelve lowest-ranked automatic qualifiers and twelve lowest-ranked at-large teams enter the Opening Round.
opening_aq <- field %>% filter(bid_type == "Automatic") %>% arrange(selection_probability) %>% slice_head(n = 12)
opening_at <- field %>% filter(bid_type == "At-Large") %>% arrange(selection_probability) %>% slice_head(n = 12)
opening_keys <- c(opening_aq$team_key, opening_at$team_key)
field <- field %>% mutate(opening_round = team_key %in% opening_keys)

# Six games per bid type. Teams are paired from lowest to highest probability.
assign_opening_groups <- function(df, prefix) {
  df <- df %>% arrange(selection_probability)
  df$opening_round_group <- NA_character_
  if (nrow(df)) {
    for (i in seq_len(nrow(df))) df$opening_round_group[i] <- paste0(prefix, " ", ceiling(i / 2))
  }
  df
}
opening_aq <- assign_opening_groups(opening_aq, "AQ Game")
opening_at <- assign_opening_groups(opening_at, "At-Large Game")
opening_groups <- bind_rows(opening_aq, opening_at) %>% select(team_key, opening_round_group)

# Distribute the 52 bye teams across four regions, then assign regional seed order.
regions <- c("South", "Midwest", "East", "West")
bye <- field %>% filter(!opening_round) %>% arrange(desc(selection_probability)) %>%
  mutate(region = regions[(row_number() - 1L) %% 4L + 1L]) %>%
  group_by(region) %>% arrange(desc(selection_probability), .by_group = TRUE) %>%
  mutate(seed = row_number()) %>% ungroup()
opening <- field %>% filter(opening_round) %>%
  left_join(opening_groups, by = "team_key") %>%
  mutate(region = regions[(row_number() - 1L) %% 4L + 1L], seed = 14L + ((row_number() - 1L) %% 3L))

bracket <- bind_rows(bye, opening) %>%
  mutate(
    season_year = season_year,
    season = season_label,
    selection_probability = as.numeric(selection_probability),
    opening_round = as.logical(opening_round),
    logo = NA_character_
  ) %>%
  select(team, seed, region, bid_type, opening_round, opening_round_group, selection_probability, rank, barthag, adjoe, adjde, wab, logo, season_year, season) %>%
  arrange(factor(region, levels = regions), seed, desc(selection_probability))

# Bubble: next eight at-large candidates outside the 44 selected at-large teams.
bubble <- ratings %>% filter(!team_key %in% field$team_key) %>% arrange(desc(selection_probability)) %>% slice_head(n = 8) %>%
  mutate(status = if_else(row_number() <= 4, "First Four Out", "Next Four Out")) %>%
  transmute(team, status, selection_probability = as.numeric(selection_probability), rank, barthag, conf)

readr::write_csv(bracket, file.path(base_dir, "bracketology_teams.csv"))
readr::write_csv(bubble, file.path(base_dir, "bracketology_bubble.csv"))
jsonlite::write_json(list(
  season = season_label,
  season_year = season_year,
  updated_at = format(Sys.time(), tz = "America/Chicago", usetz = TRUE),
  source = "hoopR / Bart Torvik",
  model_type = "logistic regression",
  model_trained_at = model_meta$trained_at %||% NA_character_,
  field_size = nrow(bracket),
  automatic_qualifiers = nrow(conf_leaders),
  at_large = nrow(at_large)
), file.path(base_dir, "bracketology_meta.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")

message("Daily bracketology saved for ", season_label, ".")
message("Field: ", nrow(bracket), " | Opening Round: ", sum(bracket$opening_round), " | Bubble: ", nrow(bubble))
