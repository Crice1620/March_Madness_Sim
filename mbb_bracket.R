# Daily NCAA bracketology projection.
# Pulls the newest available Torvik daily snapshot from the public DuckDB archive.
# Replaces data/bracketology/daily/torvik_today.csv each time this script runs.

# Install any required packages that are missing in the execution environment.
required_packages <- c("dplyr", "readr", "stringr", "jsonlite", "DBI", "duckdb")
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
})

NCAAM_DB_URL <- "https://basketball-data.billmill.org/ncaam/ncaam.duckdb"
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

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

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

get_latest_torvik_snapshot <- function(con, year) {
  sql <- paste0(
    "SELECT * FROM ncaam.torvik_ratings_daily ",
    "WHERE season = ", as.integer(year), " ",
    "AND date = (SELECT MAX(date) FROM ncaam.torvik_ratings_daily WHERE season = ", as.integer(year), ")"
  )
  dat <- DBI::dbGetQuery(con, sql)
  if (!nrow(dat)) stop("No daily Torvik snapshot is available for season ", year, ".")
  names(dat) <- clean_colnames(names(dat))
  required <- c("team", "date", "conf", "barthag", "adj_oe", "adj_de", "wab")
  missing <- setdiff(required, names(dat))
  if (length(missing)) stop("Torvik archive is missing expected columns: ", paste(missing, collapse = ", "))

  out <- dat %>% transmute(
    snapshot_date = as.Date(date),
    team = as.character(team),
    conf = as.character(conf),
    wins = suppressWarnings(as.numeric(wins)),
    losses = suppressWarnings(as.numeric(losses)),
    conf_wins = suppressWarnings(as.numeric(conf_wins)),
    conf_losses = suppressWarnings(as.numeric(conf_losses)),
    rank = NA_real_,
    barthag = suppressWarnings(as.numeric(barthag)),
    adjoe = suppressWarnings(as.numeric(adj_oe)),
    adjde = suppressWarnings(as.numeric(adj_de)),
    wab = suppressWarnings(as.numeric(wab)),
    conf_win_pct = suppressWarnings(as.numeric(conf_win_pct)),
    proj_conf_wins = suppressWarnings(as.numeric(proj_conf_wins)),
    proj_conf_losses = suppressWarnings(as.numeric(proj_conf_losses))
  ) %>%
    arrange(desc(barthag), team) %>%
    mutate(rank = as.numeric(base::rank(-barthag, ties.method = "min"))) %>%
    distinct(team, .keep_all = TRUE)

  if (nrow(out) < 300) stop("Only ", nrow(out), " teams returned in the latest Torvik snapshot; expected a full Division I field.")
  out
}

# Load the annually trained selection model.
base_dir <- "data/bracketology"
daily_dir <- file.path(base_dir, "daily")
model_dir <- file.path(base_dir, "model")
dir.create(daily_dir, recursive = TRUE, showWarnings = FALSE)

model_file <- file.path(model_dir, "selection_model.rds")
meta_file <- file.path(model_dir, "selection_model_meta.json")
training_file <- file.path(base_dir, "historical", "historical_selection_data.csv")
if (!file.exists(model_file)) stop("Selection model not found. Run historical_bracketology.R first.")
if (!file.exists(training_file)) stop("Historical training CSV not found. Run historical_bracketology.R first.")
selection_model <- readRDS(model_file)
model_meta <- if (file.exists(meta_file)) jsonlite::read_json(meta_file, simplifyVector = TRUE) else list()
training <- readr::read_csv(training_file, show_col_types = FALSE)

# College basketball seasons are labeled by ending year.
today <- Sys.Date()
year_now <- as.integer(format(today, "%Y"))
month_now <- as.integer(format(today, "%m"))
season_year <- if (month_now >= 7L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)

con <- connect_torvik_db()
ratings <- tryCatch(get_latest_torvik_snapshot(con, season_year), finally = DBI::dbDisconnect(con, shutdown = TRUE))
snapshot_date <- unique(ratings$snapshot_date)
if (length(snapshot_date) != 1L) stop("Latest Torvik query returned multiple snapshot dates.")

# Save only the most recent snapshot; overwrite yesterday's file.
today_file <- file.path(daily_dir, "torvik_today.csv")
readr::write_csv(ratings, today_file)
message("Saved latest Torvik snapshot: ", today_file, " (", snapshot_date, ")")

feature_columns <- c("rank", "barthag", "adjoe", "adjde", "wab")
for (v in feature_columns) {
  med <- stats::median(suppressWarnings(as.numeric(training[[v]])), na.rm = TRUE)
  if (!is.finite(med)) med <- 0
  ratings[[v]] <- suppressWarnings(as.numeric(ratings[[v]]))
  ratings[[v]][is.na(ratings[[v]])] <- med
}
ratings$selection_probability <- pmin(0.999, pmax(0.001,
  as.numeric(stats::predict(selection_model, newdata = ratings, type = "response"))))
ratings <- ratings %>% arrange(desc(selection_probability), rank)
ratings$team_key <- normalize_team(apply_team_aliases(ratings$team))

# Identify one projected automatic qualifier per conference.
# Use current conference win percentage where available; otherwise current conference record.
ratings$aq_metric <- suppressWarnings(as.numeric(ratings$conf_win_pct))
missing_aq <- is.na(ratings$aq_metric) & !is.na(ratings$conf_wins) & !is.na(ratings$conf_losses)
ratings$aq_metric[missing_aq] <- ratings$conf_wins[missing_aq] /
  pmax(1, ratings$conf_wins[missing_aq] + ratings$conf_losses[missing_aq])
missing_aq <- is.na(ratings$aq_metric) & !is.na(ratings$proj_conf_wins) & !is.na(ratings$proj_conf_losses)
ratings$aq_metric[missing_aq] <- ratings$proj_conf_wins[missing_aq] /
  pmax(1, ratings$proj_conf_wins[missing_aq] + ratings$proj_conf_losses[missing_aq])

conf_leaders <- ratings %>%
  filter(!is.na(conf), conf != "") %>%
  group_by(conf) %>%
  arrange(desc(aq_metric), desc(selection_probability), rank, .by_group = TRUE) %>%
  slice_head(n = 1) %>%
  ungroup()
if (nrow(conf_leaders) < 30) {
  stop("Only ", nrow(conf_leaders), " conference leaders identified. Check conference fields in the Torvik snapshot.")
}
if (nrow(conf_leaders) > 32) {
  conf_leaders <- conf_leaders %>% arrange(desc(aq_metric), desc(selection_probability)) %>% slice_head(n = 32)
}
conf_leaders <- conf_leaders %>% mutate(bid_type = "Automatic")

aq_keys <- conf_leaders$team_key
at_large <- ratings %>% filter(!team_key %in% aq_keys) %>%
  arrange(desc(selection_probability)) %>% slice_head(n = 44) %>%
  mutate(bid_type = "At-Large")

field <- bind_rows(conf_leaders, at_large) %>%
  arrange(desc(selection_probability), rank) %>%
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76) {
  stop("Expected a 76-team field but generated ", nrow(field), " teams (",
       nrow(conf_leaders), " automatic and ", nrow(at_large), " at-large).")
}

opening_aq <- field %>% filter(bid_type == "Automatic") %>% arrange(selection_probability) %>% slice_head(n = 12)
opening_at <- field %>% filter(bid_type == "At-Large") %>% arrange(selection_probability) %>% slice_head(n = 12)
opening_keys <- c(opening_aq$team_key, opening_at$team_key)
field <- field %>% mutate(opening_round = team_key %in% opening_keys)

assign_opening_groups <- function(df, prefix) {
  df <- df %>% arrange(selection_probability)
  df$opening_round_group <- paste0(prefix, " ", ceiling(seq_len(nrow(df)) / 2))
  df
}
opening_groups <- bind_rows(
  assign_opening_groups(opening_aq, "AQ Game"),
  assign_opening_groups(opening_at, "At-Large Game")
) %>% select(team_key, opening_round_group)

regions <- c("South", "Midwest", "East", "West")
bye <- field %>% filter(!opening_round) %>% arrange(desc(selection_probability)) %>%
  mutate(region = regions[(row_number() - 1L) %% 4L + 1L]) %>%
  group_by(region) %>% arrange(desc(selection_probability), .by_group = TRUE) %>%
  mutate(seed = row_number()) %>% ungroup()
opening <- field %>% filter(opening_round) %>%
  left_join(opening_groups, by = "team_key") %>%
  mutate(region = regions[(row_number() - 1L) %% 4L + 1L],
         seed = 14L + ((row_number() - 1L) %% 3L))

bracket <- bind_rows(bye, opening) %>%
  mutate(
    season_year = season_year,
    season = season_label,
    selection_probability = as.numeric(selection_probability),
    opening_round = as.logical(opening_round),
    logo = NA_character_
  ) %>%
  select(team, seed, region, bid_type, opening_round, opening_round_group,
         selection_probability, rank, barthag, adjoe, adjde, wab, logo, season_year, season) %>%
  arrange(factor(region, levels = regions), seed, desc(selection_probability))

bubble <- ratings %>% filter(!team_key %in% field$team_key) %>%
  arrange(desc(selection_probability)) %>% slice_head(n = 8) %>%
  mutate(status = if_else(row_number() <= 4, "First Four Out", "Next Four Out")) %>%
  transmute(team, status, selection_probability = as.numeric(selection_probability), rank, barthag, conf)

readr::write_csv(bracket, file.path(base_dir, "bracketology_teams.csv"))
readr::write_csv(bubble, file.path(base_dir, "bracketology_bubble.csv"))
jsonlite::write_json(list(
  season = season_label,
  season_year = season_year,
  updated_at = format(Sys.time(), tz = "America/Chicago", usetz = TRUE),
  torvik_snapshot_date = as.character(snapshot_date),
  source = "llimllib/nba_data public DuckDB archive (Bart Torvik daily ratings)",
  model_type = "logistic regression",
  model_trained_at = model_meta$trained_at %||% NA_character_,
  field_size = nrow(bracket),
  automatic_qualifiers = nrow(conf_leaders),
  at_large = nrow(at_large)
), file.path(base_dir, "bracketology_meta.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")

message("Daily bracketology saved for ", season_label, ".")
message("Torvik snapshot date: ", snapshot_date)
message("Field: ", nrow(bracket), " | Opening Round: ", sum(bracket$opening_round), " | Bubble: ", nrow(bubble))
