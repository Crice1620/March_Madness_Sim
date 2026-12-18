# Daily NCAA bracketology projection using Bart Torvik Team Sheets.
#
# Source files are downloaded once per date and cached untouched:
#   data/bracketology/daily/<season>/teamsheets_YYYY-MM-DD.csv
#   data/bracketology/daily/<season>/columns_now_YYYY-MM-DD.json
#   data/bracketology/daily/<season>/espn_standings_YYYY-MM-DD.json
#
# The standardized daily resume uses the same 24 feature columns as the
# historical model. No CBBData, toRvik, hoopR, or Kaggle dependency.

options(stringsAsFactors = FALSE)

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite", "httr2")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing, dependencies = NA)
}
still_missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(still_missing)) {
  stop("Could not install required packages: ", paste(still_missing, collapse = ", "),
       call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
})

# ---------------------------------------------------------------------------
# 1. Season, paths, and model
# ---------------------------------------------------------------------------

today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
year_now <- as.integer(format(today_et, "%Y"))
month_now <- as.integer(format(today_et, "%m"))
season_year <- if (month_now >= 7L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)
date_tag <- format(today_et, "%Y-%m-%d")

base_dir <- "data/bracketology"
daily_year_dir <- file.path(base_dir, "daily", as.character(season_year))
model_dir <- file.path(base_dir, "model")
output_dir <- file.path(base_dir, "output")
for (p in c(daily_year_dir, model_dir, output_dir)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

model_file <- file.path(model_dir, "bracketology_models.rds")
meta_file <- file.path(model_dir, "model_meta.json")
if (!file.exists(model_file)) {
  stop("Model file not found. Run historical_bracketology.R first: ", model_file)
}
models <- readRDS(model_file)
feature_columns <- c(
  "NET", "KPI", "SOR", "Resume_Avg", "BPI", "KP", "TRK", "Quality_Avg", "WAB",
  "Q1A_W", "Q1A_L", "Q1A_Pct", "Q1_W", "Q1_L", "Q1_Pct",
  "Q2_W", "Q2_L", "Q2_Pct", "Q3_W", "Q3_L", "Q3_Pct",
  "Q4_W", "Q4_L", "Q4_Pct"
)
seed_feature_columns <- setdiff(
  feature_columns,
  c("KPI", "SOR", "BPI", "KP", "TRK")
)
if (!identical(models$feature_columns, feature_columns)) {
  stop(
    "Historical selection-model feature schema does not match the daily Team Sheets schema. ",
    "Expected: ", paste(feature_columns, collapse = ", "),
    ". Run the updated historical workflow first."
  )
}
if (!identical(models$seed_feature_columns, seed_feature_columns)) {
  stop(
    "Historical seed-model feature schema does not match the validated 19-feature model. ",
    "Run the updated historical workflow first."
  )
}
if (is.null(models$impute_values) ||
    !all(feature_columns %in% names(models$impute_values))) {
  stop("Historical model is missing feature imputation values. Retrain it first.")
}
model_meta <- if (file.exists(meta_file)) {
  jsonlite::read_json(meta_file, simplifyVector = TRUE)
} else list()

# ---------------------------------------------------------------------------
# 2. Shared team-name normalization and file caching
# ---------------------------------------------------------------------------

team_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[’']", "", x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  aliases <- c(
    "uconn" = "connecticut",
    "university of connecticut" = "connecticut",
    "ole miss" = "mississippi",
    "mississippi rebels" = "mississippi",
    "mcneese" = "mcneese st",
    "mcneese state" = "mcneese st",
    "omaha" = "nebraska omaha",
    "utah state" = "utah st",
    "san diego state" = "san diego st",
    "boise state" = "boise st",
    "wichita state" = "wichita st",
    "north carolina state" = "nc state",
    "north carolina st" = "nc state",
    "st marys" = "saint marys",
    "south fla" = "south florida",
    "queens nc" = "queens",
    "prairie view a and m" = "prairie view",
    "prairie view am" = "prairie view",
    "north ala" = "north alabama",
    "saint marys ca" = "saint marys",
    "saint marys california" = "saint marys",
    "st johns ny" = "st johns",
    "saint johns ny" = "st johns",
    "fla atlantic" = "florida atlantic",
    "sfa" = "stephen f austin",
    "a and m corpus christi" = "texas am corpus christi",
    "northern colo" = "northern colorado",
    "northern ky" = "northern kentucky",
    "n dakota st" = "north dakota st",
    "se missouri" = "se missouri st",
    "charleston so" = "charleston southern",
    "usc upstate" = "south carolina upstate",
    "miami florida" = "miami fl",
    "cal state northridge" = "csun",
    "california state northridge" = "csun",
    "texas a and m" = "texas am",
    "jacksonville state" = "jacksonville st",
    "eastern kentucky" = "eastern ky",
    "central arkansas" = "central ark",
    "north florida" = "north fla",
    "long beach state" = "long beach st",
    "cal state fullerton" = "cal st fullerton",
    "california state fullerton" = "cal st fullerton",
    "georgia southern" = "ga southern",
    "georgia state" = "georgia st",
    "north carolina central" = "nc central",
    "col of charleston" = "college of charleston",
    "east tennessee state" = "etsu",
    "east tennessee st" = "etsu",
    "saint josephs" = "st josephs",
    "mount saint marys" = "mount st marys",
    "st francis pa" = "saint francis pa",
    "southeast missouri state" = "se missouri st",
    "southeastern louisiana" = "se louisiana",
    "texas a m corpus christi" = "texas am corpus christi",
    "uncw" = "unc wilmington",
    "liu brooklyn" = "liu",
    "long island" = "liu"
  )
  idx <- match(x, names(aliases))
  x[!is.na(idx)] <- unname(aliases[idx[!is.na(idx)]])
  x
}

download_cached <- function(url, path, label, min_bytes = 100L) {
  if (file.exists(path) && file.info(path)$size >= min_bytes) {
    message("Using cached ", label, ": ", path)
    return(invisible(path))
  }
  message("Downloading ", label, "...")
  response <- httr2::request(url) |>
    httr2::req_user_agent(
      "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36"
    ) |>
    httr2::req_headers(
      Accept = "text/csv,text/plain,application/octet-stream,*/*",
      `Accept-Language` = "en-US,en;q=0.9",
      `Cache-Control` = "no-cache",
      Pragma = "no-cache",
      Referer = "https://barttorvik.com/",
      Origin = "https://barttorvik.com",
      `Sec-Fetch-Dest` = "document",
      `Sec-Fetch-Mode` = "navigate",
      `Sec-Fetch-Site` = "same-origin",
      `Upgrade-Insecure-Requests` = "1"
    ) |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  httr2::resp_check_status(response)
  bytes <- httr2::resp_body_raw(response)
  if (length(bytes) < min_bytes) {
    stop(label, " response was unexpectedly small (", length(bytes), " bytes).")
  }
  temp <- paste0(path, ".tmp")
  con <- file(temp, open = "wb")
  writeBin(bytes, con)
  close(con)
  if (file.exists(path)) unlink(path)
  if (!file.rename(temp, path)) {
    if (file.exists(temp)) unlink(temp)
    stop("Could not save raw ", label, " to ", path)
  }
  message("Saved untouched ", label, " to ", path)
  invisible(path)
}

teamsheets_raw_file <- file.path(daily_year_dir, paste0("teamsheets_", date_tag, ".csv"))
columns_raw_file <- file.path(daily_year_dir, paste0("columns_now_", date_tag, ".json"))
standings_raw_file <- file.path(daily_year_dir, paste0("espn_standings_", date_tag, ".json"))

# Cache both Bart Torvik source files before parsing either one.
download_cached("https://barttorvik.com/teamsheets.csv",
                teamsheets_raw_file, "Bart Torvik teamsheets.csv", 1000L)
download_cached("https://barttorvik.com/columns_now.json",
                columns_raw_file, "Bart Torvik columns_now.json", 100L)

# ---------------------------------------------------------------------------
# 3. Parse the 10-column Bart Torvik Team Sheets file
# ---------------------------------------------------------------------------

torvik_names <- c(
  "Team", "NET", "KPI", "SOR", "Resume_Avg",
  "BPI", "KP", "TRK", "Quality_Avg", "WAB"
)
raw_sheets <- suppressMessages(readr::read_csv(
  teamsheets_raw_file,
  col_names = FALSE,
  col_types = readr::cols(.default = readr::col_character()),
  na = c("", "NA"),
  trim_ws = TRUE,
  show_col_types = FALSE,
  progress = FALSE
))
if (ncol(raw_sheets) != length(torvik_names)) {
  stop(
    "teamsheets.csv has ", ncol(raw_sheets), " columns; expected 10. ",
    "The untouched file is cached at ", teamsheets_raw_file,
    ". Update the column mapping only after inspecting the raw file."
  )
}
names(raw_sheets) <- torvik_names
sheets <- raw_sheets |>
  mutate(
    Team = trimws(Team),
    team_key = team_key(Team),
    across(all_of(setdiff(torvik_names, "Team")),
           ~ suppressWarnings(readr::parse_number(as.character(.x))))
  ) |>
  filter(!is.na(Team), nzchar(Team), !is.na(team_key), nzchar(team_key))

if (nrow(sheets) < 300L) {
  stop("Only ", nrow(sheets), " Division I teams parsed from teamsheets.csv; expected >300.")
}
duplicate_names <- sheets |> count(team_key) |> filter(n > 1L)
if (nrow(duplicate_names)) {
  stop("Duplicate Team Sheets team keys after alias normalization: ",
       paste(duplicate_names$team_key, collapse = ", "))
}

# ---------------------------------------------------------------------------
# 4. Parse columns_now.json into quadrant win/loss counts
# ---------------------------------------------------------------------------

columns_json <- jsonlite::fromJSON(columns_raw_file, simplifyVector = FALSE)
if (!is.list(columns_json) || length(columns_json) < 14L) {
  stop("columns_now.json did not contain the expected 14 top-level objects.")
}

map_to_table <- function(map_object, output_name) {
  if (is.null(map_object) || !is.list(map_object) || is.null(names(map_object))) {
    stop("Quadrant JSON object ", output_name, " is not a named team-to-count map.")
  }
  values <- suppressWarnings(as.numeric(unlist(map_object, use.names = FALSE)))
  teams <- names(map_object)
  if (length(teams) != length(values)) {
    stop("Could not align team names and values in quadrant map ", output_name, ".")
  }
  tibble(
    team_key = team_key(teams),
    value = values
  ) |>
    filter(!is.na(team_key), nzchar(team_key)) |>
    group_by(team_key) |>
    summarise(value = sum(value, na.rm = TRUE), .groups = "drop") |>
    rename(!!output_name := value)
}

quadrant_maps <- list(
  Q1_W = columns_json[[1]],
  Q1_L = columns_json[[2]],
  Q2_W = columns_json[[3]],
  Q2_L = columns_json[[4]],
  Q3_W = columns_json[[5]],
  Q3_L = columns_json[[6]],
  Q4_W = columns_json[[7]],
  Q4_L = columns_json[[8]],
  Q1A_W = columns_json[[13]],
  Q1A_L = columns_json[[14]]
)
quadrant_data <- sheets |> select(team_key)
for (nm in names(quadrant_maps)) {
  quadrant_data <- quadrant_data |>
    left_join(map_to_table(quadrant_maps[[nm]], nm), by = "team_key")
  quadrant_data[[nm]][is.na(quadrant_data[[nm]])] <- 0
}

for (q in c("Q1A", "Q1", "Q2", "Q3", "Q4")) {
  w <- paste0(q, "_W")
  l <- paste0(q, "_L")
  p <- paste0(q, "_Pct")
  total <- quadrant_data[[w]] + quadrant_data[[l]]
  quadrant_data[[p]] <- ifelse(total > 0, quadrant_data[[w]] / total, NA_real_)
}

resume <- sheets |>
  left_join(quadrant_data, by = "team_key") |>
  mutate(
    tournament_year = season_year,
    snapshot_date = as.character(today_et),
    season = season_label
  )

required_features <- feature_columns
missing_features <- setdiff(required_features, names(resume))
if (length(missing_features)) {
  stop("Daily resume is missing model features: ", paste(missing_features, collapse = ", "))
}
if (anyDuplicated(resume$team_key)) stop("Duplicate team keys in standardized daily resume.")

# Save the standardized daily snapshot in the same column format expected by
# historical_bracketology.R. The raw CSV and JSON remain untouched.
snapshot_file <- file.path(daily_year_dir, paste0("resume_", date_tag, ".csv"))
snapshot_is_compatible <- FALSE
if (file.exists(snapshot_file)) {
  existing_snapshot <- suppressMessages(readr::read_csv(
    snapshot_file, n_max = 1, show_col_types = FALSE, progress = FALSE
  ))
  snapshot_is_compatible <- all(c("Team", feature_columns) %in% names(existing_snapshot))
}
if (!snapshot_is_compatible) {
  if (file.exists(snapshot_file)) {
    message("Replacing today's older/incompatible standardized snapshot; raw source files remain unchanged.")
  }
  temp_snapshot <- paste0(snapshot_file, ".tmp")
  readr::write_csv(resume, temp_snapshot, na = "")
  if (!file.rename(temp_snapshot, snapshot_file)) {
    if (file.exists(temp_snapshot)) unlink(temp_snapshot)
    stop("Could not finalize daily standardized resume: ", snapshot_file)
  }
  message("Saved standardized daily resume: ", snapshot_file)
} else {
  message("Today's compatible standardized snapshot already exists; preserving it: ", snapshot_file)
}

# ---------------------------------------------------------------------------
# 5. Get conference membership / standings for provisional automatic bids
# ---------------------------------------------------------------------------

# ESPN's Division I standings endpoint returns conference groups and team
# entries in one request. Cache the raw JSON before parsing, so a parser fix
# never requires another request for the same date.
standings_url <- paste0(
  "https://site.web.api.espn.com/apis/v2/sports/basketball/",
  "mens-college-basketball/standings?region=us&lang=en&contentorigin=espn",
  "&season=", season_year, "&group=50&type=0&level=1"
)
download_cached(standings_url, standings_raw_file,
                "ESPN Division I conference standings", 100L)
standings_json <- jsonlite::fromJSON(standings_raw_file, simplifyVector = FALSE)

parse_stat_value <- function(stats, candidates) {
  if (is.null(stats) || !length(stats)) return(NA_character_)
  for (stat in stats) {
    stat_name <- tolower(gsub("[^a-z0-9]+", "", as.character(
      stat$name %||% stat$displayName %||% ""
    )))
    candidate_keys <- gsub("[^a-z0-9]+", "", tolower(candidates))
    if (stat_name %in% candidate_keys) {
      val <- stat$value
      if (is.null(val)) val <- stat$displayValue
      if (!is.null(val)) return(as.character(val))
    }
  }
  NA_character_
}

# Local null-coalescing helper used for inconsistent ESPN JSON versions.

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x

extract_standing_groups <- function(payload) {
  groups <- list()
  walk <- function(node, inherited_group = NA_character_) {
    if (!is.list(node)) return(invisible(NULL))
    group_name <- inherited_group
    if (!is.null(node$name) && is.atomic(node$name) && length(node$name) == 1L) {
      group_name <- as.character(node$name)
    } else if (!is.null(node$displayName) && is.atomic(node$displayName) &&
               length(node$displayName) == 1L) {
      group_name <- as.character(node$displayName)
    }

    entries <- NULL
    if (!is.null(node$standings$entries) && is.list(node$standings$entries)) {
      entries <- node$standings$entries
    } else if (!is.null(node$entries) && is.list(node$entries) &&
               !is.null(node$entries[[1]]$team)) {
      entries <- node$entries
    }

    if (!is.null(entries) && length(entries) && !is.na(group_name)) {
      rows <- lapply(entries, function(entry) {
        team_obj <- entry$team
        # ESPN displayName may append a mascot (e.g. "Team Wildcats").
        # location is the school name and is the best match to Torvik Team.
        team_name <- if (!is.null(team_obj$location)) team_obj$location else
          if (!is.null(team_obj$shortDisplayName)) team_obj$shortDisplayName else
            if (!is.null(team_obj$displayName)) team_obj$displayName else
              if (!is.null(team_obj$name)) team_obj$name else NULL
        if (is.null(team_name)) return(NULL)
        stats <- entry$stats
        conf_record <- parse_stat_value(stats, c("vs conf", "vs conference", "vsconf", "conference"))
        league_pct <- parse_stat_value(stats, c("league win percent", "league win pct", "leaguewinpercent"))
        wins <- parse_stat_value(stats, c("wins"))
        losses <- parse_stat_value(stats, c("losses"))
        tibble(
          conf = group_name,
          team = as.character(team_name),
          team_key = team_key(team_name),
          conf_record = conf_record,
          league_win_pct = suppressWarnings(as.numeric(league_pct)),
          conf_wins = suppressWarnings(as.numeric(str_match(conf_record, "^(\\d+)")[, 2])),
          conf_losses = suppressWarnings(as.numeric(str_match(conf_record, "[-–]\\s*(\\d+)$")[, 2])),
          overall_wins = suppressWarnings(as.numeric(wins)),
          overall_losses = suppressWarnings(as.numeric(losses))
        )
      })
      groups[[length(groups) + 1L]] <<- bind_rows(rows)
    }
    for (child in node) walk(child, group_name)
    invisible(NULL)
  }
  walk(payload)
  bind_rows(groups) |>
    filter(!is.na(team_key), nzchar(team_key), !is.na(conf), nzchar(conf)) |>
    distinct(conf, team_key, .keep_all = TRUE)
}

standings <- extract_standing_groups(standings_json)
if (nrow(standings) < 300L) {
  stop(
    "ESPN standings parser found only ", nrow(standings),
    " Division I conference team rows. Raw JSON is cached at ", standings_raw_file,
    ". Fix the parser before assigning automatic bids."
  )
}
standings <- standings |>
  mutate(conf = str_squish(conf)) |>
  filter(team_key %in% sheets$team_key)
if (nrow(standings) < 300L) {
  unmatched_standings <- setdiff(
    extract_standing_groups(standings_json)$team_key, sheets$team_key
  )
  stop(
    "Only ", nrow(standings), " ESPN teams matched Torvik. Unmatched examples: ",
    paste(head(unmatched_standings, 25), collapse = "; "),
    ". Raw JSON and Team Sheets are cached."
  )
}

# Conference leader = best conference record. Before conference games begin,
# use the best NET ranking within that conference as the provisional leader.
# This is an estimate of AQs until conference tournaments are completed.
conference_leaders <- standings |>
  left_join(sheets |> select(team_key, Team, NET, TRK, Quality_Avg, WAB), by = "team_key") |>
  group_by(conf) |>
  arrange(
    desc(coalesce(league_win_pct,
                  ifelse(!is.na(conf_wins) & !is.na(conf_losses),
                         ifelse(conf_wins + conf_losses > 0,
                                conf_wins / (conf_wins + conf_losses), NA_real_), NA_real_))),
    desc(conf_wins),
    conf_losses,
    NET,
    TRK,
    desc(Quality_Avg),
    Team,
    .by_group = TRUE
  ) |>
  slice_head(n = 1) |>
  ungroup()

# Allow explicit conference tournament champion overrides once known.
aq_override_file <- file.path(daily_year_dir, "current_aq_overrides.csv")
if (!file.exists(aq_override_file)) {
  readr::write_csv(
    tibble(conf = character(), team = character(), reason = character()),
    aq_override_file
  )
}
aq_overrides <- readr::read_csv(
  aq_override_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
if (nrow(aq_overrides)) {
  if (!all(c("conf", "team", "reason") %in% names(aq_overrides))) {
    stop("current_aq_overrides.csv must have conf, team, reason columns.")
  }
  aq_overrides <- aq_overrides |>
    mutate(conf = str_squish(conf), team_key = team_key(team))
  if (anyDuplicated(aq_overrides$conf)) {
    stop("current_aq_overrides.csv contains more than one team for a conference.")
  }
  check <- aq_overrides |>
    left_join(standings |> distinct(team_key, actual_conf = conf), by = "team_key")
  if (any(is.na(check$actual_conf) | check$actual_conf != check$conf)) {
    bad <- check |> filter(is.na(actual_conf) | actual_conf != conf)
    stop("AQ override conference/team mismatch: ",
         paste(paste0(bad$conf, "=", bad$team), collapse = "; "))
  }
  override_leaders <- aq_overrides |>
    select(conf, team_key) |>
    left_join(
      standings |>
        left_join(sheets |> select(team_key, Team, NET, KPI, SOR, Resume_Avg,
                                   BPI, KP, TRK, Quality_Avg, WAB),
                  by = "team_key"),
      by = c("conf", "team_key")
    )
  conference_leaders <- conference_leaders |>
    filter(!conf %in% aq_overrides$conf) |>
    bind_rows(override_leaders)
}

conference_leaders <- conference_leaders |>
  distinct(team_key, .keep_all = TRUE)
if (nrow(conference_leaders) != 32L) {
  stop("Expected 32 conference leaders/AQs but found ", nrow(conference_leaders),
       ". Inspect ESPN standings groups and current_aq_overrides.csv.")
}
if (any(!conference_leaders$team_key %in% sheets$team_key)) {
  stop("One or more conference leaders are not present in today's Team Sheets.")
}

# ---------------------------------------------------------------------------
# 6. Predict at-large selection and seed; build 76-team field
# ---------------------------------------------------------------------------

ratings <- resume |>
  mutate(
    selection_year = season_year,
    team = Team
  ) |>
  left_join(
    conference_leaders |> transmute(team_key, conf, conf_wins, conf_losses, is_auto = TRUE),
    by = "team_key"
  ) |>
  mutate(is_auto = if_else(is.na(is_auto), FALSE, is_auto))

for (feature in feature_columns) {
  ratings[[feature]] <- suppressWarnings(as.numeric(ratings[[feature]]))
  median_value <- models$impute_values[[feature]]
  if (is.null(median_value) || !is.finite(median_value)) median_value <- 0
  ratings[[feature]][is.na(ratings[[feature]])] <- median_value
}

ratings$selection_probability <- pmin(
  0.999, pmax(0.001, as.numeric(stats::predict(
    models$selection_model,
    newdata = ratings[, feature_columns, drop = FALSE],
    type = "response"
  )))
)
ratings$predicted_seed <- pmin(
  16, pmax(1, as.numeric(stats::predict(
    models$seed_model,
    newdata = ratings[, seed_feature_columns, drop = FALSE]
  )))
)

automatic <- ratings |>
  filter(is_auto) |>
  arrange(desc(selection_probability), predicted_seed, team)
if (nrow(automatic) != 32L) {
  stop("Matched ", nrow(automatic), " automatic qualifiers; expected 32.")
}
at_large <- ratings |>
  filter(!is_auto) |>
  arrange(desc(selection_probability), predicted_seed, team) |>
  slice_head(n = 44)
if (nrow(at_large) != 44L) {
  stop("Could only identify ", nrow(at_large), " at-large teams; expected 44.")
}

# Lowest 12 AQs and lowest 12 at-large teams play in the First Four.
automatic <- automatic |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    bid_type = "Automatic",
    bid_type_rank = row_number(),
    opening_round = bid_type_rank > 20L
  )
at_large <- at_large |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    bid_type = "At-Large",
    bid_type_rank = row_number(),
    opening_round = bid_type_rank > 32L
  )

field <- bind_rows(automatic, at_large) |>
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76L) stop("Expected 76 unique teams; generated ", nrow(field), ".")

regions <- c("East", "West", "South", "Midwest")
play_in <- field |>
  filter(opening_round) |>
  group_by(bid_type) |>
  arrange(bid_type_rank, .by_group = TRUE) |>
  mutate(
    play_in_order = row_number(),
    play_in_game_in_type = pmin(play_in_order, 13L - play_in_order)
  ) |>
  ungroup() |>
  mutate(
    game_offset = if_else(bid_type == "Automatic", 0L, 6L),
    opening_round_game_number = game_offset + play_in_game_in_type,
    opening_round_game = paste0(if_else(bid_type == "Automatic", "AQ", "AL"),
                                "-", play_in_game_in_type),
    region_index = ((opening_round_game_number - 1L) %% 4L) + 1L,
    region = regions[region_index],
    regional_seed = 14L + ((opening_round_game_number - 1L) %/% 4L),
    opening_round_slot = paste0("Play-In for ", regional_seed, "-seed")
  ) |>
  select(team_key, opening_round_game, opening_round_game_number,
         region, regional_seed, opening_round_slot)

direct <- field |>
  filter(!opening_round) |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    direct_rank = row_number(),
    region_index = ((direct_rank - 1L) %% 4L) + 1L,
    region = regions[region_index],
    regional_seed = ((direct_rank - 1L) %/% 4L) + 1L,
    opening_round_game = NA_character_,
    opening_round_game_number = NA_integer_,
    opening_round_slot = NA_character_
  ) |>
  select(team_key, opening_round_game, opening_round_game_number,
         region, regional_seed, opening_round_slot)

field <- field |>
  left_join(bind_rows(direct, play_in), by = "team_key") |>
  arrange(match(region, regions), regional_seed, opening_round_game, team) |>
  mutate(
    overall_seed = row_number(),
    season_year = season_year,
    season = season_label,
    logo = NA_character_
  ) |>
  transmute(
    team, overall_seed, regional_seed, region, bid_type, opening_round,
    opening_round_game, opening_round_game_number, opening_round_slot,
    bid_type_rank, selection_probability, predicted_seed,
    aq_status = ifelse(bid_type == "Automatic",
      "Projected conference leader (not yet confirmed)",
      "At-large projection"),
    conf, conf_wins, conf_losses, NET, KPI, SOR, Resume_Avg,
    BPI, KP, TRK, Quality_Avg, WAB,
    Q1A_W, Q1A_L, Q1A_Pct, Q1_W, Q1_L, Q1_Pct,
    Q2_W, Q2_L, Q2_Pct, Q3_W, Q3_L, Q3_Pct, Q4_W, Q4_L, Q4_Pct,
    logo, season_year, season
  ) |>
  arrange(match(region, regions), regional_seed, opening_round_game, team)

if (
  sum(field$opening_round & field$bid_type == "Automatic") != 12L ||
  sum(field$opening_round & field$bid_type == "At-Large") != 12L ||
  sum(!field$opening_round) != 52L ||
  dplyr::n_distinct(field$opening_round_game[!is.na(field$opening_round_game)]) != 12L
) {
  stop("First Four validation failed: expected 12 AQ, 12 at-large, 52 direct, 12 play-in games.")
}
slot_audit <- field |> distinct(region, regional_seed) |> count(region, name = "slots")
if (nrow(slot_audit) != 4L || any(slot_audit$slots != 16L)) {
  stop("Regional slot validation failed: expected 16 bracket slots per region.")
}

bubble <- ratings |>
  filter(!team_key %in% field$team_key) |>
  arrange(desc(selection_probability)) |>
  slice_head(n = 8) |>
  mutate(status = if_else(row_number() <= 4L, "First Four Out", "Next Four Out")) |>
  transmute(
    team, status, selection_probability, predicted_seed, conf,
    NET, KPI, SOR, Resume_Avg, BPI, KP, TRK, Quality_Avg, WAB,
    Q1A_W, Q1A_L, Q1_W, Q1_L, Q2_W, Q2_L, Q3_W, Q3_L, Q4_W, Q4_L
  )

# ---------------------------------------------------------------------------
# 7. Outputs and metadata
# ---------------------------------------------------------------------------

write_csv(field, file.path(output_dir, "bracketology_teams.csv"), na = "")
write_csv(bubble, file.path(output_dir, "bracketology_bubble.csv"), na = "")
jsonlite::write_json(
  list(
    season = season_label,
    season_year = season_year,
    updated_at = format(Sys.time(), tz = "America/New_York", usetz = TRUE),
    snapshot_date = as.character(today_et),
    snapshot_file = snapshot_file,
    raw_teamsheets_file = teamsheets_raw_file,
    raw_columns_file = columns_raw_file,
    raw_espn_standings_file = standings_raw_file,
    source = "Bart Torvik teamsheets.csv + columns_now.json; ESPN Division I conference standings for conference membership and provisional AQ leaders",
    automatic_qualifier_status = "Projected from current conference standings until conference tournament champions are known; use current_aq_overrides.csv to replace a conference leader when its champion is determined.",
    automatic_qualifier_method = "Best available conference record, with Torvik ranking tie-breakers; this is a projection, not a confirmed AQ.",
    model_trained_at = if (!is.null(model_meta$trained_at_utc))
      model_meta$trained_at_utc else NA_character_,
    feature_columns = feature_columns,
    seed_feature_columns = seed_feature_columns,
    field_size = nrow(field),
    automatic_qualifiers = sum(field$bid_type == "Automatic"),
    at_large = sum(field$bid_type == "At-Large"),
    opening_round_teams = sum(field$opening_round),
    conference_groups = nrow(conference_leaders)
  ),
  file.path(output_dir, "bracketology_meta.json"),
  auto_unbox = TRUE, pretty = TRUE, na = "null"
)

message("============================================================")
message("DAILY BRACKETOLOGY COMPLETE")
message("Season: ", season_label, " | snapshot: ", date_tag)
message("Raw Team Sheets: ", teamsheets_raw_file)
message("Raw quadrant JSON: ", columns_raw_file)
message("Standardized resume: ", snapshot_file)
message("Field: ", nrow(field), " | AQ: 32 | At-large: 44")
message("First Four: 12 AQ teams + 12 at-large teams")
message("Outputs: ", output_dir)
message("============================================================")
