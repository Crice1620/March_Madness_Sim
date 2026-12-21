source("mbb_model_lib.R")
# Daily NCAA bracketology using the same PEARatings Team Sheets features as historical training.
# ESPN is used only for conference membership, standings, and team-logo lookup.

options(stringsAsFactors = FALSE)

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite", "httr2", "rvest", "hoopR")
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
# Use the calendar-year convention requested for the daily archive:
# Jan-Oct belong to the current calendar year; Nov-Dec roll to next year's
# tournament season (e.g. November 2026 -> 2027).
season_year <- if (month_now >= 11L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)
date_tag <- format(today_et, "%Y-%m-%d")
# The NCAA NET page is published through completed games. Use the previous
# calendar day so the daily NET/quadrant snapshot aligns with the game metrics.
net_snapshot_date <- today_et - 1L
net_date_tag <- format(net_snapshot_date, "%Y-%m-%d")

base_dir <- "data/bracketology"
daily_year_dir <- file.path(base_dir, "daily", as.character(season_year))
model_dir <- file.path(base_dir, "model")
output_dir <- file.path(base_dir, "output")
for (p in c(daily_year_dir, model_dir, output_dir)) {
  dir.create(p, recursive = TRUE, showWarnings = FALSE)
}

model_file <- file.path(model_dir, "bracketology_models_new_sources.rds")
meta_file <- file.path(model_dir, "model_meta_new_sources.json")
if (!file.exists(model_file)) {
  stop("New-source model file not found. Run historical_bracketology.R first: ", model_file)
}
models <- readRDS(model_file)
feature_columns <- models$feature_columns
seed_feature_columns <- models$seed_feature_columns
if (is.null(feature_columns) || is.null(seed_feature_columns) ||
    !"WAB" %in% feature_columns) {
  stop("Historical model is missing the expected Torvik feature schema including WAB. Rerun historical_bracketology.R.")
}
# Model feature definitions are loaded from the trained artifact so training
# and daily prediction cannot silently drift apart.
if (!all(feature_columns %in% c(
  "NET", "KPI", "SOR", "WAB", "Resume_Avg", "BPI", "KP", "TRK", "Quality_Avg",
  "Q1A_wins", "Q1A_losses", "Q1A_pct",
  "Q1_wins", "Q1_losses", "Q1_pct",
  "Q2_wins", "Q2_losses", "Q2_pct",
  "Q3_wins", "Q3_losses", "Q3_pct",
  "Q4_wins", "Q4_losses", "Q4_pct"
))) stop("Historical model contains an unsupported daily feature."); 

# Convert raw metrics to within-season D-I ranks. Rank 1 is always best.
# Ties receive their average rank; missing values remain missing.
rank_model_features <- function(data, features) {
  lower_is_better <- c("NET", "KPI", "SOR", "Resume_Avg", "BPI", "KP", "TRK", "Quality_Avg",
                       "Q1A_losses", "Q1_losses", "Q2_losses",
                       "Q3_losses", "Q4_losses")
  out <- data
  grouping <- split(seq_len(nrow(out)), out$tournament_year)
  for (idx in grouping) {
    for (feature in features) {
      x <- suppressWarnings(as.numeric(out[[feature]][idx]))
      out[[feature]][idx] <- if (feature %in% lower_is_better) {
        rank(x, ties.method = "average", na.last = "keep")
      } else {
        rank(-x, ties.method = "average", na.last = "keep")
      }
    }
  }
  out
}

if (!identical(models$feature_columns, feature_columns) ||
    !identical(models$seed_feature_columns, seed_feature_columns)) {
  stop("Historical model feature schema does not match its embedded daily schema. Rerun historical_bracketology.R.")
}
if (is.null(models$scaler) ||
    !identical(models$scaler$features, feature_columns)) {
  stop("Historical model is missing the matching feature scaler. Rerun historical_bracketology.R.")
}
model_meta <- if (file.exists(meta_file)) {
  jsonlite::read_json(meta_file, simplifyVector = TRUE)
} else list()

# ---------------------------------------------------------------------------
# 2. Shared team-name normalization and file caching
# ---------------------------------------------------------------------------

team_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  # Transliterate accented school names (e.g. San José State -> San Jose State)
  # before punctuation cleanup so daily source labels match ESPN directory names.
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("&", " and ", x, fixed = TRUE)
  # Remove Wikipedia reference markers (e.g. Jacksonville State[A]) before
  # normalizing punctuation and abbreviations.
  x <- gsub("\\[[^]]+\\]", "", x)
  x <- gsub("[’']", "", x)
  x <- gsub("[^a-z0-9]+", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  # Normalize common school-name variants consistently on both sources.
  x <- gsub("\\ba and m\\b", "am", x)
  x <- sub(" state$", " st", x)
  aliases <- c(
    "uconn" = "connecticut",
    "ucsb" = "uc santa barbara",
    "eastern wash" = "eastern washington",
    "nc central" = "north carolina central",
    "florida international" = "fiu",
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
    "iowa state" = "iowa st",
    "michigan state" = "michigan st",
    "murray state" = "murray st",
    "north dakota state" = "north dakota st",
    "new mexico state" = "new mexico st",
    "north carolina state" = "nc state",
    "north carolina st" = "nc state",
    "st marys" = "saint marys",
    "st johns" = "saint johns",
    "saint johns" = "st johns",
    "st josephs" = "saint josephs",
    "saint josephs" = "st josephs",
    "south fla" = "south florida",
    "prairie view a and m" = "prairie view",
    "prairie view am" = "prairie view",
    "north ala" = "north alabama",
    "saint marys ca" = "saint marys",
    "st johns ny" = "st johns",
    "saint johns ny" = "st johns",
    "fla atlantic" = "florida atlantic",
    "fau" = "florida atlantic",
    "pitt" = "pittsburgh",
    "western ky" = "western kentucky",
    "miami ohio" = "miami oh",
    "sfa" = "stephen f austin",
    "a and m corpus christi" = "texas am corpus christi",
    "texas am corpus chris" = "texas am corpus christi",
    "texas am corpus christi" = "texas am corpus christi",
    "texas a and m corpus chris" = "texas am corpus christi",
    "texas a and m corpus christi" = "texas am corpus christi",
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
    "fairleigh dickerson" = "fairleigh dickinson",
    "fdu" = "fairleigh dickinson",
    "n kentucky" = "northern kentucky",
    "eastern kentucky" = "eastern ky",
    "central arkansas" = "central ark",
    "north florida" = "north fla",
    "long beach state" = "long beach st",
    "cal state fullerton" = "cal st fullerton",
    "california state fullerton" = "cal st fullerton",
    "georgia southern" = "ga southern",
    "georgia state" = "georgia st",
    "east tennessee state" = "etsu",
    "east tennessee st" = "etsu",
    "saint josephs" = "st josephs",
    "mount saint marys" = "mount st marys",
    "st francis pa" = "saint francis pa",
    "southeast missouri state" = "southeast missouri",
    "southeast missouri st" = "southeast missouri",
    "southeast missouri state" = "southeast missouri",
    "n c state" = "nc state",
    "n c st" = "nc state",
    "nc st" = "nc state",
    "cal baptist" = "california baptist",
    "hawai i" = "hawaii",
    "southeastern louisiana" = "se louisiana",
    "texas a m corpus christi" = "texas am corpus christi",
    "uncw" = "unc wilmington",
    "liu brooklyn" = "liu",
    "long island" = "liu",
    "liu brooklyn campus" = "liu",
    # PEARatings abbreviations / legacy names versus Wikipedia's formal
    # current or historical program names.
    "usc" = "southern california",
    "southern miss" = "southern mississippi",
    "ut rio grande valley" = "utrgv",
    "texas rio grande valley" = "utrgv",
    "utrgv" = "utrgv",
    "sam houston st" = "sam houston",
    "sam houston state" = "sam houston",
    "illinois chicago" = "uic",
    "uic" = "uic",
    "cal st bakersfield" = "csu bakersfield",
    "california state bakersfield" = "csu bakersfield",
    "cal state bakersfield" = "csu bakersfield",
    "csu bakersfield" = "csu bakersfield",
    "cal state bakersfield" = "california state bakersfield",
    "umkc" = "kansas city",
    "kansas city roos" = "kansas city",
    "st francis ny" = "st francis brooklyn",
    "saint francis ny" = "st francis brooklyn",
    "st francis brooklyn" = "st francis brooklyn",
    "saint francis" = "saint francis pa",
    "saint francis university" = "saint francis pa",
    "st francis pa" = "saint francis pa",
    "st francis pa" = "saint francis pa",
    "new orleans" = "lsu new orleans",
    "lsu new orleans" = "lsu new orleans",
    "cal st northridge" = "csun",
    "the citadel" = "citadel",
    "grambling st" = "grambling",
    "grambling state" = "grambling",
    "nicholls st" = "nicholls",
    "nicholls state" = "nicholls",
    "southeast missouri st" = "southeast missouri",
    "southern" = "southern u",
    "southern university" = "southern u",
    "southern u" = "southern u",
    # Wikipedia's alignment table labels the program "UCSD".
    "uc san diego" = "ucsd",
    "university of california san diego" = "ucsd",
    "ucsd" = "ucsd",
    "queens" = "queens university of charlotte",
    "queens nc" = "queens university of charlotte",
    "queens north carolina" = "queens university of charlotte",
    "saint francis u" = "saint francis university",
    "pennsylvania" = "penn",
    "ualbany" = "albany",
    "ut martin" = "tennessee martin",
    "st peters" = "saint peters",
    "se missouri state" = "southeast missouri",
    "md eastern shore" = "maryland eastern shore",
    "saint francis bkn" = "st francis brooklyn",
    "texas am cc" = "texas am corpus christi",
    "se missouri st" = "southeast missouri"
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

# PEARatings is the daily committee-facing Team Sheets source.
# Preserve the untouched page and use the exact published column alignment.
pear_url <- "https://pearatings.com/mbb/d1/team-sheets"
pear_raw_dir <- file.path(daily_year_dir, "raw")
dir.create(pear_raw_dir, recursive = TRUE, showWarnings = FALSE)
pear_source_file <- file.path(
  pear_raw_dir, paste0("pearatings_team_sheets_source_", date_tag, ".html")
)
pearatings_snapshot_date <- today_et
force_pear_refresh <- tolower(Sys.getenv("PEARATINGS_FORCE_REFRESH", unset = "0")) %in%
  c("1", "true", "yes")
pear_fetch_failed <- FALSE

if (force_pear_refresh || !file.exists(pear_source_file)) {
  message("Downloading PEARatings Team Sheets",
          if (force_pear_refresh) " (forced refresh)..." else "...")
  pear_fetch <- tryCatch({
    response <- httr2::request(pear_url) |>
      httr2::req_user_agent(
        "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/131.0.0.0 Safari/537.36"
      ) |>
      httr2::req_headers(
        Accept = "text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8",
        "Accept-Language" = "en-US,en;q=0.9",
        "Cache-Control" = "no-cache"
      ) |>
      httr2::req_timeout(120) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform()
    httr2::resp_check_status(response)
    bytes <- httr2::resp_body_raw(response)
    if (length(bytes) < 10000L) {
      stop("PEARatings HTML response was unexpectedly small (", length(bytes), " bytes).")
    }
    temp_file <- paste0(pear_source_file, ".tmp")
    writeBin(bytes, temp_file)
    if (file.exists(pear_source_file)) unlink(pear_source_file)
    if (!file.rename(temp_file, pear_source_file)) {
      if (file.exists(temp_file)) unlink(temp_file)
      stop("Could not save PEARatings source HTML.")
    }
    TRUE
  }, error = function(e) {
    message("PEARatings retrieval failed: ", conditionMessage(e))
    FALSE
  })
  pear_fetch_failed <- !isTRUE(pear_fetch)
} else {
  message("Using today's cached PEARatings source HTML: ", pear_source_file)
}

if (pear_fetch_failed || !file.exists(pear_source_file)) {
  prior_sources <- list.files(
    pear_raw_dir,
    pattern = "^pearatings_team_sheets_source_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.html$",
    full.names = TRUE
  )
  prior_sources <- prior_sources[prior_sources != pear_source_file]
  prior_sources <- prior_sources[order(basename(prior_sources), decreasing = TRUE)]
  selected_source <- NULL
  selected_date <- NULL
  for (candidate in prior_sources) {
    candidate_date <- as.Date(sub(
      "^pearatings_team_sheets_source_([0-9]{4}-[0-9]{2}-[0-9]{2})\\.html$",
      "\\1", basename(candidate)
    ))
    candidate_data <- tryCatch(
      read_pearatings_teamsheets(candidate, season_year, candidate_date),
      error = function(e) NULL
    )
    if (!is.null(candidate_data)) {
      selected_source <- candidate
      selected_date <- candidate_date
      break
    }
  }
  if (is.null(selected_source)) {
    stop("PEARatings retrieval failed and no prior validated PEARatings snapshot exists.")
  }
  pear_source_file <- selected_source
  pearatings_snapshot_date <- selected_date
  message("Using last validated PEARatings snapshot from ",
          format(pearatings_snapshot_date, "%Y-%m-%d"))
}

net <- read_pearatings_teamsheets(
  pear_source_file, season_year, pearatings_snapshot_date
)
message("Parsed and validated ", nrow(net), " PEARatings teams from ",
        format(pearatings_snapshot_date, "%Y-%m-%d"))

team_directory_file <- file.path(
  daily_year_dir, paste0("hoopr_team_directory_", season_year, ".rds")
)
if (file.exists(team_directory_file)) {
  message("Using cached ESPN team directory: ", team_directory_file)
  team_directory <- readRDS(team_directory_file)
} else {
  message("Downloading ESPN team directory for conference/logo crosswalk...")
  team_directory <- hoopR::espn_mbb_teams(year = as.integer(season_year))
  if (is.null(team_directory) || !nrow(team_directory)) {
    stop("Could not retrieve the ESPN team directory.")
  }
  saveRDS(team_directory, team_directory_file)
}
resolve_team_keys <- function(team_names, canonical_keys) {
  vapply(team_names, function(team_name) {
    if (is.na(team_name) || !nzchar(team_name)) return(NA_character_)
    tokens <- strsplit(trimws(gsub("\\s+", " ", tolower(as.character(team_name)))), " ", fixed = TRUE)[[1]]
    candidates <- vapply(seq_along(tokens), function(n) team_key(paste(tokens[seq_len(n)], collapse = " ")), character(1))
    hits <- which(candidates %in% canonical_keys)
    if (!length(hits)) NA_character_ else candidates[[max(hits)]]
  }, character(1))
}
net$team_key <- resolve_espn_team_keys(net$Team, team_directory)

# Some NCAA school labels are shorter than the ESPN directory's canonical
# display_name (which commonly includes the mascot). For unresolved labels,
# allow a unique school-name prefix match against canonical display names.
# Keep the longest matching prefix so "Alabama A&M" does not collapse to
# "Alabama"; reject any prefix that points to multiple ESPN schools.
unresolved <- which(is.na(net$team_key) | !nzchar(net$team_key))
if (length(unresolved)) {
  directory_names <- as.character(team_directory$display_name)
  directory_keys <- team_key(directory_names)
  for (i in unresolved) {
    source_key <- team_key(net$Team[[i]])
    if (is.na(source_key) || !nzchar(source_key)) next
    source_tokens <- strsplit(source_key, " ", fixed = TRUE)[[1]]
    candidates <- vapply(seq_along(source_tokens), function(n) {
      paste(source_tokens[seq_len(n)], collapse = " ")
    }, character(1))
    matched <- lapply(candidates, function(candidate) {
      which(directory_keys == candidate |
              startsWith(directory_keys, paste0(candidate, " ")))
    })
    hit_counts <- lengths(matched)
    valid <- which(hit_counts == 1L)
    if (length(valid)) {
      best <- max(valid)
      net$team_key[[i]] <- directory_keys[matched[[best]][[1]]]
    }
  }
}

unmatched_net <- which(is.na(net$team_key) | !nzchar(net$team_key))
duplicate_net <- unique(net$team_key[!is.na(net$team_key) &
                                       duplicated(net$team_key) |
                                       !is.na(net$team_key) &
                                       duplicated(net$team_key, fromLast = TRUE)])
if (length(unmatched_net) || length(duplicate_net)) {
  unmatched_names <- net$Team[unmatched_net]
  duplicate_names <- net$Team[!is.na(net$team_key) &
                                net$team_key %in% duplicate_net]
  stop(
    "Could not uniquely match NCAA NET teams to hoopR ESPN team names. ",
    "Unmatched NCAA names (", length(unmatched_names), "): ",
    paste(head(unmatched_names, 30), collapse = "; "),
    ". Duplicate ESPN matches (", length(duplicate_names), "): ",
    paste(head(duplicate_names, 30), collapse = "; "),
    ". ESPN directory columns: ",
    paste(names(team_directory), collapse = ", "),
    ". The raw NCAA and ESPN directory snapshots are cached."
  )
}
# PEARatings provides Q1-Q4 but not the model's Q1A feature.
# Derive Q1A from the current season's game results using the same NET/location
# cutoffs used by the historical model. Cache raw team-box data for reruns.
team_box_file <- file.path(
  daily_year_dir, paste0("hoopr_team_box_", season_year, ".rds")
)
if (file.exists(team_box_file)) {
  message("Using cached hoopR team-box data: ", team_box_file)
  current_team_box <- readRDS(team_box_file)
} else {
  message("Downloading hoopR team-box data for Q1A calculation...")
  current_team_box <- hoopR::load_mbb_team_box(seasons = as.integer(season_year))
  if (is.null(current_team_box) || !nrow(current_team_box)) {
    stop("hoopR returned no team-box rows for Q1A calculation.")
  }
  saveRDS(current_team_box, team_box_file)
}
current_game_metrics <- bracketology_team_metrics(
  current_team_box, team_directory, net, pearatings_snapshot_date
)
q1a_metrics <- current_game_metrics |>
  dplyr::select(team_key, Q1A_wins, Q1A_losses, Q1A_pct)
# The PEARatings-to-ESPN crosswalk was already validated above. Reuse
# those canonical team keys directly rather than trying to rematch short names.
net$hoopr_key <- net$team_key
if (anyNA(net$hoopr_key) || anyDuplicated(net$hoopr_key)) {
  stop("Could not uniquely map PEARatings teams to hoopR Q1A metrics.")
}
net <- net |>
  dplyr::select(-Q1A_wins, -Q1A_losses, -Q1A_pct) |>
  dplyr::left_join(q1a_metrics, by = c("hoopr_key" = "team_key")) |>
  dplyr::select(-hoopr_key)
if (nrow(net) < 300L || anyNA(net$Q1A_wins) ||
    anyNA(net$Q1A_losses) || anyNA(net$Q1A_pct)) {
  stop("Q1A metrics are incomplete after joining hoopR game data.")
}

sheets <- net |>
  mutate(
    team_key = net$team_key,
    tournament_year = season_year,
    snapshot_date = as.character(pearatings_snapshot_date),
    Team = as.character(Team)
  )
resume <- sheets
missing_features <- setdiff(feature_columns, names(resume))
if (length(missing_features)) stop("Daily resume missing model features: ", paste(missing_features, collapse = ", "))
if (anyDuplicated(resume$team_key)) stop("Duplicate team keys in standardized daily resume.")
pearatings_date_tag <- format(pearatings_snapshot_date, "%Y-%m-%d")
snapshot_file <- file.path(daily_year_dir, paste0("resume_", pearatings_date_tag, ".csv"))
readr::write_csv(resume, snapshot_file, na = "")
pearatings_snapshot_file <- file.path(
  daily_year_dir,
  paste0("pearatings_team_sheets_", format(pearatings_snapshot_date, "%Y-%m-%d"), ".csv")
)
readr::write_csv(resume, pearatings_snapshot_file, na = "")
message("Saved standardized daily resume: ", snapshot_file)
message("Saved PEARatings historical-ready snapshot: ", pearatings_snapshot_file)

# ---------------------------------------------------------------------------
# 5. Get conference membership / standings for provisional automatic bids
# ---------------------------------------------------------------------------

# ESPN's Division I standings endpoint returns conference groups and team
# entries in one request. Cache the raw JSON before parsing, so a parser fix
# never requires another request for the same date.
# Keep a separate raw response for each date because conference standings
# change throughout the season; this also lets parser fixes reuse that day's
# exact ESPN response without making another request.
standings_raw_file <- file.path(
  pear_raw_dir, paste0("espn_standings_", date_tag, ".json")
)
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
        # location is the school name and is the best match to the NET team list.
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
  out <- bind_rows(groups) |>
    filter(!is.na(team), nzchar(team), !is.na(conf), nzchar(conf)) |>
    distinct(conf, team, .keep_all = TRUE)

  # The hoopR team directory intentionally contains only basic team fields.
  # Build the season-specific conference membership crosswalk from ESPN's
  # Core API, which exposes each conference's team IDs. Join those IDs to the
  # directory's team_id rather than assuming conference fields exist there.
  conference_membership_file <- file.path(
    daily_year_dir, paste0("espn_conference_membership_", season_year, "_v2.rds")
  )

  if (file.exists(conference_membership_file)) {
    message("Using cached ESPN conference membership: ", conference_membership_file)
    directory_conferences <- readRDS(conference_membership_file)
  } else {
    core_base <- paste0(
      "https://sports.core.api.espn.com/v2/sports/basketball/leagues/",
      "mens-college-basketball/seasons/", season_year, "/types/2/groups"
    )
    children_url <- paste0(
      core_base, "/50/children?limit=1000&lang=en&region=us"
    )
    children_response <- httr2::request(children_url) |>
      httr2::req_user_agent("Mozilla/5.0") |>
      httr2::req_timeout(60) |>
      httr2::req_perform()
    httr2::resp_check_status(children_response)
    children_json <- jsonlite::fromJSON(
      httr2::resp_body_string(children_response), simplifyVector = FALSE
    )
    group_items <- children_json$items
    if (is.null(group_items) || !length(group_items)) {
      stop("ESPN Core API returned no season conference groups.")
    }

    group_ids <- vapply(group_items, function(item) {
      ref <- item[["$ref"]]
      if (is.null(ref)) return(NA_character_)
      stringr::str_match(ref, "/groups/([0-9]+)")[, 2]
    }, character(1))
    group_ids <- unique(group_ids[!is.na(group_ids) & nzchar(group_ids)])
    if (length(group_ids) != 32L) {
      stop(
        "Expected 32 season conference groups from ESPN Core API; found ",
        length(group_ids), "."
      )
    }

    conference_url <- paste0(
      "https://site.api.espn.com/apis/site/v2/sports/basketball/",
      "mens-college-basketball/scoreboard/conferences?seasontype=2"
    )
    conference_response <- httr2::request(conference_url) |>
      httr2::req_user_agent("Mozilla/5.0") |>
      httr2::req_timeout(60) |>
      httr2::req_perform()
    httr2::resp_check_status(conference_response)
    conference_json <- jsonlite::fromJSON(
      httr2::resp_body_string(conference_response), simplifyVector = FALSE
    )
    conference_items <- conference_json$conferences
    conference_lookup <- dplyr::bind_rows(lapply(conference_items, function(x) {
      id <- x$groupId %||% x$id
      nm <- x$name %||% x$displayName %||% x$shortName
      if (is.null(id) || is.null(nm)) return(NULL)
      tibble(
        group_id = as.character(id),
        conference_name = str_squish(as.character(nm))
      )
    })) |>
      filter(group_id %in% group_ids) |>
      distinct(group_id, .keep_all = TRUE)

    if (nrow(conference_lookup) != 32L) {
      stop(
        "Could not match all 32 ESPN season conference groups to names; matched ",
        nrow(conference_lookup), "."
      )
    }

    conference_team_rows <- lapply(group_ids, function(group_id) {
      teams_url <- paste0(
        core_base, "/", group_id,
        "/teams?lang=en&region=us"
      )
      teams_response <- httr2::request(teams_url) |>
        httr2::req_user_agent("Mozilla/5.0") |>
        httr2::req_timeout(60) |>
        httr2::req_perform()
      httr2::resp_check_status(teams_response)
      teams_json <- jsonlite::fromJSON(
        httr2::resp_body_string(teams_response), simplifyVector = FALSE
      )
      team_items <- teams_json$items
      if (is.null(team_items) || !length(team_items)) {
        stop("ESPN returned no teams for conference group ", group_id, ".")
      }
      team_ids <- vapply(team_items, function(item) {
        ref <- item[["$ref"]]
        if (is.null(ref)) return(NA_character_)
        stringr::str_match(ref, "/teams/([0-9]+)")[, 2]
      }, character(1))
      tibble(
        group_id = as.character(group_id),
        team_id = team_ids
      ) |>
        filter(!is.na(team_id), nzchar(team_id))
    })

    conference_team_map <- bind_rows(conference_team_rows) |>
      distinct(team_id, .keep_all = TRUE) |>
      left_join(conference_lookup, by = "group_id")

    # The ESPN directory's "team" field is the school name used by
    # standings (e.g. "Central Michigan"); display_name may append a mascot.
    directory_team_name <- if ("team" %in% names(team_directory)) {
      as.character(team_directory$team)
    } else {
      as.character(team_directory$display_name)
    }

    directory_conferences <- team_directory |>
      mutate(directory_team_name = directory_team_name) |>
      transmute(
        team_id = as.character(team_id),
        team_key = team_key(directory_team_name)
      ) |>
      inner_join(conference_team_map, by = "team_id") |>
      filter(!is.na(team_key), nzchar(team_key),
             !is.na(conference_name), nzchar(conference_name)) |>
      distinct(team_key, .keep_all = TRUE) |>
      select(team_key, conference_name)

    if (nrow(directory_conferences) < 300L ||
        dplyr::n_distinct(directory_conferences$conference_name) != 32L) {
      stop(
        "ESPN conference membership crosswalk validation failed: ",
        nrow(directory_conferences), " teams across ",
        dplyr::n_distinct(directory_conferences$conference_name),
        " conferences. Raw standings and team directory remain cached."
      )
    }
    saveRDS(directory_conferences, conference_membership_file)
    message("Saved ESPN conference membership: ", conference_membership_file)
  }

  out$conf <- directory_conferences$conference_name[
    match(out$team_key, directory_conferences$team_key)
  ]

  missing_conferences <- out |>
    filter(is.na(conf) | !nzchar(conf)) |>
    pull(team)
  if (length(missing_conferences)) {
    stop("Could not assign ESPN conference membership to ",
         length(missing_conferences), " standings teams: ",
         paste(head(missing_conferences, 25), collapse = "; "))
  }

  # Downstream bracket sheets use the canonical ESPN display-name key
  # returned by resolve_espn_team_keys(). Convert school-only standings
  # labels to that same key after conference membership has been assigned.
  out$team_key <- resolve_espn_team_keys(out$team, team_directory)
  unresolved_keys <- which(is.na(out$team_key) | !nzchar(out$team_key))
  if (length(unresolved_keys)) {
    stop("Could not map ", length(unresolved_keys),
         " ESPN standings teams to canonical hoopR keys: ",
         paste(head(out$team[unresolved_keys], 25), collapse = "; "))
  }

  conference_count <- dplyr::n_distinct(out$conf)
  if (conference_count != 32L) {
    stop("Expected 32 ESPN conferences in the team directory but found ",
         conference_count, ". Directory conference values: ",
         paste(sort(unique(out$conf)), collapse = "; "))
  }
  out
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
  mutate(conf = str_squish(conf))
unmatched_standings <- standings |>
  filter(is.na(team_key) | !team_key %in% sheets$team_key) |>
  distinct(team) |>
  pull(team)
standings <- standings |>
  filter(!is.na(team_key), team_key %in% sheets$team_key)
if (nrow(standings) < 300L) {
  stop(
    "Only ", nrow(standings), " ESPN teams matched hoopR. Unmatched examples: ",
    paste(head(unmatched_standings, 25), collapse = "; "),
    ". Raw JSON and Team Sheets are cached."
  )
}

# Conference leader = best conference record. Before conference games begin,
# use the best NET ranking within that conference as the provisional leader.
# This is an estimate of AQs until conference tournaments are completed.
conference_leaders <- standings |>
  left_join(sheets |> select(team_key, Team, NET, WAB), by = "team_key") |>
  group_by(conf) |>
  arrange(
    desc(coalesce(league_win_pct,
                  ifelse(!is.na(conf_wins) & !is.na(conf_losses),
                         ifelse(conf_wins + conf_losses > 0,
                                conf_wins / (conf_wins + conf_losses), NA_real_), NA_real_))),
    desc(conf_wins),
    conf_losses,
    NET,
    desc(WAB),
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
        left_join(sheets |> select(team_key, Team, NET, WAB),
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
  if (anyNA(ratings[[feature]])) {
    stop("Missing daily model feature ", feature, "; refusing to silently impute.")
  }
}
apply_scaler <- function(data, scaler) {
  out <- data
  for (v in scaler$features) out[[v]] <- (out[[v]] - scaler$centers[[v]]) / scaler$scales[[v]]
  out
}
ratings <- rank_model_features(ratings, feature_columns)
ratings_scaled <- apply_scaler(ratings, models$scaler)

ratings$selection_probability <- pmin(
  0.999, pmax(0.001, as.numeric(stats::predict(
    models$selection_model,
    newdata = ratings_scaled[, feature_columns, drop = FALSE],
    type = "response"
  )))
)
# The selection model now estimates at-large selection among non-AQs only.
# An AQ's at-large probability is undefined for this purpose, so leave it NA.
ratings$selection_probability[ratings$is_auto] <- NA_real_

ratings$predicted_seed <- pmin(
  16, pmax(1, as.numeric(stats::predict(
    models$seed_model,
    newdata = ratings_scaled[, seed_feature_columns, drop = FALSE]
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

# Seeding uses the strongest committee-facing ratings rather than selection
# probability. The historical seed model remains part of the score, but the
# current Team Sheet quality metrics carry most of the weight so a team with
# elite NET/KPI/BPI/KP/TRK/quality ranks is not buried by noisy résumé fields.
seed_strength_features <- c("NET", "KPI", "BPI", "KP", "TRK", "Quality_Avg")
ratings$seed_strength_score <- rowMeans(
  ratings[, seed_strength_features, drop = FALSE]
)
ratings$seed_strength_rank <- rank(
  ratings$seed_strength_score, ties.method = "average"
)
ratings$model_seed_rank <- rank(
  ratings$predicted_seed, ties.method = "average"
)
# Lower score means a stronger team. The 90/10 blend prioritizes current
# Team Sheet quality while retaining a small contribution from historical
# tournament seed outcomes.
ratings$seeding_score <- 0.90 * ratings$seed_strength_rank +
  0.10 * ratings$model_seed_rank

automatic <- ratings |>
  filter(is_auto) |>
  arrange(desc(selection_probability), seeding_score, team)
if (nrow(automatic) != 32L) {
  stop("Matched ", nrow(automatic), " automatic qualifiers; expected 32.")
}
at_large <- ratings |>
  filter(!is_auto) |>
  arrange(desc(selection_probability), seeding_score, team) |>
  slice_head(n = 44)
if (nrow(at_large) != 44L) {
  stop("Could only identify ", nrow(at_large), " at-large teams; expected 44.")
}

# First Four participants:
# - 12 lowest-ranked at-large selections by selection-model probability.
# - 12 weakest automatic qualifiers by the seeding-strength score.
# The two groups are intentionally selected using different criteria.
automatic <- automatic |>
  arrange(desc(seeding_score), team) |>
  mutate(
    opening_round = row_number() <= 12L,
    bid_type = "Automatic",
    bid_type_rank = row_number()
  )
at_large <- at_large |>
  mutate(
    selection_rank = rank(selection_probability, ties.method = "first"),
    opening_round = selection_rank <= 12L
  ) |>
  arrange(desc(seeding_score), team) |>
  mutate(
    bid_type = "At-Large",
    bid_type_rank = row_number()
  )

if (sum(automatic$opening_round) != 12L ||
    sum(at_large$opening_round) != 12L) {
  stop("First Four selection failed: expected the 12 weakest AQs and 12 lowest-probability at-large selections.")
}

field <- bind_rows(automatic, at_large) |>
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76L) stop("Expected 76 unique teams; generated ", nrow(field), ".")

# Regional host locations are maintained separately from bracket logic.
# Add four rows to data/bracketology/regional_hosts.csv when the NCAA announces
# a future tournament's regional assignments; no R-code changes are then needed.
regions <- c("East", "West", "South", "Midwest")
regional_host_file <- file.path(base_dir, "regional_hosts.csv")

# The regional-host CSV is tracked in the GitHub repository. If a local clone
# is missing it (for example, the script was updated without pulling the new
# data file), download the committed copy automatically.
if (!file.exists(regional_host_file)) {
  dir.create(dirname(regional_host_file), recursive = TRUE, showWarnings = FALSE)
  regional_host_url <- paste0(
    "https://raw.githubusercontent.com/Crice1620/March_Madness_Sim/main/",
    "data/bracketology/regional_hosts.csv"
  )
  regional_host_temp <- paste0(regional_host_file, ".tmp")
  message("Regional host CSV is missing locally; downloading the repository copy...")
  download_result <- tryCatch(
    utils::download.file(
      regional_host_url, regional_host_temp,
      mode = "wb", quiet = FALSE
    ),
    error = function(e) {
      message("Regional host download failed: ", conditionMessage(e))
      1L
    }
  )
  if (!identical(as.integer(download_result), 0L) ||
      !file.exists(regional_host_temp) ||
      file.info(regional_host_temp)$size < 50L) {
    if (file.exists(regional_host_temp)) unlink(regional_host_temp)
    stop(
      "Regional host lookup is missing locally and could not be downloaded. ",
      "Pull data/bracketology/regional_hosts.csv from the repository."
    )
  }
  if (!file.rename(regional_host_temp, regional_host_file)) {
    if (file.exists(regional_host_temp)) unlink(regional_host_temp)
    stop("Downloaded regional host CSV but could not save it to: ", regional_host_file)
  }
  message("Saved regional host CSV: ", regional_host_file)
}

regional_hosts <- readr::read_csv(regional_host_file, show_col_types = FALSE) |>
  filter(.data$season_year == .env$season_year, .data$region %in% regions) |>
  mutate(region = as.character(region)) |>
  arrange(match(region, regions))
if (nrow(regional_hosts) != 4L ||
    anyDuplicated(regional_hosts$region) ||
    !setequal(regional_hosts$region, regions) ||
    any(!is.finite(regional_hosts$latitude)) ||
    any(!is.finite(regional_hosts$longitude))) {
  stop(
    "Regional host lookup must contain exactly one valid host city and coordinate ",
    "for each of East, West, South, and Midwest in ", season_year,
    ". Update ", regional_host_file, " before running the daily bracket."
  )
}

# Build a team-to-home-venue lookup from hoopR's ESPN data.
# ESPN's venue endpoint supplies venue IDs, names, cities, and states. The
# season schedule connects each ESPN team ID to its home venue ID.
team_venue_schedule_file <- file.path(
  daily_year_dir, paste0("hoopr_mbb_schedule_", season_year, ".rds")
)
if (file.exists(team_venue_schedule_file)) {
  message("Using cached ESPN MBB schedule for venue crosswalk: ",
          team_venue_schedule_file)
  venue_schedule <- readRDS(team_venue_schedule_file)
} else {
  message("Downloading ESPN MBB schedule through hoopR for home-venue crosswalk...")
  venue_schedule <- hoopR::load_mbb_schedule(seasons = as.integer(season_year))
  if (is.null(venue_schedule) || !nrow(venue_schedule)) {
    stop("hoopR::load_mbb_schedule() returned no games for ", season_year,
         "; cannot identify team home venues.")
  }
  required_schedule_columns <- c(
    "home_id", "home_venue_id", "away_id", "away_venue_id"
  )
  missing_schedule_columns <- setdiff(required_schedule_columns, names(venue_schedule))
  if (length(missing_schedule_columns)) {
    stop("hoopR schedule is missing required venue fields: ",
         paste(missing_schedule_columns, collapse = ", "))
  }
  saveRDS(venue_schedule, team_venue_schedule_file)
}

# Cache ESPN's venue directory separately because it changes infrequently.
venues_file <- file.path(nces_raw_dir <- file.path(base_dir, "raw"),
                         "hoopr_espn_mbb_venues.rds")
dir.create(dirname(venues_file), recursive = TRUE, showWarnings = FALSE)
if (file.exists(venues_file)) {
  message("Using cached ESPN MBB venue directory: ", venues_file)
  espn_venues <- readRDS(venues_file)
} else {
  message("Downloading ESPN MBB venue directory through hoopR...")
  espn_venues <- hoopR::espn_mbb_venues()
  if (is.null(espn_venues) || !nrow(espn_venues)) {
    stop("hoopR::espn_mbb_venues() returned no venues.")
  }
  saveRDS(espn_venues, venues_file)
}

required_venue_columns <- c(
  "venue_id", "name", "address_city", "address_state"
)
missing_venue_columns <- setdiff(required_venue_columns, names(espn_venues))
if (length(missing_venue_columns)) {
  stop("hoopR::espn_mbb_venues() is missing required fields: ",
       paste(missing_venue_columns, collapse = ", "))
}

# Each schedule row includes the home venue IDs for both participating teams.
# Count the observed home-venue IDs and select each team's most common venue.
team_venue_ids <- bind_rows(
  venue_schedule |>
    transmute(
      team_id = as.character(.data$home_id),
      venue_id = as.character(.data$home_venue_id)
    ),
  venue_schedule |>
    transmute(
      team_id = as.character(.data$away_id),
      venue_id = as.character(.data$away_venue_id)
    )
) |>
  filter(
    !is.na(team_id), nzchar(team_id),
    !is.na(venue_id), nzchar(venue_id)
  ) |>
  count(team_id, venue_id, name = "games_at_home_venue") |>
  arrange(team_id, desc(games_at_home_venue), venue_id) |>
  group_by(team_id) |>
  slice_head(n = 1L) |>
  ungroup()

venue_lookup <- espn_venues |>
  transmute(
    venue_id = as.character(.data$venue_id),
    venue_name = dplyr::coalesce(
      na_if(as.character(.data$full_name), ""),
      as.character(.data$name)
    ),
    venue_city = as.character(.data$address_city),
    venue_state = as.character(.data$address_state)
  ) |>
  filter(!is.na(venue_id), nzchar(venue_id)) |>
  distinct(venue_id, .keep_all = TRUE)

# Only the 76 projected-field teams need coordinates. This avoids requiring
# a campus/venue match for every school in ESPN's full Division I directory.
selected_directory <- team_directory |>
  transmute(
    team_id = as.character(.data$team_id),
    team_key = team_key(as.character(.data$display_name)),
    team = as.character(.data$display_name)
  ) |>
  filter(!is.na(team_key), team_key %in% field$team_key) |>
  distinct(team_key, .keep_all = TRUE)

selected_teams <- field |>
  distinct(team_key, team) |>
  left_join(selected_directory, by = "team_key", suffix = c("", "_espn"))

if (nrow(selected_teams) != dplyr::n_distinct(field$team_key) ||
    anyNA(selected_teams$team_id)) {
  missing_teams <- selected_teams |>
    filter(is.na(team_id)) |>
    pull(team)
  stop(
    "Could not map every projected team to an ESPN team ID: ",
    paste(missing_teams, collapse = " | ")
  )
}

selected_team_venues <- selected_teams |>
  select(team_key, team, team_id) |>
  left_join(team_venue_ids, by = "team_id") |>
  left_join(venue_lookup, by = "venue_id")

missing_venues <- selected_team_venues |>
  filter(is.na(venue_id) | is.na(venue_city) | is.na(venue_state))
if (nrow(missing_venues)) {
  diagnostic_file <- file.path(base_dir, "venue_unmatched_teams.csv")
  readr::write_csv(missing_venues, diagnostic_file, na = "")
  stop(
    "ESPN home-venue lookup is missing ", nrow(missing_venues),
    " projected teams. Review ", diagnostic_file, "."
  )
}

# ESPN venue records provide city/state rather than coordinates. Use the
# Census Bureau's public 2025 Gazetteer place centroids to geolocate those
# venue cities. The small reference file is downloaded and cached once.
gazetteer_file <- file.path(
  base_dir, "raw", "2025_Gaz_place_national.zip"
)
gazetteer_url <- paste0(
  "https://www2.census.gov/geo/docs/maps-data/data/gazetteer/",
  "2025_Gazetteer/2025_Gaz_place_national.zip"
)
download_cached(
  gazetteer_url, gazetteer_file,
  "2025 Census Gazetteer place coordinates", 500000L
)
gazetteer_members <- utils::unzip(gazetteer_file, list = TRUE)$Name
gazetteer_member <- gazetteer_members[
  grepl("2025_Gaz_place_national\\.txt$", gazetteer_members)
][1]
if (is.na(gazetteer_member)) {
  stop("Could not find the place text file inside the Census Gazetteer ZIP.")
}
gazetteer <- readr::read_delim(
  unz(gazetteer_file, gazetteer_member),
  delim = "|", show_col_types = FALSE, trim_ws = TRUE
)
required_gazetteer_columns <- c(
  "USPS", "NAME", "ALAND", "INTPTLAT", "INTPTLONG"
)
missing_gazetteer_columns <- setdiff(
  required_gazetteer_columns, names(gazetteer)
)
if (length(missing_gazetteer_columns)) {
  stop("Census Gazetteer is missing required columns: ",
       paste(missing_gazetteer_columns, collapse = ", "))
}

normalize_place_name <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(gsub("\\s+", " ", x))
}

gazetteer_places <- gazetteer |>
  transmute(
    venue_state = toupper(trimws(as.character(.data$USPS))),
    gazetteer_name = as.character(.data$NAME),
    gazetteer_area = suppressWarnings(as.numeric(.data$ALAND)),
    latitude = suppressWarnings(as.numeric(.data$INTPTLAT)),
    longitude = suppressWarnings(as.numeric(.data$INTPTLONG))
  ) |>
  filter(
    !is.na(venue_state), nzchar(venue_state),
    is.finite(latitude), is.finite(longitude)
  ) |>
  mutate(
    city_name = sub(
      "\\s+(city|town|village|borough|municipality|CDP|plantation|urban county)$",
      "", gazetteer_name, ignore.case = TRUE
    ),
    city_key = normalize_place_name(city_name)
  )

# Resolve exact city/state matches first. A unique prefix match is allowed
# only when the Census file has exactly one candidate in that state. If
# multiple places remain, use the largest land-area place as the city centroid.
resolve_venue_coordinates <- function(city, state) {
  city_key <- normalize_place_name(city)
  state_key <- toupper(trimws(as.character(state)))
  if (is.na(city_key) || !nzchar(city_key) ||
      is.na(state_key) || !nzchar(state_key)) {
    return(tibble(
      match_count = 0L, gazetteer_name = NA_character_,
      latitude = NA_real_, longitude = NA_real_
    ))
  }

  state_rows <- which(gazetteer_places$venue_state == state_key)
  exact <- state_rows[gazetteer_places$city_key[state_rows] == city_key]
  candidates <- exact

  if (!length(candidates)) {
    candidates <- state_rows[
      startsWith(gazetteer_places$city_key[state_rows], paste0(city_key, " ")) |
        startsWith(city_key, paste0(gazetteer_places$city_key[state_rows], " "))
    ]
  }

  if (!length(candidates)) {
    return(tibble(
      match_count = 0L, gazetteer_name = NA_character_,
      latitude = NA_real_, longitude = NA_real_
    ))
  }

  # If the same normalized place name appears more than once in a state,
  # prefer the largest mapped place rather than arbitrarily taking the first.
  chosen <- candidates[which.max(
    ifelse(
      is.finite(gazetteer_places$gazetteer_area[candidates]),
      gazetteer_places$gazetteer_area[candidates], -Inf
    )
  )]
  tibble(
    match_count = length(candidates),
    gazetteer_name = gazetteer_places$gazetteer_name[[chosen]],
    latitude = gazetteer_places$latitude[[chosen]],
    longitude = gazetteer_places$longitude[[chosen]]
  )
}

venue_coordinate_matches <- lapply(seq_len(nrow(selected_team_venues)), function(i) {
  venue <- selected_team_venues[i, ]
  coords <- resolve_venue_coordinates(venue$venue_city, venue$venue_state)
  bind_cols(
    venue |> select(team_key, team, team_id, venue_id, venue_name,
                    venue_city, venue_state),
    coords
  )
}) |>
  bind_rows()

unmatched_venue_coordinates <- venue_coordinate_matches |>
  filter(match_count == 0L | !is.finite(latitude) | !is.finite(longitude))
if (nrow(unmatched_venue_coordinates)) {
  diagnostic_file <- file.path(base_dir, "venue_coordinate_unmatched_teams.csv")
  readr::write_csv(unmatched_venue_coordinates, diagnostic_file, na = "")
  stop(
    "Census Gazetteer could not geolocate ", nrow(unmatched_venue_coordinates),
    " projected team venues. Review ", diagnostic_file,
    "; no guessed coordinates were saved."
  )
}

team_locations <- venue_coordinate_matches |>
  transmute(
    team_key, team, team_id, venue_id, venue_name, venue_city, venue_state,
    gazetteer_name, latitude, longitude
  ) |>
  distinct(team_key, .keep_all = TRUE)

if (nrow(team_locations) != dplyr::n_distinct(field$team_key) ||
    anyDuplicated(team_locations$team_key) ||
    any(!is.finite(team_locations$latitude)) ||
    any(!is.finite(team_locations$longitude))) {
  stop("ESPN venue-location lookup failed validation for the projected field.")
}

team_locations_file <- file.path(base_dir, "team_locations.csv")
readr::write_csv(team_locations, team_locations_file, na = "")
message("Created ESPN venue-based team-location lookup: ",
        team_locations_file, " (", nrow(team_locations), " projected teams)")

campus_coordinates <- team_locations |>
  select(team_key, latitude, longitude) |>
  distinct(team_key, .keep_all = TRUE)

missing_campus_locations <- field |>
  distinct(team_key, team) |>
  anti_join(campus_coordinates, by = "team_key")
if (nrow(missing_campus_locations)) {
  stop(
    "Venue-coordinate lookup is missing selected teams: ",
    paste(missing_campus_locations$team, collapse = " | "),
    ". Update ", team_locations_file, " with verified venue coordinates."
  )
}
campus_coordinates <- campus_coordinates |>
  filter(team_key %in% field$team_key)
if (nrow(campus_coordinates) != dplyr::n_distinct(field$team_key) ||
    any(!is.finite(campus_coordinates$latitude)) ||
    any(!is.finite(campus_coordinates$longitude))) {
  stop("Venue coordinates are incomplete; cannot safely assign geographic regions.")
}

# Haversine distance in kilometers.
haversine_km <- function(lat1, lon1, lat2, lon2) {
  radians <- pi / 180
  d_lat <- (lat2 - lat1) * radians
  d_lon <- (lon2 - lon1) * radians
  a <- sin(d_lat / 2)^2 +
    cos(lat1 * radians) * cos(lat2 * radians) * sin(d_lon / 2)^2
  6371 * 2 * atan2(sqrt(a), sqrt(pmax(0, 1 - a)))
}

# Pair the 12 participants within each bid group. Pair numbers run from
# weakest (1) to strongest (6) within that group.
make_play_in_pairs <- function(data, prefix) {
  data |>
    filter(opening_round) |>
    arrange(desc(seeding_score), team) |>
    mutate(
      pair_number = rep(seq_len(6L), each = 2L),
      opening_round_game = paste0(prefix, "-", pair_number)
    )
}

play_in_teams <- bind_rows(
  make_play_in_pairs(automatic, "AQ"),
  make_play_in_pairs(at_large, "AL")
)

if (nrow(play_in_teams) != 24L ||
    dplyr::n_distinct(play_in_teams$opening_round_game) != 12L ||
    any(play_in_teams |> count(opening_round_game) |> pull(n) != 2L)) {
  stop("First Four pairing failed: expected 12 games with exactly two teams each.")
}

# Seed the 52 direct-entry teams together by seeding strength, regardless
# of whether they earned an at-large bid or an automatic bid. This allows an
# elite AQ (e.g. a conference champion with a No. 1-seed résumé) to earn a top
# seed rather than being pushed below every at-large team.
#
# The six at-large First Four games are inserted after the 32 strongest direct
# entries: they represent the final six at-large slots. The remaining 20
# direct entries follow them. The six AQ First Four games remain on the 15/16
# lines as specified below. No play-in matchup average is used for placement.
direct_entries <- field |>
  filter(!opening_round) |>
  arrange(seeding_score, team)

if (nrow(direct_entries) != 52L) {
  stop("Expected 52 direct-entry teams before assigning bracket slots.")
}

# The at-large play-in slots belong after the final direct at-large
# selection, not after an arbitrary 32-team slice of the combined rankings.
# This preserves strong AQs near the top (e.g. an elite conference champion),
# while ensuring every direct at-large team is seeded ahead of the last-six
# at-large play-in games.
last_direct_at_large_position <- max(which(direct_entries$bid_type == "At-Large"))
if (sum(direct_entries$bid_type == "At-Large") != 32L ||
    last_direct_at_large_position < 32L ||
    last_direct_at_large_position > 52L) {
  stop("Could not identify the cutoff after the 32 direct at-large teams.")
}

top_direct_slots <- direct_entries |>
  slice_head(n = last_direct_at_large_position) |>
  transmute(
    slot_id = team_key,
    bid_group = bid_type,
    is_play_in = FALSE,
    opening_round_game = NA_character_
  )

remaining_direct_slots <- direct_entries |>
  slice_tail(n = nrow(direct_entries) - last_direct_at_large_position) |>
  transmute(
    slot_id = team_key,
    bid_group = bid_type,
    is_play_in = FALSE,
    opening_round_game = NA_character_
  )

play_in_slots <- play_in_teams |>
  distinct(opening_round_game, pair_number) |>
  mutate(
    bid_group = if_else(startsWith(opening_round_game, "AL-"), "AL", "AQ"),
    is_play_in = TRUE,
    slot_id = opening_round_game
  ) |>
  select(slot_id, bid_group, is_play_in, opening_round_game, pair_number)

at_large_play_in_slots <- play_in_slots |>
  filter(bid_group == "AL") |>
  # Pair 6 is the strongest of the last six at-large slots; pair 1 is weakest.
  arrange(desc(pair_number)) |>
  select(-pair_number)

aq_play_in_slots <- play_in_slots |>
  filter(bid_group == "AQ") |>
  # AQ pairs 6 and 5 receive the two 15-seed slots.
  # AQ pairs 4 through 1 receive the four 16-seed slots.
  arrange(desc(pair_number)) |>
  select(-pair_number)

bracket_slots <- bind_rows(
  top_direct_slots,
  at_large_play_in_slots,
  remaining_direct_slots,
  aq_play_in_slots
) |>
  mutate(
    overall_seed = row_number(),
    regional_seed = ceiling(overall_seed / 4L)
  )

# Assign the four teams/slots on each seed line to the four regional hosts.
# Each seed line is optimized independently, with one slot per region. For a
# First Four slot, use the average distance of its two possible participants.
distance_rows <- lapply(seq_len(nrow(bracket_slots)), function(slot_i) {
  slot <- bracket_slots[slot_i, ]
  slot_team_keys <- if (slot$is_play_in) {
    play_in_teams$team_key[play_in_teams$opening_round_game == slot$opening_round_game]
  } else {
    slot$slot_id
  }
  slot_coords <- campus_coordinates[match(slot_team_keys, campus_coordinates$team_key), ]
  if (!nrow(slot_coords) || anyNA(slot_coords$latitude) || anyNA(slot_coords$longitude)) {
    stop("Missing campus coordinates for bracket slot: ", slot$slot_id)
  }
  distances <- vapply(seq_along(regions), function(region_i) {
    host <- regional_hosts[match(regions[[region_i]], regional_hosts$region), ]
    mean(haversine_km(
      slot_coords$latitude, slot_coords$longitude,
      host$latitude, host$longitude
    ))
  }, numeric(1))
  tibble::as_tibble(c(
    list(slot_id = slot$slot_id),
    as.list(stats::setNames(distances, regions))
  ))
})
slot_distances <- bind_rows(distance_rows)
distance_matrix <- as.matrix(slot_distances[, regions])
storage.mode(distance_matrix) <- "numeric"
rownames(distance_matrix) <- slot_distances$slot_id

# Enumerate the 24 possible one-to-one region assignments for each seed line
# and choose the assignment with the lowest combined campus-to-host distance.
region_permutations <- as.matrix(expand.grid(
  rep(list(seq_along(regions)), length(regions))
))
region_permutations <- region_permutations[
  apply(region_permutations, 1, function(x) length(unique(x)) == length(regions)),
  , drop = FALSE
]
region_assignments <- lapply(split(seq_len(nrow(bracket_slots)), bracket_slots$regional_seed), function(line_idx) {
  seed_line <- bracket_slots[line_idx, ] |>
    arrange(overall_seed)
  assignment_costs <- apply(region_permutations, 1, function(permutation) {
    sum(vapply(seq_along(regions), function(team_i) {
      distance_matrix[seed_line$slot_id[[team_i]], regions[[permutation[[team_i]]]]]
    }, numeric(1)))
  })
  best_assignment <- region_permutations[which.min(assignment_costs), ]
  tibble(
    slot_id = seed_line$slot_id,
    region = regions[best_assignment]
  )
}) |>
  bind_rows()

bracket_slots <- bracket_slots |>
  left_join(region_assignments, by = "slot_id") |>
  mutate(
    opening_round_game_number = if_else(
      is_play_in,
      as.integer(sub(".*-", "", opening_round_game)) +
        if_else(startsWith(opening_round_game, "AL-"), 6L, 0L),
      NA_integer_
    ),
    opening_round_slot = if_else(
      is_play_in,
      paste0("Play-In for ", regional_seed, "-seed"),
      NA_character_
    )
  )

if (nrow(top_direct_slots) != last_direct_at_large_position ||
    sum(top_direct_slots$bid_group == "At-Large") != 32L ||
    nrow(at_large_play_in_slots) != 6L ||
    nrow(top_direct_slots) + nrow(remaining_direct_slots) != 52L ||
    nrow(aq_play_in_slots) != 6L) {
  stop("Bid hierarchy failed: all 32 direct at-large teams must precede the 6 AL play-in slots; all 52 direct entries and 6 AQ play-in slots must be retained.")
}

if (any(bracket_slots$regional_seed[bracket_slots$opening_round_game %in% paste0("AQ-", 1:4)] != 16L) ||
    any(bracket_slots$regional_seed[bracket_slots$opening_round_game %in% paste0("AQ-", 5:6)] != 15L)) {
  stop("AQ First Four seed-line assignment failed: AQ games 1-4 must be 16-seed games and AQ games 5-6 must be 15-seed games.")
}

if (nrow(bracket_slots) != 64L ||
    dplyr::n_distinct(bracket_slots$slot_id) != 64L ||
    sum(!bracket_slots$is_play_in) != 52L ||
    sum(bracket_slots$is_play_in) != 12L) {
  stop("Bracket slot construction failed: expected 52 direct entries and 12 play-in slots.")
}

direct_placement <- bracket_slots |>
  filter(!is_play_in) |>
  transmute(
    team_key = slot_id, overall_seed, regional_seed, region,
    opening_round_game = NA_character_,
    opening_round_game_number = NA_integer_,
    opening_round_slot = NA_character_
  )

play_in_placement <- play_in_teams |>
  left_join(
    bracket_slots |>
      filter(is_play_in) |>
      select(opening_round_game, overall_seed, regional_seed, region,
             opening_round_game_number, opening_round_slot),
    by = "opening_round_game"
  ) |>
  select(team_key, overall_seed, regional_seed, region,
         opening_round_game, opening_round_game_number, opening_round_slot)

field <- field |>
  left_join(
    bind_rows(direct_placement, play_in_placement),
    by = "team_key"
  ) |>
  arrange(match(region, regions), regional_seed, opening_round_game, team)

# Every First Four matchup must share one actual first-round slot, region,
# and seed line. Each region must contain exactly 16 slots, four per line.
play_in_slot_audit <- field |>
  filter(opening_round) |>
  group_by(opening_round_game) |>
  summarise(
    teams = n(),
    seeds = n_distinct(regional_seed),
    regions = n_distinct(region),
    .groups = "drop"
  )
if (nrow(play_in_slot_audit) != 12L ||
    any(play_in_slot_audit$teams != 2L) ||
    any(play_in_slot_audit$seeds != 1L) ||
    any(play_in_slot_audit$regions != 1L)) {
  stop("First Four validation failed: each matchup must contain two teams competing for the same seed and region.")
}

slot_counts <- field |>
  distinct(region, regional_seed, overall_seed) |>
  count(region, regional_seed, name = "slots")
if (nrow(slot_counts) != 64L ||
    any(slot_counts$slots != 1L) ||
    any(table(factor(slot_counts$region, levels = regions)) != 16L) ||
    any(table(factor(slot_counts$regional_seed, levels = 1:16)) != 4L)) {
  stop("Regional bracket validation failed: expected 16 seed slots per region and four slots per seed line.")
}

# Preserve the actual selected team keys before the display-only transmute below.
# The previous code dropped team_key and then used field$team_key for the bubble
# exclusion, which silently left every selected team in First Four Out / Next Four Out.
selected_field_keys <- unique(field$team_key)

# ESPN's team directory includes official logo URLs. Match those URLs through
# the same canonical display-name keys used by the NET/ESPN crosswalk.
logo_lookup <- team_directory |>
  transmute(
    team_key = team_key(as.character(display_name)),
    team_id = as.character(team_id),
    # hoopR's ESPN directory does not consistently expose a usable logo
    # column. ESPN's stable team-logo endpoint uses the directory team ID.
    logo = paste0(
      "https://a.espncdn.com/i/teamlogos/ncaa/500/",
      as.character(team_id), ".png"
    )
  ) |>
  filter(!is.na(team_key), nzchar(team_key),
         !is.na(team_id), nzchar(team_id)) |>
  distinct(team_key, .keep_all = TRUE)

field <- field |>
  left_join(logo_lookup, by = "team_key") |>
  mutate(
    season_year = season_year,
    season = season_label,
    team_logo = logo
  ) |>
  transmute(
    team, overall_seed, regional_seed, region, bid_type, opening_round,
    opening_round_game, opening_round_game_number, opening_round_slot,
    bid_type_rank, selection_probability, predicted_seed,
    aq_status = ifelse(bid_type == "Automatic",
      "Projected conference leader (not yet confirmed)",
      "At-large projection"),
    conf, conf_wins, conf_losses, NET, KPI, SOR, WAB, Resume_Avg, BPI, KP, TRK, Quality_Avg,
    Q1_wins, Q1_losses, Q1_pct, Q2_wins, Q2_losses, Q2_pct,
    Q3_wins, Q3_losses, Q3_pct, Q4_wins, Q4_losses, Q4_pct,
    logo, team_logo, season_year, season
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
  filter(!team_key %in% selected_field_keys) |>
  left_join(logo_lookup, by = "team_key") |>
  mutate(team_logo = logo) |>
  arrange(desc(selection_probability)) |>
  slice_head(n = 8) |>
  mutate(status = if_else(row_number() <= 4L, "First Four Out", "Next Four Out")) |>
  transmute(
    team, status, selection_probability, predicted_seed, conf,
    NET, KPI, SOR, WAB, Resume_Avg, BPI, KP, TRK, Quality_Avg, logo, team_logo,
    Q1_wins, Q1_losses, Q1_pct, Q2_wins, Q2_losses, Q2_pct,
    Q3_wins, Q3_losses, Q3_pct, Q4_wins, Q4_losses, Q4_pct
  )

if (nrow(bubble) != 8L || any(bubble$team %in% field$team)) {
  stop("Bubble validation failed: expected eight teams with no overlap with the projected field.")
}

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
    snapshot_date = as.character(pearatings_snapshot_date),
    snapshot_file = snapshot_file,
    raw_pearatings_file = pear_source_file,
        raw_espn_standings_file = standings_raw_file,
    source = "Daily PEARatings Team Sheets; ESPN standings and team directory used only for conference membership, provisional AQ leaders, and logos",
    automatic_qualifier_status = "Projected from current conference standings until conference tournament champions are known; use current_aq_overrides.csv to replace a conference leader when its champion is determined.",
    automatic_qualifier_method = "Best available conference record, then PEARatings NET/WAB; this is a projection, not a confirmed AQ.",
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
message("Season: ", season_label, " | PEARatings snapshot: ", pearatings_date_tag,
        if (pearatings_snapshot_date < today_et) " (previous saved snapshot)" else "")
message("Raw PEARatings Team Sheets: ", pear_source_file)
message("Standardized resume: ", snapshot_file)
message("Field: ", nrow(field), " | AQ: 32 | At-large: 44")
message("First Four: 12 AQ teams + 12 at-large teams")
message("Outputs: ", output_dir)
message("============================================================")
