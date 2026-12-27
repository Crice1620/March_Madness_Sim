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
  "NET", "KPI", "SOR", "WAB", "BPI", "KP", "TRK",
  "Q1A_wins", "Q1A_losses", "Q1A_pct",
  "Q1_wins", "Q1_losses", "Q1_pct",
  "Q2_wins", "Q2_losses", "Q2_pct",
  "Q3_wins", "Q3_losses", "Q3_pct",
  "Q4_wins", "Q4_losses", "Q4_pct"
))) stop("Historical model contains an unsupported daily feature."); 

# Convert raw metrics to within-season D-I ranks. Rank 1 is always best.
# Ties receive their average rank; missing values remain missing.
rank_model_features <- function(data, features) {
  rank_features <- intersect(
    features,
    c("NET", "KPI", "SOR", "WAB", "BPI", "KP", "TRK")
  )

  lower_is_better <- c(
    "NET", "KPI", "SOR", "BPI", "KP", "TRK"
  )

  out <- data
  grouping <- split(seq_len(nrow(out)), out$tournament_year)

  for (idx in grouping) {
    for (feature in rank_features) {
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

# ---------------------------------------------------------------------------
# MANUAL CONFERENCE CHAMPION OVERRIDES
# Edit this file as conference tournaments finish:
# data/bracketology/daily/<season_year>/current_aq_overrides.csv
#
# Enter the exact conference name and champion team name. You can fill in
# conferences independently; blank team cells are ignored and use the
# standings-based conference leader instead.
# Example:
# conf,team,reason
# Big Ten Conference,Illinois,Won Big Ten tournament
# Atlantic Coast Conference,, 
# ---------------------------------------------------------------------------
aq_override_file <- file.path(daily_year_dir, "current_aq_overrides.csv")
current_conferences <- sort(unique(str_squish(standings$conf)))
current_conferences <- current_conferences[!is.na(current_conferences) & nzchar(current_conferences)]

if (!file.exists(aq_override_file)) {
  readr::write_csv(
    tibble(conf = current_conferences, team = NA_character_, reason = NA_character_),
    aq_override_file, na = ""
  )
  message("Created manual conference champion file with ", length(current_conferences),
          " conference rows: ", aq_override_file)
}

aq_overrides <- readr::read_csv(
  aq_override_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE,
  na = c("", "NA")
)
if (!all(c("conf", "team") %in% names(aq_overrides))) {
  stop("current_aq_overrides.csv must have conf and team columns (reason is optional).")
}
if (!"reason" %in% names(aq_overrides)) aq_overrides$reason <- NA_character_

# Add any conferences not already listed. This also initializes new seasons
# automatically while preserving all champion selections already entered.
existing_conferences <- unique(str_squish(aq_overrides$conf))
missing_conferences <- setdiff(current_conferences, existing_conferences)
if (length(missing_conferences)) {
  aq_overrides <- bind_rows(
    aq_overrides,
    tibble(conf = missing_conferences, team = NA_character_, reason = NA_character_)
  )
  readr::write_csv(aq_overrides, aq_override_file, na = "")
  message("Added ", length(missing_conferences),
          " new/missing conference rows to ", aq_override_file)
}

# Ignore rows where team is blank: that conference keeps its standings leader.
aq_overrides <- aq_overrides |>
  mutate(conf = str_squish(conf), team = str_squish(team)) |>
  filter(!is.na(conf), nzchar(conf), !is.na(team), nzchar(team)) |>
  mutate(team_key = team_key(team))

if (nrow(aq_overrides)) {
  if (anyDuplicated(aq_overrides$conf)) {
    stop("current_aq_overrides.csv contains more than one champion for a conference.")
  }
  check <- aq_overrides |>
    left_join(standings |> distinct(team_key, actual_conf = conf), by = "team_key")
  if (any(is.na(check$actual_conf) | check$actual_conf != check$conf)) {
    bad <- check |> filter(is.na(actual_conf) | actual_conf != conf)
    stop("AQ override conference/team mismatch: ",
         paste(paste0(bad$conf, "=", bad$team), collapse = "; "),
         ". Use the exact conference name shown in the daily standings.")
  }
  override_leaders <- aq_overrides |>
    select(conf, team_key) |>
    left_join(
      standings |>
        left_join(sheets |> select(team_key, Team, NET, WAB), by = "team_key"),
      by = c("conf", "team_key")
    )
  conference_leaders <- conference_leaders |>
    filter(!conf %in% aq_overrides$conf) |>
    bind_rows(override_leaders)
  message("Applied ", nrow(aq_overrides), " manual conference champion override(s).")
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

# ESPN standings provide conference membership for every Division I team,
# not only the 32 projected automatic qualifiers. Keep this separate from the
# conference-leader join so at-large teams also carry a usable conference label.
conference_membership <- standings |>
  filter(!is.na(team_key), !is.na(conf), nzchar(conf)) |>
  group_by(team_key) |>
  summarise(
    conference_count = dplyr::n_distinct(conf),
    conf = dplyr::first(conf),
    .groups = "drop"
  )
if (any(conference_membership$conference_count != 1L)) {
  stop("ESPN standings assign multiple conferences to at least one team.")
}
conference_membership <- conference_membership |>
  select(team_key, conf)

ratings <- resume |>
  mutate(
    selection_year = season_year,
    team = Team
  ) |>
  left_join(conference_membership, by = "team_key") |>
  left_join(
    conference_leaders |>
      select(team_key, conf_wins, conf_losses) |>
      mutate(is_auto = TRUE),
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

# The production models are stored as coefficient-only ridge fits so
# daily prediction does not depend on an external modeling package.
predict_ridge_logistic_model <- function(model, newdata) {
  x <- cbind(1, as.matrix(newdata[, model$features, drop = FALSE]))
  pmin(pmax(plogis(as.numeric(x %*% model$coefficients)), 1e-8), 1 - 1e-8)
}
predict_pairwise_rank_model <- function(model, newdata) {
  x <- as.matrix(newdata[, model$features, drop = FALSE])
  as.numeric(x %*% model$coefficients)
}
model_coefficients <- function(model) {
  if (is.list(model) && !is.null(model$coefficients) && !is.null(model$features)) {
    coefficient_names <- if (identical(model$type, "pairwise_logistic_rank")) {
      model$features
    } else c("(Intercept)", model$features)
    stats::setNames(as.numeric(model$coefficients), coefficient_names)
  } else {
    stats::coef(model)
  }
}
if (!identical(models$selection_model_type, "ridge_logistic") ||
    !identical(models$seed_model_type, "pairwise_logistic_rank")) {
  stop("Historical model artifact does not contain the expected ridge selection and pairwise ranking models. Rerun historical_bracketology.R.")
}

ratings$selection_probability <- pmin(
  0.999, pmax(0.001, predict_ridge_logistic_model(
    models$selection_model,
    ratings_scaled[, feature_columns, drop = FALSE]
  ))
)
# Apply the non-AQ selection model to every team. For AQs, this is a
# counterfactual estimate of whether the team would also merit an at-large bid.
# The non-AQ field cutoff below determines which direct AQs are at-large caliber.

ratings$ranking_score <- predict_pairwise_rank_model(
  models$seed_model,
  ratings_scaled[, seed_feature_columns, drop = FALSE]
)
ratings$predicted_rank <- rank(
  -ratings$ranking_score, ties.method = "first"
)

# Decompose each team's pairwise ranking score into feature-level contributions.
# There is no intercept in the pairwise model: score = sum(z_feature * beta_feature).
seed_beta <- stats::setNames(
  as.numeric(models$seed_model$coefficients),
  models$seed_model$features
)
seed_contribution_parts <- lapply(models$seed_model$features, function(feature) {
  tibble(
    team = ratings$team,
    feature = feature,
    raw_value = ratings[[feature]],
    standardized_value = ratings_scaled[[feature]],
    coefficient_per_sd = unname(seed_beta[[feature]]),
    score_contribution = ratings_scaled[[feature]] * unname(seed_beta[[feature]])
  )
})
seed_score_contributions <- bind_rows(seed_contribution_parts) |>
  group_by(team) |>
  mutate(
    contribution_rank = rank(-abs(score_contribution), ties.method = "first"),
    total_ranking_score = sum(score_contribution)
  ) |>
  ungroup() |>
  arrange(team, contribution_rank)
# A preliminary seed-line estimate across the full D-I ranking. Final national
# seed slots are assigned from the 76-team field order below.
ratings$predicted_seed <- pmin(
  16L, pmax(1L, as.integer(ceiling(ratings$predicted_rank / 4L)))
)

# Select the 44 non-AQ at-large teams. The lowest selection probability
# among these 44 is the model's at-large cutoff for every team, including AQs.
at_large <- ratings |>
  filter(!is_auto) |>
  arrange(desc(selection_probability), predicted_rank, team) |>
  slice_head(n = 44) |>
  mutate(
    selection_rank = row_number(),
    opening_round = selection_rank > 32L,
    bid_type = "At-Large",
    bid_type_rank = selection_rank,
    at_large_caliber = FALSE
  )
if (nrow(at_large) != 44L) {
  stop("Could only identify ", nrow(at_large), " at-large teams; expected 44.")
}
# An AQ is at-large-caliber if its selection probability clears the
# 44th non-AQ at-large team's probability cutoff. The 44-team threshold
# represents the full at-large pool in this 76-team tournament structure;
# the 32-team direct-bid cutoff is used only to split direct bids from play-ins.
at_large_cutoff_probability <- at_large$selection_probability[[44L]]

# Rank AQs by the seed model. The 12 weakest AQs enter the AQ First Four;
# among the other 20, teams that independently clear the 44-team at-large
# selection threshold are treated as at-large caliber.
automatic <- ratings |>
  filter(is_auto) |>
  arrange(predicted_rank, team) |>
  mutate(
    aq_strength_rank = row_number(),
    opening_round = aq_strength_rank > 20L,
    bid_type = "Automatic",
    bid_type_rank = aq_strength_rank,
    at_large_caliber = !opening_round &
      selection_probability >= at_large_cutoff_probability
  )
if (nrow(automatic) != 32L) {
  stop("Matched ", nrow(automatic), " automatic qualifiers; expected 32.")
}
if (sum(automatic$opening_round) != 12L ||
    sum(at_large$opening_round) != 12L) {
  stop("First Four selection failed: expected the 12 weakest AQs and 12 lowest-probability at-large selections.")
}

field <- bind_rows(automatic, at_large) |>
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76L) stop("Expected 76 unique teams; generated ", nrow(field), ".")

if (any(is.na(field$conf) | !nzchar(field$conf))) {
  missing_conf <- field$team[is.na(field$conf) | !nzchar(field$conf)]
  stop("Missing ESPN conference membership for projected field teams: ",
       paste(missing_conf, collapse = "; "))
}

# Construct all First Four pairings and all 64 national seed slots locally on
# every run. Nothing is inherited from the caller's RStudio global environment.
make_play_in_pairs <- function(data, prefix) {
  participants <- data |>
    filter(opening_round) |>
    arrange(desc(predicted_rank), team) |>
    as.data.frame()

  if (nrow(participants) != 12L) {
    stop(prefix, " First Four pairing expected 12 participants; found ",
         nrow(participants), ".")
  }

  # Find a six-game perfect matching that eliminates same-conference games,
  # then minimizes rank distance between opponents.
  solve_pairs <- function(remaining) {
    if (!length(remaining)) {
      return(list(conflicts = 0L, rank_distance = 0L,
                  pairs = matrix(integer(), ncol = 2L)))
    }

    first <- remaining[[1]]
    candidates <- remaining[-1]
    best <- NULL

    for (opponent in candidates) {
      tail_result <- solve_pairs(remaining[!remaining %in% c(first, opponent)])
      same_conf <- identical(
        as.character(participants$conf[[first]]),
        as.character(participants$conf[[opponent]])
      )
      candidate <- list(
        conflicts = tail_result$conflicts + as.integer(same_conf),
        rank_distance = tail_result$rank_distance + abs(first - opponent),
        pairs = rbind(c(first, opponent), tail_result$pairs)
      )

      if (is.null(best) ||
          candidate$conflicts < best$conflicts ||
          (candidate$conflicts == best$conflicts &&
           candidate$rank_distance < best$rank_distance)) {
        best <- candidate
      }
    }
    best
  }

  pairing <- solve_pairs(seq_len(nrow(participants)))
  if (pairing$conflicts > 0L) {
    stop(
      "Could not construct conference-safe ", prefix,
      " First Four games. Remaining same-conference pairings: ",
      pairing$conflicts, ". Refusing to publish an invalid bracket."
    )
  }

  bind_rows(lapply(seq_len(nrow(pairing$pairs)), function(i) {
    participants[pairing$pairs[i, ], , drop = FALSE] |>
      mutate(
        pair_number = i,
        opening_round_game = paste0(prefix, "-", i)
      )
  }))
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

# Build the pre-play-in group from all 32 direct at-large teams plus any
# direct AQ that independently clears the at-large selection cutoff. Rank them
# together by pairwise predicted rank so an elite AQ can earn a top national seed.
direct_entries <- field |>
  filter(!opening_round)
if (nrow(direct_entries) != 52L) {
  stop("Expected 52 direct-entry teams before assigning bracket slots.")
}

direct_at_large <- direct_entries |>
  filter(bid_type == "At-Large")
direct_automatic <- direct_entries |>
  filter(bid_type == "Automatic")
if (nrow(direct_at_large) != 32L || nrow(direct_automatic) != 20L) {
  stop("Expected 32 direct at-large teams and 20 direct automatic qualifiers.")
}

aq_at_large_caliber <- direct_automatic |>
  filter(at_large_caliber) |>
  arrange(predicted_rank, team)
aq_only_direct <- direct_automatic |>
  filter(!at_large_caliber) |>
  arrange(predicted_rank, team)

top_direct_slots <- bind_rows(direct_at_large, aq_at_large_caliber) |>
  arrange(predicted_rank, team) |>
  transmute(
    slot_id = team_key,
    bid_group = if_else(bid_type == "At-Large", "At-Large", "AQ at-large-caliber"),
    is_play_in = FALSE,
    opening_round_game = NA_character_
  )

remaining_direct_slots <- aq_only_direct |>
  transmute(
    slot_id = team_key,
    bid_group = "AQ-only",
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
  arrange(desc(pair_number)) |>
  select(-pair_number)

aq_play_in_slots <- play_in_slots |>
  filter(bid_group == "AQ") |>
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

if (sum(top_direct_slots$bid_group == "At-Large") != 32L ||
    nrow(top_direct_slots) != 32L + nrow(aq_at_large_caliber) ||
    nrow(at_large_play_in_slots) != 6L ||
    nrow(remaining_direct_slots) != nrow(aq_only_direct) ||
    nrow(top_direct_slots) + nrow(remaining_direct_slots) != 52L ||
    nrow(aq_play_in_slots) != 6L) {
  stop("Bid hierarchy failed: direct at-large teams and at-large-caliber AQs must precede the 6 AL play-in slots, followed by AQ-only teams and 6 AQ play-in slots.")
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

# The bracket is displayed as a national seed-line board, not four regions.
# Keep the 64 slot numbers and 16 seed lines; no regional preferences or
# regional conference-matchup constraints are needed.
bracket_slots <- bracket_slots |>
  mutate(
    regional_seed = ceiling(overall_seed / 4L),
    region = NA_character_,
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

if (sum(top_direct_slots$bid_group == "At-Large") != 32L ||
    nrow(top_direct_slots) != 32L + nrow(aq_at_large_caliber) ||
    nrow(at_large_play_in_slots) != 6L ||
    nrow(remaining_direct_slots) != nrow(aq_only_direct) ||
    nrow(top_direct_slots) + nrow(remaining_direct_slots) != 52L ||
    nrow(aq_play_in_slots) != 6L) {
  stop("Bid hierarchy failed: direct at-large teams and at-large-caliber AQs must precede the 6 AL play-in slots, followed by AQ-only teams and 6 AQ play-in slots.")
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
  mutate(predicted_seed = regional_seed) |>
  arrange(overall_seed, opening_round_game, team)

# Each First Four game contains two teams competing for the same national
# seed-line slot. There is deliberately no regional assignment.
play_in_slot_audit <- field |>
  filter(opening_round) |>
  group_by(opening_round_game) |>
  summarise(
    teams = n(),
    seeds = n_distinct(regional_seed),
    slots = n_distinct(overall_seed),
    team_list = paste(team, collapse = " vs "),
    seed_list = paste(sort(unique(regional_seed)), collapse = ", "),
    slot_list = paste(sort(unique(overall_seed)), collapse = ", "),
    .groups = "drop"
  )

print(play_in_slot_audit, n = Inf)

if (nrow(play_in_slot_audit) != 12L ||
    any(play_in_slot_audit$teams != 2L) ||
    any(play_in_slot_audit$seeds != 1L) ||
    any(play_in_slot_audit$slots != 1L)) {
  stop("First Four validation failed. See matchup audit printed above.")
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

# Remove any source-provided logo columns before joining so PEARatings
# fields cannot create logo.x/logo.y collisions with the ESPN logo lookup.
field <- field |>
  select(-any_of(c("logo", "team_logo", "espn_logo"))) |>
  left_join(
    logo_lookup |> rename(espn_logo = logo),
    by = "team_key"
  ) |>
  mutate(
    logo = espn_logo,
    team_logo = espn_logo,
    season_year = season_year,
    season = season_label
  ) |>
  transmute(
    team, overall_seed, regional_seed, region, bid_type, at_large_caliber, opening_round,
    opening_round_game, opening_round_game_number, opening_round_slot,
    bid_type_rank, selection_probability, predicted_rank, predicted_seed,
    aq_status = ifelse(
      bid_type == "Automatic" & team_key %in% aq_overrides$team_key,
      ifelse(at_large_caliber,
        "Manual conference tournament champion (at-large caliber)",
        "Manual conference tournament champion (AQ-only)"),
      ifelse(bid_type == "Automatic",
        ifelse(at_large_caliber,
          "Projected conference leader (at-large caliber)",
          "Projected conference leader (AQ-only)"),
        "At-large projection")
    ),
    conf, conf_wins, conf_losses, NET, KPI, SOR, WAB, Resume_Avg, BPI, KP, TRK, Quality_Avg,
    Q1_wins, Q1_losses, Q1_pct, Q2_wins, Q2_losses, Q2_pct,
    Q3_wins, Q3_losses, Q3_pct, Q4_wins, Q4_losses, Q4_pct,
    logo, team_logo, season_year, season
  ) |>
  arrange(overall_seed, opening_round_game, team)

if (
  sum(field$opening_round & field$bid_type == "Automatic") != 12L ||
  sum(field$opening_round & field$bid_type == "At-Large") != 12L ||
  sum(!field$opening_round) != 52L ||
  dplyr::n_distinct(field$opening_round_game[!is.na(field$opening_round_game)]) != 12L
) {
  stop("First Four validation failed: expected 12 AQ, 12 at-large, 52 direct, 12 play-in games.")
}
slot_audit <- field |>
  distinct(overall_seed, regional_seed) |>
  count(regional_seed, name = "slots")
if (nrow(slot_audit) != 16L || any(slot_audit$slots != 4L) ||
    any(table(factor(slot_audit$regional_seed, levels = 1:16)) != 1L)) {
  stop("Seed-line validation failed: expected four national slots on each of 16 seed lines.")
}

bubble <- ratings |>
  filter(!team_key %in% selected_field_keys) |>
  select(-any_of(c("logo", "team_logo", "espn_logo"))) |>
  left_join(
    logo_lookup |> rename(espn_logo = logo),
    by = "team_key"
  ) |>
  mutate(logo = espn_logo, team_logo = espn_logo) |>
  arrange(desc(selection_probability)) |>
  slice_head(n = 8) |>
  mutate(status = if_else(row_number() <= 4L, "First Four Out", "Next Four Out")) |>
  transmute(
    team, status, selection_probability, predicted_rank, predicted_seed, conf,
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

# Export interpretable model weights and one-unit improvement effects.
# Rank predictors improve by moving one place toward rank 1; quadrant wins
# improve by +1, losses by -1, and percentages by +1 percentage point.
rank_predictors <- c(
  "NET", "KPI", "SOR", "WAB", "BPI", "KP", "TRK"
)
selection_coefs <- model_coefficients(models$selection_model)
seed_coefs <- model_coefficients(models$seed_model)
model_effect_features <- unique(c(feature_columns, seed_feature_columns))
model_effects <- bind_rows(lapply(model_effect_features, function(feature) {
  scale_value <- unname(models$scaler$scales[[feature]])
  if (!length(scale_value) || !is.finite(scale_value) || scale_value == 0) scale_value <- 1

  is_rank <- feature %in% rank_predictors
  is_loss <- grepl("_losses$", feature)
  is_pct <- grepl("_pct$", feature)
  raw_improvement <- if (is_rank || is_loss) -1 else if (is_pct) 0.01 else 1
  unit_label <- if (is_rank) "1 rank place better" else
    if (is_loss) "1 fewer loss" else
    if (is_pct) "1 percentage point higher" else "1 additional win"

  selection_beta <- if (feature %in% names(selection_coefs)) unname(selection_coefs[[feature]]) else NA_real_
  seed_beta <- if (feature %in% names(seed_coefs)) unname(seed_coefs[[feature]]) else NA_real_
  scaled_change <- raw_improvement / scale_value

  tibble(
    feature = feature,
    improvement_unit = unit_label,
    selection_beta_per_sd = selection_beta,
    selection_odds_ratio_per_improvement = if (is.finite(selection_beta)) exp(selection_beta * scaled_change) else NA_real_,
    seed_beta_per_sd = seed_beta,
    seed_change_per_improvement = NA_real_
  )
}))

write_csv(field, file.path(output_dir, "bracketology_teams.csv"), na = "")
write_csv(bubble, file.path(output_dir, "bracketology_bubble.csv"), na = "")
write_csv(
  seed_score_contributions,
  file.path(output_dir, "bracketology_seed_score_contributions.csv"),
  na = ""
)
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
    selection_model_type = models$selection_model_type,
    seed_model_type = models$seed_model_type,
    selection_lambda = models$selection_lambda,
    seed_lambda = models$seed_lambda,
    model_effects = model_effects,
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
message("Production models: ridge logistic (lambda 0.1) + pairwise logistic ranking (lambda ", models$seed_lambda, ").")
message("Season: ", season_label, " | PEARatings snapshot: ", pearatings_date_tag,
        if (pearatings_snapshot_date < today_et) " (previous saved snapshot)" else "")
message("Raw PEARatings Team Sheets: ", pear_source_file)
message("Standardized resume: ", snapshot_file)
message("Field: ", nrow(field), " | AQ: 32 | At-large: 44")
message("First Four: 12 AQ teams + 12 at-large teams")
message("Outputs: ", output_dir)
message("============================================================")
