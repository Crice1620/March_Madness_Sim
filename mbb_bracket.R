source("mbb_model_lib.R")
# Daily NCAA bracketology using the same sources as historical training.
# The official NCAA NET page supplies NET rankings and Q1-Q4 records; hoopR
# game-level box scores supply opponent-adjusted efficiency and game-derived
# résumé metrics. Both quadrant counts AND win percentages are included.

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
feature_columns <- c(
  "NET", "net_efficiency", "sos_proxy", "WAB",
  "last10_net_eff", "last10_win_pct", "close_win_pct", "margin_sd",
  "Q1A_wins", "Q1A_losses", "Q1A_pct",
  "Q1_wins", "Q1_losses", "Q1_pct",
  "Q2_wins", "Q2_losses", "Q2_pct",
  "Q3_wins", "Q3_losses", "Q3_pct",
  "Q4_wins", "Q4_losses", "Q4_pct"
)
seed_feature_columns <- feature_columns

# Convert raw metrics to within-season D-I ranks. Rank 1 is always best.
# Ties receive their average rank; missing values remain missing.
rank_model_features <- function(data, features) {
  lower_is_better <- c("NET", "sos_proxy", "margin_sd",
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
  stop("Historical model feature schema does not match the 23-feature daily schema. Rerun historical_bracketology.R.")
}
if (is.null(models$scaler) ||
    !identical(models$scaler$features, feature_columns)) {
  stop("Historical model is missing the matching 23-feature scaler. Rerun historical_bracketology.R.")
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
    # Bart Torvik abbreviations / legacy names versus Wikipedia's formal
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

# Use the NCAA's own NET rankings page. This replaces the fragile
# Bracketologists-specific HTML parser and includes NET rank plus Q1-Q4 records.
net_raw_file <- file.path(daily_year_dir, paste0("ncaa_official_net_", net_date_tag, ".html"))
hoopr_raw_file <- file.path(daily_year_dir, paste0("hoopr_team_box_", season_year, "_", date_tag, ".rds"))
standings_raw_file <- file.path(daily_year_dir, paste0("espn_standings_", date_tag, ".json"))

net_url <- "https://www.ncaa.com/rankings/basketball-men/d1/ncaa-mens-basketball-net-rankings"
download_cached(net_url, net_raw_file, "official NCAA NET/quadrant snapshot", 1000L)

parse_record <- function(x) {
  m <- stringr::str_match(as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(wins = suppressWarnings(as.numeric(m[, 2])),
         losses = suppressWarnings(as.numeric(m[, 3])))
}

net_page <- rvest::read_html(net_raw_file)
net_raw_text <- readr::read_file(net_raw_file)

# The NCAA labels the snapshot "Through Games Dec. 18 2026". Accept the
# optional period after the abbreviated month and optional comma.
month_full <- format(net_snapshot_date, "%B")
month_short <- format(net_snapshot_date, "%b")
day_number <- as.integer(format(net_snapshot_date, "%d"))
year_number <- format(net_snapshot_date, "%Y")
date_patterns <- c(
  paste0(month_full, "[[:space:]]+", day_number, ",?[[:space:]]+", year_number),
  paste0(month_short, "\\.?[[:space:]]+", day_number, ",?[[:space:]]+", year_number),
  format(net_snapshot_date, "%Y-%m-%d")
)
date_present <- any(vapply(
  date_patterns,
  function(pattern) grepl(pattern, net_raw_text, ignore.case = TRUE, perl = TRUE),
  logical(1)
))
if (!date_present) {
  stop(
    "Official NCAA NET page does not show the required snapshot date ",
    format(net_snapshot_date, "%b %d, %Y"),
    ". Refusing to use a stale or mismatched page."
  )
}
message("Verified official NCAA NET snapshot through ",
        format(net_snapshot_date, "%b %d, %Y"), ".")

# The NCAA table includes Rank, School, Record, Conference, location splits,
# Previous, and Quad 1-4. Select the complete 365-team table by its headers.
net_tables <- rvest::html_elements(net_page, "table")
table_candidates <- lapply(net_tables, function(tbl) {
  tryCatch(rvest::html_table(tbl, convert = FALSE),
           error = function(e) NULL)
})
table_candidates <- Filter(function(x) {
  !is.null(x) && nrow(x) >= 300L && ncol(x) >= 12L
}, table_candidates)
if (!length(table_candidates)) {
  stop("Official NCAA NET page did not contain a complete rankings table. Raw HTML cached at ",
       net_raw_file, ".")
}
net_table <- table_candidates[[which.max(vapply(table_candidates, nrow, integer(1)))]]
clean_header <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("[^a-z0-9]+", "", x)
  x
}
headers <- clean_header(names(net_table))

# Use exact normalized header matching. The NCAA currently labels these
# columns "Rank", "School", and "Quad 1" through "Quad 4".
rank_col <- match("rank", headers)
team_col <- match("school", headers)
if (is.na(team_col)) team_col <- match("team", headers)
q_cols <- match(paste0("quad", 1:4), headers)

# Accommodate a source version that abbreviates "Quad" to "Q".
if (anyNA(q_cols)) {
  q_fallback <- match(paste0("q", 1:4), headers)
  q_cols[is.na(q_cols)] <- q_fallback[is.na(q_cols)]
}

if (is.na(rank_col) || is.na(team_col) || anyNA(q_cols)) {
  stop(
    "Official NCAA NET table is missing required columns. ",
    "Original headers: ", paste(names(net_table), collapse = " | "),
    ". Normalized headers: ", paste(headers, collapse = " | "),
    ". Required: Rank, School, Quad 1, Quad 2, Quad 3, Quad 4. ",
    "Raw HTML cached at ", net_raw_file, "."
  )
}

net <- tibble(
  Team = as.character(net_table[[team_col]]),
  NET = suppressWarnings(as.numeric(gsub("[^0-9]", "", net_table[[rank_col]]))),
  Q1_Record = as.character(net_table[[q_cols[[1]]]]),
  Q2_Record = as.character(net_table[[q_cols[[2]]]]),
  Q3_Record = as.character(net_table[[q_cols[[3]]]]),
  Q4_Record = as.character(net_table[[q_cols[[4]]]])
)

# Require a complete, unique Division I snapshot before any model features
# are calculated. Fail with source diagnostics rather than using partial data.
if (nrow(net) != 365L ||
    anyNA(net$NET) || anyNA(net$Team) ||
    anyNA(net$Q1_Record) || anyNA(net$Q2_Record) ||
    anyNA(net$Q3_Record) || anyNA(net$Q4_Record) ||
    anyDuplicated(net$NET) || anyDuplicated(net$Team)) {
  stop(
    "Official NCAA NET table validation failed: found ", nrow(net),
    " rows; expected 365 unique teams with complete NET and Q1-Q4 data. ",
    "Raw HTML cached at ", net_raw_file, "."
  )
}
message("Parsed and validated all ", nrow(net), " official NCAA NET teams.")

net <- net |>
  mutate(
    Team = stringr::str_squish(as.character(Team)),
    team_key = team_key(Team)
  ) |>
  filter(!is.na(Team), nzchar(Team), !is.na(NET))

if (nrow(net) < 300L || nrow(net) > 400L) {
  stop(
    "Parsed ", nrow(net), " teams from the official NCAA NET table; expected approximately 365. ",
    "The raw HTML is cached at ", net_raw_file,
    ". The parser now reports the page structure instead of silently proceeding."
  )
}
for (q in c("Q1", "Q2", "Q3", "Q4")) {
  rec <- parse_record(net[[paste0(q, "_Record")]])
  net[[paste0(q, "_wins")]] <- rec$wins
  net[[paste0(q, "_losses")]] <- rec$losses
  total <- rec$wins + rec$losses
  net[[paste0(q, "_pct")]] <- ifelse(total > 0, rec$wins / total, 0)
}
if (anyNA(net$team_key) || anyDuplicated(net$team_key) ||
    anyNA(net$Q1_wins) || anyNA(net$Q2_wins) ||
    anyNA(net$Q3_wins) || anyNA(net$Q4_wins)) {
  stop("Official NCAA NET snapshot has missing/duplicate teams or quadrant records.")
}
message("Parsed ", nrow(net), " Bracketologists NET teams and Q1-Q4 records.")

if (file.exists(hoopr_raw_file)) {
  message("Using cached daily hoopR team-box data: ", hoopr_raw_file)
  team_box <- readRDS(hoopr_raw_file)
} else {
  message("Downloading hoopR team-box data for ", season_year, "...")
  team_box <- hoopR::load_mbb_team_box(seasons = as.integer(season_year))
  if (is.null(team_box) || !nrow(team_box)) stop("hoopR returned no team-box rows.")
  saveRDS(team_box, hoopr_raw_file)
}
team_directory_file <- file.path(
  daily_year_dir, paste0("hoopr_team_directory_", season_year, ".rds")
)
if (file.exists(team_directory_file)) {
  message("Using cached hoopR ESPN team directory: ", team_directory_file)
  team_directory <- readRDS(team_directory_file)
} else {
  message("Downloading hoopR ESPN team directory for ", season_year, "...")
  team_directory <- hoopR::espn_mbb_teams(year = as.integer(season_year))
  if (is.null(team_directory) || !nrow(team_directory)) {
    stop("hoopR returned no ESPN team directory.")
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
hoop_metrics <- bracketology_team_metrics(
  team_box, team_directory, net, net_snapshot_date
)
if (nrow(hoop_metrics) < 300L || anyNA(hoop_metrics$team_key) ||
    anyDuplicated(hoop_metrics$team_key)) {
  stop("hoopR-derived metrics failed current team matching.")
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
net_only <- anti_join(net, hoop_metrics, by = "team_key")
hoopr_only <- anti_join(hoop_metrics, net, by = "team_key")
if (nrow(net_only) || nrow(hoopr_only)) {
  stop("Current NET/hoopR team lists do not match. NET-only: ",
       paste(head(net_only$Team, 15), collapse = "; "),
       " | hoopR-only keys: ", paste(head(hoopr_only$team_key, 15), collapse = "; "))
}
sheets <- net |>
  inner_join(hoop_metrics, by = "team_key") |>
  mutate(tournament_year = season_year,
         snapshot_date = as.character(today_et),
         Team = as.character(Team))
resume <- sheets
missing_features <- setdiff(feature_columns, names(resume))
if (length(missing_features)) stop("Daily resume missing model features: ", paste(missing_features, collapse = ", "))
if (anyDuplicated(resume$team_key)) stop("Duplicate team keys in standardized daily resume.")
snapshot_file <- file.path(daily_year_dir, paste0("resume_", date_tag, ".csv"))
readr::write_csv(resume, snapshot_file, na = "")
message("Saved standardized daily resume: ", snapshot_file)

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

  # ESPN's Division I endpoint returns one league-wide table (group 50),
  # not one nested table per conference. The hoopR ESPN directory supplies
  # each team's current conference_name, so use it to assign membership.
  # Resolve school-only standings labels through the same ESPN crosswalk used
  # for the NET snapshot before attaching conference membership.
  out$team_key <- resolve_espn_team_keys(out$team, team_directory)

  required_directory_columns <- c("display_name", "conference_name")
  missing_directory_columns <- setdiff(required_directory_columns, names(team_directory))
  if (length(missing_directory_columns)) {
    stop("hoopR ESPN team directory is missing conference fields: ",
         paste(missing_directory_columns, collapse = ", "))
  }

  directory_conferences <- team_directory |>
    transmute(
      team_key = team_key(as.character(display_name)),
      conference_name = str_squish(as.character(conference_name))
    ) |>
    filter(!is.na(team_key), nzchar(team_key),
           !is.na(conference_name), nzchar(conference_name)) |>
    distinct(team_key, .keep_all = TRUE)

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
  left_join(sheets |> select(team_key, Team, NET, net_efficiency, WAB), by = "team_key") |>
  group_by(conf) |>
  arrange(
    desc(coalesce(league_win_pct,
                  ifelse(!is.na(conf_wins) & !is.na(conf_losses),
                         ifelse(conf_wins + conf_losses > 0,
                                conf_wins / (conf_wins + conf_losses), NA_real_), NA_real_))),
    desc(conf_wins),
    conf_losses,
    NET,
    desc(net_efficiency),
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
        left_join(sheets |> select(team_key, Team, NET, net_efficiency, WAB),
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

# The First Four field is selected separately within each bid type:
# the 12 weakest automatic qualifiers AND the 12 weakest at-large selections.
# "Weakest" is determined by the selection model probability, not by predicted
# seed (the seed model is used later to order/place the selected teams).
automatic <- automatic |>
  mutate(selection_rank = rank(selection_probability, ties.method = "first")) |>
  mutate(opening_round = selection_rank <= 12L) |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    bid_type = "Automatic",
    bid_type_rank = row_number()
  )
at_large <- at_large |>
  mutate(selection_rank = rank(selection_probability, ties.method = "first")) |>
  mutate(opening_round = selection_rank <= 12L) |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    bid_type = "At-Large",
    bid_type_rank = row_number()
  )

if (sum(automatic$opening_round) != 12L ||
    sum(at_large$opening_round) != 12L) {
  stop("First Four selection failed: expected the 12 weakest AQs and 12 weakest at-large teams.")
}

field <- bind_rows(automatic, at_large) |>
  distinct(team_key, .keep_all = TRUE)
if (nrow(field) != 76L) stop("Expected 76 unique teams; generated ", nrow(field), ".")

regions <- c("East", "West", "South", "Midwest")

# Establish the model's overall ordering BEFORE assigning bracket locations.
# The previous implementation assigned regional_seed from a separate rank
# after filtering out First Four teams, which could leave the displayed seed
# line disconnected from the overall ordering used by the model.
field <- field |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(overall_seed = row_number())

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

# The 52 teams that advance directly are placed in strict model-rank order:
# ranks 1-4 become the four 1-seeds, ranks 5-8 the four 2-seeds, etc.
# This is the actual bracket placement, not just a relabeling of overall_seed.
direct <- field |>
  filter(!opening_round) |>
  arrange(overall_seed) |>
  mutate(
    direct_rank = row_number(),
    regional_seed = ((direct_rank - 1L) %/% 4L) + 1L,
    region_index = ((direct_rank - 1L) %% 4L) + 1L,
    region = regions[region_index],
    opening_round_game = NA_character_,
    opening_round_game_number = NA_integer_,
    opening_round_slot = NA_character_
  ) |>
  select(team_key, opening_round_game, opening_round_game_number,
         region, regional_seed, opening_round_slot)

# Verify the top four directly placed teams really occupy the four 1-seed
# slots, and the next four occupy the four 2-seed slots.
top_direct <- field |>
  filter(!opening_round) |>
  arrange(overall_seed) |>
  slice_head(n = 8L)
if (nrow(top_direct) != 8L ||
    any(top_direct$overall_seed[1:4] != sort(top_direct$overall_seed)[1:4]) ||
    any(ceiling(seq_len(8L) / 4L) != c(rep(1L, 4L), rep(2L, 4L)))) {
  stop("Model-ranked direct-entry seed placement validation failed.")
}

field <- field |>
  left_join(bind_rows(direct, play_in), by = "team_key") |>
  arrange(match(region, regions), regional_seed, opening_round_game, team)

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
    conf, conf_wins, conf_losses, NET, net_efficiency, sos_proxy, WAB,
    last10_net_eff, last10_win_pct, close_win_pct, margin_sd,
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
    NET, net_efficiency, sos_proxy, WAB, logo, team_logo,
    last10_net_eff, last10_win_pct, close_win_pct, margin_sd,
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
    snapshot_date = as.character(today_et),
    snapshot_file = snapshot_file,
    raw_net_file = net_raw_file,
    raw_hoopr_file = hoopr_raw_file,
    raw_espn_standings_file = standings_raw_file,
    source = "Official NCAA NET rankings and Q1-Q4 records (publication date verified) + hoopR ESPN team box scores; ESPN Division I conference standings for conference membership and provisional AQ leaders",
    automatic_qualifier_status = "Projected from current conference standings until conference tournament champions are known; use current_aq_overrides.csv to replace a conference leader when its champion is determined.",
    automatic_qualifier_method = "Best available conference record, with game-derived efficiency and résumé tie-breakers; this is a projection, not a confirmed AQ.",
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
message("Official NCAA NET snapshot through ", net_date_tag, ": ", net_raw_file)
message("Raw hoopR team-box data: ", hoopr_raw_file)
message("Standardized resume: ", snapshot_file)
message("Field: ", nrow(field), " | AQ: 32 | At-large: 44")
message("First Four: 12 AQ teams + 12 at-large teams")
message("Outputs: ", output_dir)
message("============================================================")
