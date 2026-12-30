source("mbb_model_lib.R")
# Historical NCAA bracketology: Selection Sunday source rebuild + model training.
#
# Predictors are sourced independently from the previous Team Sheets model:
#   - NET, KPI, SOR, WAB, BPI, KenPom, Torvik, and quadrant records: cached Torvik Team Sheets
#   - Opponent-adjusted efficiency and game-derived résumé metrics: hoopR team box scores
# Labels:
#   - Actual selected teams and seeds: NCAA bracket API
#
# Historical seasons are selected automatically from the Selection Sunday
# calendar below. 2020 is excluded because no tournament was played.
# Q1A and the other quadrant records are read directly from the Selection Sunday Torvik Team Sheets.
#
# Raw downloads are cached before parsing. Reruns reuse existing raw files.

options(stringsAsFactors = FALSE)

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite",
              "httr2", "rvest")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing, dependencies = NA)
}
still_missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(still_missing)) {
  stop("Could not install required packages: ",
       paste(still_missing, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tibble)
})

# ---------------------------------------------------------------------------
# 1. Paths and historical Selection Sunday dates
# ---------------------------------------------------------------------------

root_dir <- "data/bracketology"
historical_dir <- file.path(root_dir, "historical")
raw_dir <- file.path(historical_dir, "raw")
hoopr_raw_dir <- file.path(raw_dir, "hoopr_team_box")
net_raw_dir <- file.path(raw_dir, "net")
processed_dir <- file.path(historical_dir, "processed")
model_dir <- file.path(root_dir, "model")

for (path in c(raw_dir, hoopr_raw_dir, net_raw_dir,
               processed_dir, model_dir)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

# Discover each completed Selection Sunday from the Bracketologists daily archive.
# Probe Sundays in March; a valid snapshot must contain a full D-I team list.
today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
find_selection_sunday <- function(year) {
  # Selection Sunday in the modern NCAA calendar falls on the Sunday
  # nearest March 15. Search the surrounding week rather than maintaining
  # a manually edited year/date table.
  candidates <- seq(as.Date(sprintf("%d-03-11", year)),
                    as.Date(sprintf("%d-03-19", year)), by = "day")
  candidates <- candidates[as.POSIXlt(candidates)$wday == 0L]
  if (!length(candidates)) return(as.Date(NA))
  candidates[[which.min(abs(as.integer(candidates - as.Date(sprintf("%d-03-15", year)))))]]
}
candidate_years <- setdiff(2019L:as.integer(format(today_et, "%Y")), 2020L)
selection_calendar <- tibble(
  tournament_year = candidate_years,
  selection_date = as.Date(vapply(candidate_years, function(y) {
    as.character(find_selection_sunday(y))
  }, character(1)))
) |>
  filter(!is.na(selection_date), selection_date <= today_et)
selection_calendar_cache_dir <- file.path(raw_dir, "selection_calendar")
dir.create(selection_calendar_cache_dir, recursive = TRUE, showWarnings = FALSE)
write_csv(selection_calendar, file.path(selection_calendar_cache_dir, "selection_sunday_dates.csv"))
if (!nrow(selection_calendar)) stop("No completed Selection Sunday snapshots were discovered.")
selection_dates <- selection_calendar |> arrange(tournament_year)
message("Discovered completed seasons: ", paste(selection_dates$tournament_year, collapse = ", "))

write_raw_bytes <- function(bytes, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".tmp")
  con <- file(tmp, open = "wb")
  writeBin(bytes, con)
  close(con)
  if (file.exists(path)) unlink(path)
  if (!file.rename(tmp, path)) {
    if (file.exists(tmp)) unlink(tmp)
    stop("Could not finalize raw cache file: ", path)
  }
  invisible(path)
}

download_cached <- function(url, path, min_bytes = 100L) {
  if (file.exists(path) && is.finite(file.info(path)$size) &&
      file.info(path)$size >= min_bytes) {
    message("Using cached raw file: ", path)
    return(invisible(path))
  }
  message("Downloading: ", url)
  resp <- httr2::request(url) |>
    httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
    httr2::req_timeout(180) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  httr2::resp_check_status(resp)
  bytes <- httr2::resp_body_raw(resp)
  if (length(bytes) < min_bytes) stop("Downloaded source was unexpectedly small: ", url)
  write_raw_bytes(bytes, path)
  invisible(path)
}

# ---------------------------------------------------------------------------
# 2. Team-name normalization
# ---------------------------------------------------------------------------

team_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  # Transliterate accented school names (e.g. San José State -> San Jose State)
  # before punctuation cleanup so both directory and source labels retain the same letters.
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
  # Normalize "State" wherever it appears, including before a mascot.
  # Source labels often say "Appalachian State Mountaineers" while ESPN
  # directory fields may use "Appalachian St"; end-only replacement misses it.
  x <- gsub("\\bstate\\b", "st", x, perl = TRUE)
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
    # hoopR abbreviations / legacy names versus Wikipedia's formal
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
    "queens n c" = "queens university of charlotte",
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


# Pull the complete Division I men's basketball alignment list from Wikipedia.
# Unlike tournament AQ tables, this includes every current and former program,
# including schools that never qualified for the NCAA tournament.
get_wikipedia_d1_names <- function() {
  raw_html <- file.path(raw_dir, "wikipedia_d1_alignment_history.html")
  page_url <- paste0(
    "https://en.wikipedia.org/wiki/",
    "NCAA_Division_I_men%27s_basketball_alignment_history"
  )

  if (!file.exists(raw_html)) {
    message("Downloading Wikipedia Division I program alignment list...")
    resp <- httr2::request(page_url) |>
      httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
      httr2::req_timeout(90) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform()
    httr2::resp_check_status(resp)
    bytes <- httr2::resp_body_raw(resp)
    if (length(bytes) < 10000L) {
      stop("Wikipedia Division I alignment page was unexpectedly small.")
    }
    write_raw_bytes(bytes, raw_html)
  }

  doc <- rvest::read_html(raw_html)
  items <- rvest::html_elements(doc, "div.mw-parser-output li")
  item_text <- stringr::str_squish(rvest::html_text2(items))
  anchors <- rvest::html_element(items, "a")
  school_names <- stringr::str_squish(rvest::html_text2(anchors))

  # Alignment entries include a year range. The first link in each entry is
  # the school name; ignore citations, navigation and unrelated list items.
  keep <- stringr::str_detect(item_text, "\\b(19|20)[0-9]{2}\\b") &
    !is.na(school_names) & nzchar(school_names) &
    !stringr::str_detect(school_names, "^(edit|citation needed)$")
  out <- tibble(
    wikipedia_team = school_names[keep],
    wikipedia_key = team_key(school_names[keep])
  ) |>
    filter(!is.na(wikipedia_key), nzchar(wikipedia_key)) |>
    distinct(wikipedia_key, .keep_all = TRUE)

  if (nrow(out) < 300L) {
    stop(
      "Wikipedia alignment list extraction returned only ", nrow(out),
      " schools. Cached source preserved at ", raw_html,
      "; refusing to run an incomplete name check."
    )
  }

  attr(out, "source_url") <- page_url
  out
}

parse_record <- function(x) {
  m <- stringr::str_match(
    as.character(x),
    "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$"
  )
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}

# ---------------------------------------------------------------------------
# 3. NCAA tournament labels (actual field and seeds)
# ---------------------------------------------------------------------------

extract_bracket_teams <- function(x) {
  found <- list()
  add_team <- function(name, seed) {
    name <- as.character(name)[1]
    seed <- suppressWarnings(as.integer(as.character(seed)[1]))
    if (!is.na(name) && nzchar(name) && !is.na(seed) && seed >= 1L && seed <= 16L) {
      found[[length(found) + 1L]] <<- tibble(Team = name, seed = seed)
    }
  }
  walk <- function(node) {
    if (!is.list(node)) return(invisible(NULL))
    nms <- names(node)
    if (!is.null(nms)) {
      name_keys <- c("teamName", "team_name", "nameShort", "name", "schoolName")
      seed_keys <- c("seed", "seedNumber", "seed_number", "teamSeed")
      nk <- name_keys[name_keys %in% nms]
      sk <- seed_keys[seed_keys %in% nms]
      if (length(nk) && length(sk)) add_team(node[[nk[[1]]]], node[[sk[[1]]]])

      # Some NCAA payload versions represent a matchup as home/away names
      # and separate homeSeed/awaySeed values.
      if (all(c("homeTeam", "homeSeed") %in% nms)) add_team(node$homeTeam, node$homeSeed)
      if (all(c("awayTeam", "awaySeed") %in% nms)) add_team(node$awayTeam, node$awaySeed)
      if (all(c("homeTeamName", "homeTeamSeed") %in% nms)) add_team(node$homeTeamName, node$homeTeamSeed)
      if (all(c("awayTeamName", "awayTeamSeed") %in% nms)) add_team(node$awayTeamName, node$awayTeamSeed)
    }
    for (child in node) walk(child)
    invisible(NULL)
  }
  walk(x)
  result <- bind_rows(found)
  if (!nrow(result)) return(result)
  result |>
    mutate(team_key = team_key(Team)) |>
    distinct(team_key, .keep_all = TRUE)
}

get_ncaa_labels <- function(year) {
  raw_file <- file.path(raw_dir, paste0("ncaa_bracket_", year, ".json"))
  url <- paste0("https://ncaa-api.henrygd.me/brackets/basketball-men/d1/", year)
  download_cached(url, raw_file, min_bytes = 100L)

  payload <- jsonlite::fromJSON(raw_file, simplifyVector = FALSE)
  labels <- extract_bracket_teams(payload)

  expected_teams <- if (as.integer(year) >= 2027L) 76L else 68L
  if (nrow(labels) != expected_teams) {
    stop(
      "NCAA bracket parser returned ", nrow(labels), " unique teams for ",
      year, "; expected ", expected_teams, ". Raw JSON is cached at ", raw_file,
      ". Fix the parser and rerun; the source will not be downloaded again."
    )
  }

  labels |>
    transmute(
      tournament_year = as.integer(year),
      label_team = Team,
      team_key = team_key(Team),
      seed = as.integer(seed),
      selected = 1L
    )
}

# Automatic qualifiers are sourced from the manually maintained daily
# conference-champion overrides for the newly completed season. Older seasons
# reuse the AQ lists already archived in historical/processed; no AQ scraping.
get_ncaa_automatic_qualifiers <- function(year) {
  year <- as.integer(year)

  if (year >= 2027L) {
    aq_file <- file.path(
      root_dir, "daily", as.character(year), "current_aq_overrides.csv"
    )
    if (!file.exists(aq_file)) {
      stop("Manual AQ file is missing for ", year, ": ", aq_file)
    }

    aq_input <- readr::read_csv(
      aq_file,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE,
      na = c("", "NA")
    )
    if (!all(c("conf", "team") %in% names(aq_input))) {
      stop("The current-season AQ file must contain conf and team columns: ", aq_file)
    }

    aq_teams <- aq_input |>
      mutate(
        conf = stringr::str_squish(conf),
        team = stringr::str_squish(team)
      ) |>
      filter(!is.na(conf), nzchar(conf), !is.na(team), nzchar(team))

    if (anyDuplicated(aq_teams$conf) || anyDuplicated(team_key(aq_teams$team))) {
      stop("The current-season AQ file contains duplicate conferences or teams: ", aq_file)
    }
    if (nrow(aq_teams) != 32L) {
      stop(
        "Expected 32 manually entered conference champions for ", year,
        " but found ", nrow(aq_teams), ". Complete current_aq_overrides.csv ",
        "before running the historical update."
      )
    }

    return(tibble(
      tournament_year = year,
      automatic_qualifier = aq_teams$team,
      team_key = team_key(aq_teams$team)
    ))
  }

  aq_file <- file.path(
    processed_dir, paste0("aq_champions_", year, ".csv")
  )
  if (!file.exists(aq_file)) {
    stop(
      "Archived AQ list is missing for historical season ", year,
      ": ", aq_file, ". The script will not scrape or guess AQs."
    )
  }
  archived <- readr::read_csv(aq_file, show_col_types = FALSE)
  if (!"aq_team" %in% names(archived)) {
    stop("Archived AQ file has no aq_team column: ", aq_file)
  }

  result <- tibble(
    tournament_year = year,
    automatic_qualifier = stringr::str_squish(as.character(archived$aq_team)),
    team_key = team_key(archived$aq_team)
  ) |>
    filter(!is.na(team_key), nzchar(team_key)) |>
    distinct(team_key, .keep_all = TRUE)

  expected_aqs <- if (year %in% c(2021L, 2025L, 2026L)) 31L else 32L
  if (nrow(result) != expected_aqs) {
    stop(
      "Archived AQ file for ", year, " contains ", nrow(result),
      " unique teams; expected ", expected_aqs, ". File: ", aq_file
    )
  }
  result
}

# ---------------------------------------------------------------------------
# 4. Historical Torvik Team Sheets
# ---------------------------------------------------------------------------

get_pearatings_snapshot <- function(year, selection_date) {
  # Reuse the standardized daily PEARatings Selection Sunday snapshot.
  pear_file <- file.path(
    root_dir, "daily", as.character(year),
    paste0("pearatings_team_sheets_", as.character(selection_date), ".csv")
  )
  # For the newly completed season, archive the latest saved daily
  # snapshot as the Selection Sunday historical snapshot. The run is expected
  # to happen on Selection Sunday, after the daily snapshot has been saved.
  if (!file.exists(pear_file) && as.integer(year) >= 2027L) {
    daily_dir <- file.path(root_dir, "daily", as.character(year))
    candidates <- list.files(
      daily_dir,
      pattern = "^pearatings_team_sheets_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.csv$",
      full.names = TRUE
    )
    if (!length(candidates)) {
      stop("No saved daily PEARatings snapshots exist for season ", year,
           " in ", daily_dir)
    }
    candidate_dates <- as.Date(
      sub("^pearatings_team_sheets_([0-9-]+)\\.csv$", "\\1",
          basename(candidates))
    )
    latest_idx <- which.max(candidate_dates)
    latest_file <- candidates[[latest_idx]]
    latest_date <- candidate_dates[[latest_idx]]
    if (is.na(latest_date) || latest_date != as.Date(selection_date)) {
      stop(
        "The latest saved PEARatings snapshot for ", year, " is dated ",
        latest_date, " but Selection Sunday is ", selection_date,
        ". Run the daily snapshot first on Selection Sunday, then rerun historical training."
      )
    }
    if (!file.copy(latest_file, pear_file, overwrite = TRUE)) {
      stop("Could not archive the latest daily snapshot to ", pear_file)
    }
    raw_archive <- file.path(
      raw_dir,
      paste0("pearatings_selection_sunday_", year, "_", latest_date, ".csv")
    )
    if (!file.copy(latest_file, raw_archive, overwrite = TRUE)) {
      stop("Could not preserve the original daily snapshot in historical raw data: ",
           raw_archive)
    }
    message("Archived latest daily PEARatings snapshot: ", latest_file)
    message("Historical snapshot copy: ", raw_archive)
  }

  if (!file.exists(pear_file)) {
    stop(
      "Selection Sunday PEARatings snapshot is missing for ", year,
      ": ", pear_file, ". The latest daily snapshot must first be saved under the Selection Sunday date."
    )
  }

  # Preserve a second immutable copy in historical/raw even when the daily
  # workflow already created the canonical Selection Sunday filename.
  raw_archive <- file.path(
    raw_dir,
    paste0("pearatings_selection_sunday_", year, "_", as.Date(selection_date), ".csv")
  )
  if (!file.exists(raw_archive) &&
      !file.copy(pear_file, raw_archive, overwrite = FALSE)) {
    stop("Could not preserve the Selection Sunday snapshot in historical raw data: ",
         raw_archive)
  }

  if (file.exists(pear_file)) {
    message("Reading saved PEARatings Selection Sunday snapshot: ", pear_file)
    pear <- readr::read_csv(pear_file, show_col_types = FALSE, progress = FALSE)
    required <- c(
      "tournament_year", "snapshot_date", "Team", "NET", "KPI", "SOR",
      "WAB", "Resume_Avg", "BPI", "KP", "TRK", "Quality_Avg",
      "Q1A_wins", "Q1A_losses", "Q1A_pct",
      "Q1_wins", "Q1_losses", "Q2_wins", "Q2_losses",
      "Q3_wins", "Q3_losses", "Q4_wins", "Q4_losses"
    )
    missing <- setdiff(required, names(pear))
    if (length(missing)) {
      stop("Saved PEARatings snapshot is missing columns: ",
           paste(missing, collapse = ", "), ". File: ", pear_file)
    }
    if (nrow(pear) < 300L || nrow(pear) > 400L ||
        anyDuplicated(pear$Team) || anyDuplicated(pear$NET) ||
        anyNA(pear[, required, drop = FALSE])) {
      stop("Saved PEARatings Selection Sunday snapshot failed validation: ", pear_file)
    }
    if (!all(pear$tournament_year == as.integer(year)) ||
        !all(as.Date(pear$snapshot_date) == as.Date(selection_date))) {
      stop("Saved PEARatings snapshot season/date does not match requested Selection Sunday: ",
           pear_file)
    }
    pear$source <- "PEARatings"
    return(pear)
  }

  # Backward compatibility for the original historical raw Torvik CSV archive.
  raw_file <- file.path(raw_dir, paste0(year, "_teamsheets.csv"))
  if (!file.exists(raw_file)) {
    stop("No saved PEARatings Selection Sunday snapshot or legacy Torvik archive exists for ",
         year, ". Expected standardized file: ", pear_file)
  }
  message("Reading cached historical Torvik Team Sheets: ", raw_file)
  read_torvik_teamsheets(raw_file, year, selection_date)
}

# ---------------------------------------------------------------------------
# 5. hoopR game-level team box scores
# ---------------------------------------------------------------------------
get_hoopr_snapshot <- function(year, selection_date, net_snapshot) {
  raw_file <- file.path(hoopr_raw_dir, paste0("team_box_", year, ".rds"))
  if (file.exists(raw_file)) {
    message("Using cached hoopR team-box data: ", raw_file)
    box <- readRDS(raw_file)
  } else {
    message("Downloading hoopR team-box data for ", year, "...")
    box <- hoopR::load_mbb_team_box(seasons = as.integer(year))
    if (is.null(box) || !nrow(box)) stop("hoopR returned no team-box rows for ", year)
    saveRDS(box, raw_file)
  }
  directory_file <- file.path(hoopr_raw_dir, paste0("team_directory_", year, ".rds"))
  if (file.exists(directory_file)) {
    message("Using cached hoopR team directory: ", directory_file)
    team_directory <- readRDS(directory_file)
  } else {
    message("Downloading hoopR ESPN team directory for ", year, "...")
    team_directory <- hoopR::espn_mbb_teams(year = as.integer(year))
    if (is.null(team_directory) || !nrow(team_directory)) {
      stop("hoopR returned no ESPN team directory for ", year)
    }
    saveRDS(team_directory, directory_file)
  }

  metrics <- bracketology_team_metrics(
    box, team_directory, net_snapshot, selection_date
  )
  if (nrow(metrics) < 300L || anyNA(metrics$team_key) || anyDuplicated(metrics$team_key)) {
    stop("hoopR-derived metrics failed team-key validation for ", year,
         ". Cached raw data: ", raw_file)
  }
  metrics
}


# Resolve school-plus-mascot names against the NET school-name list.
# The longest matching school-name prefix is used; this avoids treating mascots
# as part of the school name and still supports source-specific aliases.
resolve_team_keys <- function(team_names, canonical_keys) {
  vapply(team_names, function(team_name) {
    if (is.na(team_name) || !nzchar(team_name)) return(NA_character_)

    cleaned <- tolower(as.character(team_name))
    cleaned <- gsub("&", " and ", cleaned, fixed = TRUE)
    cleaned <- gsub("[’']", "", cleaned)
    cleaned <- gsub("[^a-z0-9]+", " ", cleaned)
    tokens <- strsplit(trimws(gsub("\\s+", " ", cleaned)), " ", fixed = TRUE)[[1]]

    candidates <- vapply(seq_along(tokens), function(n) {
      team_key(paste(tokens[seq_len(n)], collapse = " "))
    }, character(1))

    # Choose the longest ORIGINAL name prefix, not the longest normalized
    # key. Abbreviations such as FIU are shorter than generic prefixes like
    # "Florida", but represent the more specific full school name.
    hit_positions <- which(candidates %in% canonical_keys)
    if (!length(hit_positions)) return(NA_character_)
    candidates[[max(hit_positions)]]
  }, character(1))
}

# ---------------------------------------------------------------------------
# 6. Build and validate season datasets
# ---------------------------------------------------------------------------

season_data <- list()
unmatched_rows <- list()
crosswalk_rows <- list()
resolution_failures <- list()
join_failures <- list()
resolution_debug_all <- list()
canonical_names_all <- list()

for (i in seq_len(nrow(selection_dates))) {
  yr <- selection_dates$tournament_year[[i]]
  sel_date <- selection_dates$selection_date[[i]]

  message("")
  message("============================================================")
  message("Building ", yr, " | Selection Sunday: ", sel_date)
  message("============================================================")

  net <- get_pearatings_snapshot(yr, sel_date)
  labels <- get_ncaa_labels(yr)
  aq_labels <- get_ncaa_automatic_qualifiers(yr)

  # Historical training uses Selection Sunday PEARatings predictors, actual
  # NCAA seeds, and the tournament's published automatic-qualifier list.
  net$team_key <- team_key(net$Team)
  labels$team_key <- team_key(labels$label_team)

  # Match AQ source names to the actual NCAA bracket labels. Sources can
  # differ by punctuation, "State"/"St.", or appended mascots. Use normalized
  # exact matches first, then accept a prefix match only when it identifies
  # exactly one NCAA bracket team.
  aq_exact_keys <- team_key(aq_labels$automatic_qualifier)
  bracket_keys <- labels$team_key

  aq_labels$team_key <- vapply(seq_along(aq_exact_keys), function(i) {
    aq_key <- aq_exact_keys[[i]]
    if (is.na(aq_key) || !nzchar(aq_key)) return(NA_character_)

    exact <- which(bracket_keys == aq_key)
    if (length(exact) == 1L) return(bracket_keys[[exact]])

    prefix <- which(
      startsWith(aq_key, paste0(bracket_keys, " ")) |
        startsWith(bracket_keys, paste0(aq_key, " "))
    )
    if (length(prefix) == 1L) return(bracket_keys[[prefix]])

    # Retain the existing longest-prefix resolver as a final fallback for
    # school-name variants that include additional source-specific wording.
    resolved <- resolve_team_keys(
      aq_labels$automatic_qualifier[[i]], bracket_keys
    )
    if (!is.na(resolved) && resolved %in% bracket_keys) resolved else NA_character_
  }, character(1))

  unmatched_aqs <- aq_labels |>
    filter(is.na(team_key) | !team_key %in% labels$team_key)
  if (nrow(unmatched_aqs) || anyDuplicated(aq_labels$team_key)) {
    stop(
      "Historical AQ labels do not cleanly match the NCAA bracket field for ",
      yr, ". Unmatched AQ names: ",
      paste(unmatched_aqs$automatic_qualifier, collapse = " | "),
      ". NCAA bracket names: ",
      paste(labels$label_team, collapse = " | "),
      ". Check the cached automatic-qualifier source and team-name crosswalk."
    )
  }

  labels <- labels |>
    mutate(
      bid_type = if_else(
        team_key %in% aq_labels$team_key, "Automatic", "At-Large"
      )
    )
  expected_aqs <- if (as.integer(yr) %in% c(2021L, 2025L, 2026L)) 31L else 32L
  expected_at_large <- expected_tournament_teams - expected_aqs
  if (sum(labels$bid_type == "Automatic") != expected_aqs ||
      sum(labels$bid_type == "At-Large") != expected_at_large) {
    stop("Historical bid-type labels failed validation for ", yr, ".")
  }

  if (anyNA(net$team_key) || anyNA(labels$team_key) ||
      anyDuplicated(net$team_key) || anyDuplicated(labels$team_key)) {
    unresolved <- bind_rows(
      tibble(source = "Torvik Team Sheets", source_team = net$Team,
             team_key = net$team_key) |> filter(is.na(team_key)),
      tibble(source = "NCAA", source_team = labels$label_team,
             team_key = labels$team_key) |> filter(is.na(team_key)),
      net |> count(team_key, name = "n") |> filter(!is.na(team_key), n > 1) |>
        left_join(net |> select(Team, team_key), by = "team_key") |>
        transmute(source = "Torvik_DUPLICATE", source_team = Team, team_key),
      labels |> count(team_key, name = "n") |> filter(!is.na(team_key), n > 1) |>
        left_join(labels |> select(label_team, team_key), by = "team_key") |>
        transmute(source = "NCAA_DUPLICATE", source_team = label_team, team_key)
    ) |>
      mutate(tournament_year = yr, .before = 1)
    resolution_failures[[as.character(yr)]] <- unresolved
    message("Torvik/NCAA team-name resolution issues found for ", yr, ":")
    print(unresolved, n = Inf)
    next
  }

  # Crosswalk now contains only the Torvik school and NCAA tournament label.
  crosswalk_rows[[as.character(yr)]] <- net |>
    select(tournament_year, net_team = Team, team_key) |>
    left_join(
      labels |> select(team_key, label_team, seed, bid_type),
      by = "team_key"
    )

  merged <- net |>
    select(
      tournament_year, snapshot_date, Team, team_key, NET,
      KPI, SOR, WAB, Resume_Avg, BPI, KP, TRK, Quality_Avg,
      Q1A_wins, Q1A_losses, Q1A_pct,
      Q1_wins, Q1_losses, Q2_wins, Q2_losses,
      Q3_wins, Q3_losses, Q4_wins, Q4_losses
    ) |>
    left_join(
      labels |> select(tournament_year, team_key, seed, selected, bid_type),
      by = c("tournament_year", "team_key")
    ) |>
    mutate(
      selected = if_else(is.na(selected), 0L, as.integer(selected)),
      bid_type = if_else(is.na(bid_type), "Not Selected", as.character(bid_type)),
      # AQ teams are not negative examples for at-large selection. They are
      # removed from that model's training and validation population entirely.
      at_large_selected = case_when(
        bid_type == "Automatic" ~ NA_integer_,
        bid_type == "At-Large" ~ 1L,
        TRUE ~ 0L
      ),
      seed = as.integer(seed),
      Q1_pct = if_else(Q1_wins + Q1_losses > 0,
                       Q1_wins / (Q1_wins + Q1_losses), 0),
      Q2_pct = if_else(Q2_wins + Q2_losses > 0,
                       Q2_wins / (Q2_wins + Q2_losses), 0),
      Q3_pct = if_else(Q3_wins + Q3_losses > 0,
                       Q3_wins / (Q3_wins + Q3_losses), 0),
      Q4_pct = if_else(Q4_wins + Q4_losses > 0,
                       Q4_wins / (Q4_wins + Q4_losses), 0)
    ) |>
    arrange(NET)

  if (nrow(merged) != nrow(net)) {
    stop("Merged row count does not match Torvik Team Sheets for ", yr, ".")
  }
  expected_tournament_teams <- if (as.integer(yr) >= 2027L) 76L else 68L
  if (sum(merged$selected) != expected_tournament_teams ||
      sum(!is.na(merged$seed)) != expected_tournament_teams ||
      anyNA(merged$seed[merged$selected == 1L])) {
    stop(
      "Historical tournament labels failed ", expected_tournament_teams,
      "-team validation for ", yr, "."
    )
  }
  if (any(!is.na(merged$seed[merged$selected == 0L]))) {
    stop("A non-selected team unexpectedly has a seed in ", yr, ".")
  }
  expected_at_large <- expected_tournament_teams - expected_aqs
  if (sum(merged$bid_type == "Automatic") != expected_aqs ||
      sum(merged$bid_type == "At-Large") != expected_at_large ||
      any(!is.na(merged$at_large_selected[merged$bid_type == "Automatic"]))) {
    stop("Historical at-large/AQ label validation failed for ", yr, ".")
  }

  season_file <- file.path(processed_dir, paste0("bracketology_", yr, ".csv"))
  write_csv(merged, season_file, na = "")
  season_data[[as.character(yr)]] <- merged
  message("Validated ", yr, ": ", nrow(merged), " D-I teams; ", expected_tournament_teams, " selected.")
}

if (length(join_failures)) {
  unmatched_all <- bind_rows(join_failures)
  write_csv(unmatched_all,
            file.path(processed_dir, "unmatched_teams.csv"))
  message("")
  message("NET/HOOPR JOIN ISSUES ACROSS ALL HISTORICAL SEASONS")
  print(unmatched_all, n = Inf)
}

if (length(resolution_failures) || length(join_failures)) {
  unresolved_all <- bind_rows(resolution_failures)
  debug_all <- bind_rows(resolution_debug_all)
  canonical_all <- bind_rows(canonical_names_all)

  write_csv(unresolved_all,
            file.path(processed_dir, "unresolved_team_names.csv"))
  write_csv(debug_all,
            file.path(processed_dir, "team_resolution_debug.csv"))
  write_csv(canonical_all,
            file.path(processed_dir, "hoopr_canonical_names.csv"))

  message("")
  message("============================================================")
  message("TEAM-NAME RESOLUTION ISSUES ACROSS ALL HISTORICAL SEASONS")
  message("============================================================")
  print(unresolved_all, n = Inf)
  message("Detailed prefix candidates: ",
          file.path(processed_dir, "team_resolution_debug.csv"))
  message("All hoopR canonical names: ",
          file.path(processed_dir, "hoopr_canonical_names.csv"))
  stop(
    "Historical source-name validation failed. Resolution-failure seasons: ",
    length(resolution_failures), "; NET/hoopR join-failure seasons: ",
    length(join_failures),
    ". All seasons were checked; review consolidated diagnostics."
  )
}

historical <- bind_rows(season_data) |>
  arrange(tournament_year, NET)

message(
  "Combined historical dataset: ", nrow(historical),
  " team-season rows across ", dplyr::n_distinct(historical$tournament_year),
  " tournament seasons."
)

write_csv(historical,
          file.path(processed_dir, "historical_bracketology_new_sources.csv"),
          na = "")
write_csv(bind_rows(crosswalk_rows),
          file.path(processed_dir, "historical_team_crosswalk_new_sources.csv"),
          na = "")

# ---------------------------------------------------------------------------
# 7. Model features and preprocessing
# ---------------------------------------------------------------------------

# Use individual committee-facing metrics; composite averages are excluded.
feature_columns <- c(
  "NET", "KPI", "SOR", "WAB", "BPI", "KP",
  "Q1A_wins", "Q1A_losses", "Q1A_pct",
  "Q1_wins", "Q1_losses", "Q1_pct",
  "Q2_wins", "Q2_losses", "Q2_pct",
  "Q3_wins", "Q3_losses", "Q3_pct",
  "Q4_wins", "Q4_losses", "Q4_pct"
)
seed_feature_columns <- setdiff(
  feature_columns,
  c("Q1A_pct", "Q1_pct", "Q2_pct", "Q3_pct", "Q4_pct")
)

# Convert raw metrics to within-season D-I ranks. Rank 1 is always best.
# Ties receive their average rank; missing values remain missing.

# Convert ratings and composite metrics to within-season D-I ranks.
# Quadrant records remain in their original units:
# wins = actual wins, losses = actual losses, pct = actual win percentage.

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

historical <- rank_model_features(historical, feature_columns)
# WAB was not published in the archived Torvik sheets before 2025. Keep it
# as a predictor: use the neutral within-season midpoint rank when unavailable,
# while preserving the real WAB ordering in seasons where Torvik supplied it.
for (yr in unique(historical$tournament_year)) {
  idx <- which(historical$tournament_year == yr & is.na(historical$WAB))
  if (length(idx)) {
    season_n <- sum(historical$tournament_year == yr)
    historical$WAB[idx] <- (season_n + 1) / 2
  }
}

for (feature in feature_columns) {
  historical[[feature]] <- suppressWarnings(as.numeric(historical[[feature]]))
}
if (anyNA(historical[, feature_columns])) {
  stop("Model feature data contains missing values after source validation.")
}

auc_rank <- function(actual, probability) {
  n_pos <- sum(actual == 1L)
  n_neg <- sum(actual == 0L)
  if (!n_pos || !n_neg) return(NA_real_)
  ranks <- rank(probability, ties.method = "average")
  (sum(ranks[actual == 1L]) - n_pos * (n_pos + 1) / 2) /
    (n_pos * n_neg)
}

fit_scaler <- function(data, features) {
  centers <- vapply(data[, features, drop = FALSE], mean, numeric(1))
  scales <- vapply(data[, features, drop = FALSE], sd, numeric(1))
  scales[!is.finite(scales) | scales == 0] <- 1
  list(features = features, centers = centers, scales = scales)
}

apply_scaler <- function(data, scaler) {
  out <- data
  for (v in scaler$features) {
    out[[v]] <- (out[[v]] - scaler$centers[[v]]) / scaler$scales[[v]]
  }
  out
}

# ---------------------------------------------------------------------------
# 8. Leave-one-season-out validation
# ---------------------------------------------------------------------------

selection_predictions <- list()
selection_metrics <- list()
seed_predictions <- list()
seed_metrics <- list()

years <- sort(unique(historical$tournament_year))

for (held_year in years) {
  message("LOSO validation: holding out ", held_year)

  train <- historical |> filter(tournament_year != held_year)
  test <- historical |> filter(tournament_year == held_year)

  scaler <- fit_scaler(train, feature_columns)
  train_s <- apply_scaler(train, scaler)
  test_s <- apply_scaler(test, scaler)

  # Fit/evaluate only teams that were eligible for an at-large selection.
  # Actual AQs are excluded rather than being mislabeled as at-large wins.
  selection_train <- train_s |> filter(!is.na(at_large_selected))
  selection_test <- test_s |> filter(!is.na(at_large_selected))

  selection_fit <- glm(
    stats::reformulate(feature_columns, response = "at_large_selected"),
    data = selection_train,
    family = binomial()
  )
  if (!isTRUE(selection_fit$converged) ||
      any(!is.finite(coef(selection_fit)))) {
    stop("At-large selection model failed to converge with ", held_year, " held out.")
  }

  p <- as.numeric(predict(
    selection_fit,
    newdata = selection_test[, feature_columns, drop = FALSE],
    type = "response"
  ))
  cls <- as.integer(p >= 0.5)
  actual <- as.integer(selection_test$at_large_selected)
  p_safe <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  historical_al_count <- sum(actual)
  top_n <- order(p, decreasing = TRUE)[seq_len(historical_al_count)]
  top_n_recall <- sum(actual[top_n] == 1L) / historical_al_count

  selection_predictions[[as.character(held_year)]] <- selection_test |>
    transmute(
      tournament_year, Team, at_large_selected,
      predicted_probability = p,
      predicted_class = cls
    )

  selection_metrics[[as.character(held_year)]] <- tibble(
    held_out_year = held_year,
    eligible_non_aq_teams = nrow(selection_test),
    actual_at_large = historical_al_count,
    accuracy = mean(cls == actual),
    sensitivity = sum(cls == 1L & actual == 1L) / sum(actual == 1L),
    specificity = sum(cls == 0L & actual == 0L) / sum(actual == 0L),
    auc = auc_rank(actual, p),
    brier_score = mean((p - actual)^2),
    log_loss = -mean(actual * log(p_safe) + (1 - actual) * log(1 - p_safe)),
    false_positives = sum(cls == 1L & actual == 0L),
    false_negatives = sum(cls == 0L & actual == 1L),
    top_historical_cutoff_recall = top_n_recall
  )

  seed_train <- train_s |> filter(selected == 1L, !is.na(seed))
  seed_test <- test_s |> filter(selected == 1L, !is.na(seed))

  seed_fit <- lm(
    stats::reformulate(seed_feature_columns, response = "seed"),
    data = seed_train
  )
  seed_raw <- as.numeric(predict(seed_fit, newdata = seed_test))
  seed_clamped <- pmin(pmax(seed_raw, 1), 16)

  seed_predictions[[as.character(held_year)]] <- seed_test |>
    transmute(
      tournament_year, Team, actual_seed = seed,
      predicted_seed = seed_raw,
      predicted_seed_clamped = seed_clamped
    )

  seed_actual <- as.numeric(seed_test$seed)

  seed_metrics[[as.character(held_year)]] <- tibble(
    held_out_year = held_year,
    teams = nrow(seed_test),
    mae = mean(abs(seed_actual - seed_raw)),
    rmse = sqrt(mean((seed_actual - seed_raw)^2)),
    clamped_mae = mean(abs(seed_actual - seed_clamped)),
    clamped_rmse = sqrt(mean((seed_actual - seed_clamped)^2)),
    predictions_below_1 = sum(seed_raw < 1),
    predictions_above_16 = sum(seed_raw > 16)
  )
}

selection_predictions_df <- bind_rows(selection_predictions)
selection_metrics_df <- bind_rows(selection_metrics)
seed_predictions_df <- bind_rows(seed_predictions)
seed_metrics_df <- bind_rows(seed_metrics)

write_csv(selection_predictions_df,
          file.path(model_dir, "selection_loso_predictions_new_sources.csv"))
write_csv(selection_metrics_df,
          file.path(model_dir, "selection_loso_metrics_new_sources.csv"))
write_csv(seed_predictions_df,
          file.path(model_dir, "seed_loso_predictions_new_sources.csv"))
write_csv(seed_metrics_df,
          file.path(model_dir, "seed_loso_metrics_new_sources.csv"))

# ---------------------------------------------------------------------------
# 9. Compare baseline models with ridge alternatives (LOSO)
# ---------------------------------------------------------------------------

# Ridge models are evaluated as challengers only. Production models remain
# unchanged until the LOSO comparison demonstrates a consistent improvement.
ridge_lambdas <- c(0.1, 1, 10, 100)

fit_ridge_linear <- function(data, features, response, lambda) {
  x <- cbind(1, as.matrix(data[, features, drop = FALSE]))
  y <- as.numeric(data[[response]])
  penalty <- diag(c(0, rep(lambda, length(features))))
  beta <- solve(crossprod(x) + penalty, crossprod(x, y))
  list(coefficients = as.numeric(beta), features = features)
}

predict_ridge_linear <- function(model, data) {
  x <- cbind(1, as.matrix(data[, model$features, drop = FALSE]))
  as.numeric(x %*% model$coefficients)
}

fit_ridge_logistic <- function(data, features, response, lambda,
                               maxit = 100L, tol = 1e-8) {
  x <- cbind(1, as.matrix(data[, features, drop = FALSE]))
  y <- as.numeric(data[[response]])
  prevalence <- min(max(mean(y), 1e-6), 1 - 1e-6)
  beta <- c(qlogis(prevalence), rep(0, length(features)))
  penalty <- diag(c(0, rep(lambda, length(features))))

  for (iteration in seq_len(maxit)) {
    eta <- as.numeric(x %*% beta)
    probability <- pmin(pmax(plogis(eta), 1e-8), 1 - 1e-8)
    weights <- pmax(probability * (1 - probability), 1e-8)
    gradient <- crossprod(x, y - probability) - penalty %*% beta
    hessian <- crossprod(x, x * weights) + penalty
    step <- tryCatch(
      solve(hessian, gradient),
      error = function(e) rep(NA_real_, length(beta))
    )
    if (any(!is.finite(step))) {
      stop("Ridge logistic regression failed to solve for lambda ", lambda, ".")
    }
    beta <- beta + as.numeric(step)
    if (max(abs(step)) < tol) break
  }

  list(coefficients = beta, features = features)
}

predict_ridge_logistic <- function(model, data) {
  x <- cbind(1, as.matrix(data[, model$features, drop = FALSE]))
  pmin(pmax(plogis(as.numeric(x %*% model$coefficients)), 1e-8), 1 - 1e-8)
}

ridge_selection_results <- list()
ridge_seed_results <- list()

for (held_year in years) {
  train <- historical |> filter(tournament_year != held_year)
  test <- historical |> filter(tournament_year == held_year)
  scaler <- fit_scaler(train, feature_columns)
  train_s <- apply_scaler(train, scaler)
  test_s <- apply_scaler(test, scaler)

  selection_train <- train_s |> filter(!is.na(at_large_selected))
  selection_test <- test_s |> filter(!is.na(at_large_selected))
  selection_actual <- as.integer(selection_test$at_large_selected)
  selection_n <- sum(selection_actual)
  seed_train <- train_s |> filter(selected == 1L, !is.na(seed))
  seed_test <- test_s |> filter(selected == 1L, !is.na(seed))
  seed_actual <- as.numeric(seed_test$seed)

  for (lambda in ridge_lambdas) {
    ridge_selection <- fit_ridge_logistic(
      selection_train, feature_columns, "at_large_selected", lambda
    )
    p <- predict_ridge_logistic(ridge_selection, selection_test)
    p_safe <- pmin(pmax(p, 1e-15), 1 - 1e-15)
    top_n <- order(p, decreasing = TRUE)[seq_len(selection_n)]

    ridge_selection_results[[length(ridge_selection_results) + 1L]] <- tibble(
      held_out_year = held_year,
      lambda = lambda,
      auc = auc_rank(selection_actual, p),
      brier_score = mean((p - selection_actual)^2),
      log_loss = -mean(selection_actual * log(p_safe) +
                         (1 - selection_actual) * log(1 - p_safe)),
      top_historical_cutoff_recall =
        sum(selection_actual[top_n] == 1L) / selection_n
    )

    ridge_seed <- fit_ridge_linear(seed_train, seed_feature_columns,
                                   "seed", lambda)
    seed_prediction <- predict_ridge_linear(ridge_seed, seed_test)
    seed_clamped <- pmin(pmax(seed_prediction, 1), 16)

    ridge_seed_results[[length(ridge_seed_results) + 1L]] <- tibble(
      held_out_year = held_year,
      lambda = lambda,
      mae = mean(abs(seed_actual - seed_prediction)),
      rmse = sqrt(mean((seed_actual - seed_prediction)^2)),
      clamped_mae = mean(abs(seed_actual - seed_clamped)),
      clamped_rmse = sqrt(mean((seed_actual - seed_clamped)^2))
    )
  }
}

ridge_selection_metrics_df <- bind_rows(ridge_selection_results)
ridge_seed_metrics_df <- bind_rows(ridge_seed_results)

write_csv(ridge_selection_metrics_df,
          file.path(model_dir, "selection_ridge_loso_metrics_new_sources.csv"))
write_csv(ridge_seed_metrics_df,
          file.path(model_dir, "seed_ridge_loso_metrics_new_sources.csv"))

ridge_selection_summary <- ridge_selection_metrics_df |>
  group_by(lambda) |>
  summarise(
    mean_auc = mean(auc, na.rm = TRUE),
    mean_brier_score = mean(brier_score, na.rm = TRUE),
    mean_log_loss = mean(log_loss, na.rm = TRUE),
    mean_top_historical_cutoff_recall =
      mean(top_historical_cutoff_recall, na.rm = TRUE),
    .groups = "drop"
  )
ridge_seed_summary <- ridge_seed_metrics_df |>
  group_by(lambda) |>
  summarise(
    mean_mae = mean(mae, na.rm = TRUE),
    mean_rmse = mean(rmse, na.rm = TRUE),
    mean_clamped_mae = mean(clamped_mae, na.rm = TRUE),
    mean_clamped_rmse = mean(clamped_rmse, na.rm = TRUE),
    .groups = "drop"
  )

write_csv(ridge_selection_summary,
          file.path(model_dir, "selection_ridge_loso_summary_new_sources.csv"))
write_csv(ridge_seed_summary,
          file.path(model_dir, "seed_ridge_loso_summary_new_sources.csv"))


# ---------------------------------------------------------------------------
# 9A. Pairwise tournament ranking challenger
# ---------------------------------------------------------------------------
# Each comparison is formed only between teams from the SAME tournament season.
# The better-seeded team is the positive example; the reverse comparison is
# also included as the negative example. Same-seed pairs are excluded because
# the bracket labels do not identify an ordering within a seed line.
build_pairwise_training_data <- function(data, features) {
  rows <- split(data, data$tournament_year)
  x_parts <- list()
  y_parts <- list()
  for (season_data in rows) {
    season_data <- season_data |>
      filter(selected == 1L, !is.na(seed)) |>
      arrange(seed, Team)
    if (nrow(season_data) < 2L) next
    pair_idx <- utils::combn(seq_len(nrow(season_data)), 2L)
    different_seed <- season_data$seed[pair_idx[1, ]] !=
      season_data$seed[pair_idx[2, ]]
    pair_idx <- pair_idx[, different_seed, drop = FALSE]
    if (!ncol(pair_idx)) next
    better <- ifelse(
      season_data$seed[pair_idx[1, ]] < season_data$seed[pair_idx[2, ]],
      pair_idx[1, ], pair_idx[2, ]
    )
    worse <- ifelse(better == pair_idx[1, ], pair_idx[2, ], pair_idx[1, ])
    season_x <- as.matrix(season_data[, features, drop = FALSE])
    delta <- season_x[better, , drop = FALSE] -
      season_x[worse, , drop = FALSE]
    x_parts[[length(x_parts) + 1L]] <- rbind(delta, -delta)
    y_parts[[length(y_parts) + 1L]] <- c(
      rep(1, nrow(delta)), rep(0, nrow(delta))
    )
  }
  if (!length(x_parts)) stop("No valid within-season seed comparisons were created.")
  list(x = do.call(rbind, x_parts), y = unlist(y_parts))
}

fit_pairwise_rank_model <- function(data, features, lambda,
                                    maxit = 150L, tol = 1e-8) {
  pairs <- build_pairwise_training_data(data, features)
  x <- pairs$x
  y <- as.numeric(pairs$y)
  penalty <- diag(lambda, ncol(x))
  beta <- rep(0, ncol(x))
  converged <- FALSE
  for (iteration in seq_len(maxit)) {
    probability <- pmin(pmax(plogis(as.numeric(x %*% beta)),
                             1e-8), 1 - 1e-8)
    weights <- pmax(probability * (1 - probability), 1e-8)
    gradient <- as.numeric(crossprod(x, y - probability)) -
      as.numeric(penalty %*% beta)
    hessian <- crossprod(x, x * weights) + penalty
    step <- tryCatch(
      solve(hessian, gradient),
      error = function(e) rep(NA_real_, length(beta))
    )
    if (any(!is.finite(step))) {
      stop("Pairwise ranking model failed to solve for lambda ", lambda, ".")
    }
    beta <- beta + as.numeric(step)
    if (max(abs(step)) < tol) {
      converged <- TRUE
      break
    }
  }
  if (!converged) {
    warning("Pairwise ranking model reached max iterations for lambda ", lambda, ".")
  }
  list(
    coefficients = as.numeric(beta),
    features = features,
    lambda = lambda,
    type = "pairwise_logistic_rank",
    training_pairs = length(y) / 2L
  )
}

predict_pairwise_rank_model <- function(model, data) {
  x <- as.matrix(data[, model$features, drop = FALSE])
  as.numeric(x %*% model$coefficients)
}

pairwise_lambdas <- c(0.01, 0.1, 1, 10, 100)
pairwise_rank_results <- list()
pairwise_rank_predictions <- list()

for (held_year in years) {
  train_raw <- historical |> filter(tournament_year != held_year)
  test_raw <- historical |> filter(tournament_year == held_year)
  scaler <- fit_scaler(train_raw, feature_columns)
  train_s <- apply_scaler(train_raw, scaler)
  test_s <- apply_scaler(test_raw, scaler)
  rank_train <- train_s |> filter(selected == 1L, !is.na(seed))
  rank_test <- test_s |> filter(selected == 1L, !is.na(seed))
  actual_seed <- as.numeric(rank_test$seed)

  pair_idx <- utils::combn(seq_len(nrow(rank_test)), 2L)
  valid_pairs <- actual_seed[pair_idx[1, ]] != actual_seed[pair_idx[2, ]]
  pair_idx <- pair_idx[, valid_pairs, drop = FALSE]

  for (lambda in pairwise_lambdas) {
    rank_model <- fit_pairwise_rank_model(
      rank_train, seed_feature_columns, lambda
    )
    score <- predict_pairwise_rank_model(rank_model, rank_test)
    predicted_rank <- rank(-score, ties.method = "first")
    predicted_seed <- pmin(16L, pmax(1L, ceiling(predicted_rank / 4L)))
    better_is_first <- actual_seed[pair_idx[1, ]] <
      actual_seed[pair_idx[2, ]]
    predicted_first <- score[pair_idx[1, ]] > score[pair_idx[2, ]]
    pair_accuracy <- mean(predicted_first == better_is_first)
    top16 <- order(score, decreasing = TRUE)[seq_len(min(16L, length(score)))]
    actual_top16 <- which(actual_seed <= 4L)

    pairwise_rank_results[[length(pairwise_rank_results) + 1L]] <- tibble(
      held_out_year = held_year,
      lambda = lambda,
      teams = nrow(rank_test),
      pairwise_accuracy = pair_accuracy,
      seed_mae = mean(abs(actual_seed - predicted_seed)),
      seed_rmse = sqrt(mean((actual_seed - predicted_seed)^2)),
      top_four_seed_recall = sum(top16 %in% actual_top16) / length(actual_top16),
      actual_no1_rank_position = predicted_rank[which.min(actual_seed)],
      top_seed_accuracy = as.integer(which.max(score) %in% which(actual_seed == 1L)),
      spearman_rank_correlation = suppressWarnings(
        cor(predicted_rank, actual_seed, method = "spearman")
      )
    )
    if (lambda == pairwise_lambdas[[1]]) {
      pairwise_rank_predictions[[as.character(held_year)]] <- tibble(
        tournament_year = held_year,
        Team = rank_test$Team,
        actual_seed = actual_seed,
        predicted_rank = predicted_rank,
        predicted_seed = predicted_seed,
        ranking_score = score
      )
    }
  }
}

pairwise_rank_metrics_df <- bind_rows(pairwise_rank_results)
pairwise_rank_summary <- pairwise_rank_metrics_df |>
  group_by(lambda) |>
  summarise(
    mean_pairwise_accuracy = mean(pairwise_accuracy, na.rm = TRUE),
    mean_seed_mae = mean(seed_mae, na.rm = TRUE),
    mean_seed_rmse = mean(seed_rmse, na.rm = TRUE),
    mean_top_four_seed_recall = mean(top_four_seed_recall, na.rm = TRUE),
    mean_actual_no1_rank_position = mean(actual_no1_rank_position, na.rm = TRUE),
    no1_seed_accuracy = mean(top_seed_accuracy, na.rm = TRUE),
    mean_spearman_rank_correlation =
      mean(spearman_rank_correlation, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(mean_pairwise_accuracy), mean_seed_mae, lambda)
selected_pairwise_lambda <- pairwise_rank_summary$lambda[[1]]

write_csv(pairwise_rank_metrics_df,
          file.path(model_dir, "seed_pairwise_loso_metrics_new_sources.csv"))
write_csv(pairwise_rank_summary,
          file.path(model_dir, "seed_pairwise_loso_summary_new_sources.csv"))
write_csv(bind_rows(pairwise_rank_predictions),
          file.path(model_dir, "seed_pairwise_loso_predictions_new_sources.csv"))


# ---------------------------------------------------------------------------
# 10. Fit final production models on all historical seasons
# ---------------------------------------------------------------------------

final_scaler <- fit_scaler(historical, feature_columns)
historical_scaled <- apply_scaler(historical, final_scaler)

final_seed_training <- historical_scaled |>
  filter(selected == 1L, !is.na(seed))

final_seed_model <- fit_pairwise_rank_model(
  final_seed_training, seed_feature_columns, lambda = selected_pairwise_lambda
)

models <- list(
  seed_model = final_seed_model,
  seed_model_type = "pairwise_logistic_rank",
  seed_lambda = selected_pairwise_lambda,
  feature_columns = feature_columns,
  seed_feature_columns = seed_feature_columns,
  scaler = final_scaler,
  historical_years = years,
  seed_training_rows = nrow(final_seed_training),
  seed_training_pairs = final_seed_model$training_pairs,
  pairwise_rank_loso = pairwise_rank_summary,
  q1a_included = TRUE,
  source_version = "Pairwise-only selection and seeding; PEARatings/Torvik metrics"
)

saveRDS(models, file.path(model_dir, "bracketology_models_new_sources.rds"))

# Export the fitted pairwise coefficients and training scaler in readable form.
seed_coefficient_export <- tibble(
  feature = final_seed_model$features,
  coefficient_per_sd = final_seed_model$coefficients,
  scaler_center = unname(final_scaler$centers[final_seed_model$features]),
  scaler_scale = unname(final_scaler$scales[final_seed_model$features])
) |>
  mutate(
    coefficient_direction = if_else(coefficient_per_sd > 0, "Higher feature value improves rank score",
                             if_else(coefficient_per_sd < 0, "Higher feature value lowers rank score",
                                     "No fitted effect")),
    coefficient_abs = abs(coefficient_per_sd)
  ) |>
  arrange(desc(coefficient_abs))
readr::write_csv(
  seed_coefficient_export,
  file.path(model_dir, "seed_pairwise_coefficients_new_sources.csv")
)
readr::write_csv(
  tibble(
    feature = final_scaler$features,
    center = as.numeric(final_scaler$centers),
    scale = as.numeric(final_scaler$scales)
  ),
  file.path(model_dir, "seed_pairwise_scaler_new_sources.csv")
)

meta <- list(
  trained_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  historical_years = years,
  predictors = feature_columns,
  seed_predictors = seed_feature_columns,
  q1a_included = TRUE,
  selection_model = "Not used; the pairwise seeding model is the sole production model for both selection and seeding.",
  seed_model = paste(
    "Pairwise logistic ranking model trained on within-season selected-team comparisons;",
    "same-seed pairs excluded; both comparison directions included;",
    "lambda selected by leave-one-season-out pairwise accuracy, then seed MAE"
  ),
  selection_source = "PEARatings Selection Sunday Team Sheets",
  game_data_source = "Not used; predictors are sourced from PEARatings Team Sheets",
  label_source = "NCAA bracket API for tournament field/seeds; archived manual conference-champion AQ lists for bid type",
  aq_label_source = "Manual current_aq_overrides.csv for the newly completed season; previously archived aq_champions_YEAR.csv files for prior seasons",
  selection_metrics = selection_metrics_df,
  seed_metrics = seed_metrics_df,
  ridge_lambdas = ridge_lambdas,
  ridge_selection_metrics = ridge_selection_summary,
  ridge_seed_metrics = ridge_seed_summary,
  production_model = paste0("pairwise_logistic_rank_lambda_", selected_pairwise_lambda),
  pairwise_rank_metrics = pairwise_rank_summary
)
jsonlite::write_json(
  meta, file.path(model_dir, "model_meta_new_sources.json"),
  auto_unbox = TRUE, pretty = TRUE, dataframe = "rows"
)

message("")
message("============================================================")
message("TORVIK HISTORICAL BRACKETOLOGY COMPLETE")
message("Historical dataset: ", file.path(processed_dir, "historical_bracketology_new_sources.csv"))
message("Selection LOSO metrics:")
print(selection_metrics_df)
message("Seeding LOSO metrics (baseline linear model):")
print(seed_metrics_df)
message("Ridge selection LOSO comparison:")
print(ridge_selection_summary)
message("Ridge seed LOSO comparison:")
print(ridge_seed_summary)
message("Pairwise ranking LOSO comparison:")
print(pairwise_rank_summary)
message("Production model: pairwise logistic ranking (lambda ", selected_pairwise_lambda, ") controls both at-large selection and seeding.")
message("No separate at-large selection model is deployed.")
message("Models saved: ", file.path(model_dir, "bracketology_models_new_sources.rds"))
message("Individual rating metrics, WAB, and quadrant records are model predictors; Resume_Avg and Quality_Avg are excluded.")
message("The pairwise model scores all teams for both selection and seeding.")
message("============================================================")
