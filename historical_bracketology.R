# Historical NCAA bracketology: Selection Sunday source rebuild + model training.
#
# Predictors are sourced independently from the previous Team Sheets model:
#   - NET + Q1/Q2/Q3/Q4 records: Bracketologists Selection Sunday pages
#   - Adj OE, Adj DE, Barthag, WAB: Bart Torvik daily Parquet archive
# Labels:
#   - Actual selected teams and seeds: NCAA bracket API
#
# Historical seasons are selected automatically from the Selection Sunday
# calendar below. 2020 is excluded because no tournament was played.
# Q1A is intentionally excluded from the first selection and seeding models.
#
# Raw downloads are cached before parsing. Reruns reuse existing raw files.

options(stringsAsFactors = FALSE)

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite",
              "httr2", "rvest", "arrow", "pdftools")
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
torvik_raw_dir <- file.path(raw_dir, "torvik_daily")
net_raw_dir <- file.path(raw_dir, "net")
processed_dir <- file.path(historical_dir, "processed")
model_dir <- file.path(root_dir, "model")

for (path in c(raw_dir, torvik_raw_dir, net_raw_dir,
               processed_dir, model_dir)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

# ---------------------------------------------------------------------------
# SELECTION SUNDAY CALENDAR — EASY MANUAL FALLBACK / OVERRIDES
# ---------------------------------------------------------------------------
# Normally the workflow discovers the date from the NCAA's official annual
# Division I Championships Automatic Qualification memo. If that source is
# unavailable or its format changes, add/update the year below and rerun.
#
# Only edit this table when automatic discovery fails. Keep one row per year.
# Example: 2028L, "2028-03-12"
selection_calendar_overrides <- tibble(
  tournament_year = c(2019L, 2021L, 2022L, 2023L, 2024L, 2025L, 2026L, 2027L),
  selection_date = as.Date(c(
    "2019-03-17", "2021-03-14", "2022-03-13",
    "2023-03-12", "2024-03-17", "2025-03-16", "2026-03-15",
    "2027-03-14"
  ))
)

selection_calendar_cache_dir <- file.path(raw_dir, "selection_calendar")
dir.create(selection_calendar_cache_dir, recursive = TRUE, showWarnings = FALSE)

# The NCAA memo uses the academic-year label immediately preceding the
# tournament year (e.g. 2027-28 for the 2028 tournament).
discover_selection_date <- function(tournament_year) {
  tournament_year <- as.integer(tournament_year)
  academic_year <- paste0(tournament_year - 1L, "-", substr(tournament_year, 3L, 4L))
  pdf_url <- paste0(
    "https://ncaaorg.s3.amazonaws.com/championships/resources/d1/",
    academic_year, "D1Champ_AQMemo.pdf"
  )
  pdf_file <- file.path(
    selection_calendar_cache_dir,
    paste0("ncaa_AQ_memo_", tournament_year, ".pdf")
  )

  tryCatch({
    if (!file.exists(pdf_file) || file.info(pdf_file)$size < 10000L) {
      message("Discovering Selection Sunday for ", tournament_year,
              " from the official NCAA calendar...")
      download_cached(pdf_url, pdf_file, min_bytes = 10000L)
    } else {
      message("Using cached NCAA calendar memo: ", pdf_file)
    }

    memo_text <- paste(pdftools::pdf_text(pdf_file), collapse = " ")
    memo_text <- stringr::str_squish(memo_text)
    date_match <- stringr::str_match(
      memo_text,
      regex("Men.?s Basketball\\s+([A-Z][a-z]+\\.?\\s+\\d{1,2},\\s+\\d{4})",
            ignore_case = TRUE)
    )

    if (is.na(date_match[1, 2])) {
      stop("Could not find the Men's Basketball selection date in the NCAA memo.")
    }

    selection_date <- as.Date(date_match[1, 2], format = "%B %d, %Y")
    if (is.na(selection_date)) {
      selection_date <- as.Date(date_match[1, 2], format = "%b. %d, %Y")
    }
    if (is.na(selection_date) ||
        as.integer(format(selection_date, "%Y")) != tournament_year ||
        weekdays(selection_date) != "Sunday" ||
        as.integer(format(selection_date, "%m")) != 3L) {
      stop("NCAA memo returned an invalid Selection Sunday date: ",
           date_match[1, 2])
    }

    selection_date
  }, error = function(e) {
    message("Automatic Selection Sunday lookup failed for ", tournament_year,
            ": ", conditionMessage(e))
    as.Date(NA)
  })
}

current_year_et <- as.integer(format(
  as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d")), "%Y"
))

# Discover dates for the current and next tournament years. A future date is
# retained in the calendar but only processed after Selection Sunday passes.
years_to_check <- seq.int(2019L, current_year_et + 1L)
auto_rows <- lapply(years_to_check, function(yr) {
  if (yr %in% selection_calendar_overrides$tournament_year) return(NULL)
  discovered <- discover_selection_date(yr)
  if (is.na(discovered)) return(NULL)
  tibble(tournament_year = yr, selection_date = discovered)
}) |>
  bind_rows()

selection_calendar <- bind_rows(
  selection_calendar_overrides,
  auto_rows
) |>
  arrange(tournament_year) |>
  distinct(tournament_year, .keep_all = TRUE)

# Save the resolved calendar for easy inspection and recovery.
write_csv(
  selection_calendar,
  file.path(selection_calendar_cache_dir, "selection_sunday_dates.csv")
)

today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
selection_dates <- selection_calendar |>
  filter(selection_date <= today_et) |>
  arrange(tournament_year)

if (!nrow(selection_dates)) {
  stop(
    "No completed tournament seasons are available. If NCAA date discovery ",
    "failed, add the date to selection_calendar_overrides near the top of ",
    "historical_bracketology.R and rerun."
  )
}

# Fail loudly if the upcoming/current year could not be discovered and has no
# manual fallback. This avoids silently training without a newly completed year.
latest_expected_year <- if (today_et >= as.Date(paste0(current_year_et, "-03-01"))) {
  current_year_et
} else {
  current_year_et - 1L
}
if (latest_expected_year >= 2027L &&
    !latest_expected_year %in% selection_calendar$tournament_year &&
    today_et > as.Date(paste0(latest_expected_year, "-03-01"))) {
  stop(
    "Could not determine Selection Sunday for ", latest_expected_year,
    ". Add one row to selection_calendar_overrides near the top of ",
    "historical_bracketology.R (date format YYYY-MM-DD), then rerun."
  )
}

message("Resolved Selection Sunday calendar:")
print(selection_calendar, n = Inf)
message(
  "Historical tournament seasons to process: ",
  paste(selection_dates$tournament_year, collapse = ", ")
)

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

# ---------------------------------------------------------------------------
# 4. Bracketologists NET + quadrant records
# ---------------------------------------------------------------------------

get_net_snapshot <- function(year, selection_date) {
  date_text <- format(as.Date(selection_date), "%Y-%m-%d")
  raw_file <- file.path(net_raw_dir, paste0("bracketologists_", date_text, ".html"))
  url <- paste0("https://bracketologists.com/date/", date_text)
  download_cached(url, raw_file, min_bytes = 1000L)

  page <- rvest::read_html(raw_file)
  rows <- rvest::html_elements(page, ".teamBarSmall")
  if (length(rows) < 300L) {
    stop("Only ", length(rows), " team rows parsed from Bracketologists ",
         date_text, ". Cached HTML: ", raw_file)
  }

  parsed <- lapply(rows, function(row) {
    get_text <- function(selector) {
      node <- rvest::html_element(row, selector)
      if (inherits(node, "xml_missing")) return(NA_character_)
      rvest::html_text2(node)
    }
    records <- rvest::html_elements(row, ".teamRecordSmall") |>
      rvest::html_text2()
    if (length(records) != 6L) {
      stop("Unexpected quadrant-record layout on Bracketologists ", date_text)
    }
    tibble(
      tournament_year = as.integer(year),
      snapshot_date = as.Date(selection_date),
      NET = suppressWarnings(as.numeric(get_text(".teamRankSmall"))),
      Team = get_text(".teamNameSmall"),
      Overall_Record = records[[1]],
      Q1_Record = records[[2]],
      Q2_Record = records[[3]],
      Q3_Record = records[[4]],
      Q4_Record = records[[5]],
      Non_D1_Record = records[[6]]
    )
  })

  out <- bind_rows(parsed) |>
    mutate(team_key = team_key(Team))

  if (anyNA(out$NET) || anyNA(out$team_key) ||
      anyDuplicated(out$team_key)) {
    stop("NET page has missing NET/team keys or duplicate teams for ", year,
         ". Cached HTML: ", raw_file)
  }

  for (q in c("Q1", "Q2", "Q3", "Q4")) {
    rec <- parse_record(out[[paste0(q, "_Record")]])
    out[[paste0(q, "_wins")]] <- rec$wins
    out[[paste0(q, "_losses")]] <- rec$losses
  }

  quadrant_cols <- unlist(lapply(
    c("Q1", "Q2", "Q3", "Q4"),
    function(q) c(paste0(q, "_wins"), paste0(q, "_losses"))
  ))
  if (anyNA(out[, quadrant_cols])) {
    stop("Could not parse one or more quadrant records for ", year,
         ". Cached HTML: ", raw_file)
  }

  out
}

# ---------------------------------------------------------------------------
# 5. Torvik Selection Sunday metrics
# ---------------------------------------------------------------------------

get_torvik_snapshot <- function(year, selection_date) {
  raw_file <- file.path(torvik_raw_dir, paste0("torvik_daily_", year, ".parquet"))
  url <- paste0(
    "https://basketball-data.billmill.org/ncaam/",
    "torvik/torvik_ratings_daily/season=", year, "/data.parquet"
  )
  download_cached(url, raw_file, min_bytes = 1000L)

  dat <- as.data.frame(arrow::read_parquet(raw_file))
  names(dat) <- tolower(names(dat))

  required <- c("date", "team", "adj_oe", "adj_de", "barthag", "wab")
  missing_cols <- setdiff(required, names(dat))
  if (length(missing_cols)) {
    stop("Torvik Parquet ", year, " is missing required columns: ",
         paste(missing_cols, collapse = ", "), ". Raw file: ", raw_file)
  }

  dat <- dat |>
    mutate(snapshot_date = as.Date(date)) |>
    filter(snapshot_date == as.Date(selection_date)) |>
    transmute(
      tournament_year = as.integer(year),
      snapshot_date,
      torvik_team = as.character(team),
      team_key = team_key(torvik_team),
      adj_oe = as.numeric(adj_oe),
      adj_de = as.numeric(adj_de),
      barthag = as.numeric(barthag),
      wab = as.numeric(wab)
    )

  if (nrow(dat) < 300L || anyDuplicated(dat$team_key) ||
      anyNA(dat$team_key) ||
      anyNA(dat[, c("adj_oe", "adj_de", "barthag", "wab")])) {
    stop("Torvik Selection Sunday snapshot failed validation for ", year,
         ". Rows: ", nrow(dat), ". Raw file: ", raw_file)
  }

  dat
}


# Resolve school-plus-mascot names against the actual Torvik school-name list.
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

  net <- get_net_snapshot(yr, sel_date)
  torvik <- get_torvik_snapshot(yr, sel_date)
  labels <- get_ncaa_labels(yr)
  canonical_names_all[[as.character(yr)]] <- torvik |>
    transmute(tournament_year = yr, torvik_team, torvik_key = team_key)

  # Bracketologists and NCAA labels include mascots in some years, while
  # Torvik generally uses school names only. Resolve both against Torvik's
  # actual team list before attempting joins.
  canonical_keys <- unique(torvik$team_key)
  net$team_key <- resolve_team_keys(net$Team, canonical_keys)
  labels$team_key <- resolve_team_keys(labels$label_team, canonical_keys)

  if (anyNA(net$team_key) || anyNA(labels$team_key) ||
      anyDuplicated(net$team_key) || anyDuplicated(labels$team_key)) {
    unresolved <- bind_rows(
      tibble(source = "Bracketologists", source_team = net$Team,
             team_key = net$team_key) |> filter(is.na(team_key)),
      tibble(source = "NCAA", source_team = labels$label_team,
             team_key = labels$team_key) |> filter(is.na(team_key)),
      net |> count(team_key, name = "n") |> filter(!is.na(team_key), n > 1) |>
        left_join(net |> select(Team, team_key), by = "team_key") |>
        transmute(source = "Bracketologists_DUPLICATE", source_team = Team, team_key),
      labels |> count(team_key, name = "n") |> filter(!is.na(team_key), n > 1) |>
        left_join(labels |> select(label_team, team_key), by = "team_key") |>
        transmute(source = "NCAA_DUPLICATE", source_team = label_team, team_key)
    ) |>
      mutate(tournament_year = yr, .before = 1)
    resolution_failures[[as.character(yr)]] <- unresolved

    # Accumulate diagnostics and continue so every historical season is checked.
    problem_names <- unresolved |>
      filter(source %in% c("Bracketologists", "NCAA",
                           "Bracketologists_DUPLICATE", "NCAA_DUPLICATE")) |>
      distinct(source, source_team, team_key)

    debug_rows <- lapply(seq_len(nrow(problem_names)), function(j) {
      nm <- problem_names$source_team[[j]]
      cleaned <- tolower(as.character(nm))
      cleaned <- gsub("&", " and ", cleaned, fixed = TRUE)
      cleaned <- gsub("[’']", "", cleaned)
      cleaned <- gsub("[^a-z0-9]+", " ", cleaned)
      tokens <- strsplit(trimws(gsub("\\s+", " ", cleaned)), " ", fixed = TRUE)[[1]]
      candidates <- vapply(seq_along(tokens), function(n) {
        team_key(paste(tokens[seq_len(n)], collapse = " "))
      }, character(1))
      tibble(
        tournament_year = yr,
        source = problem_names$source[[j]],
        source_team = nm,
        candidate_prefix_keys = paste(unique(candidates), collapse = " | ")
      )
    }) |>
      bind_rows()

    resolution_debug_all[[as.character(yr)]] <- debug_rows
    message("Team-name resolution issues found for ", yr, ":")
    print(debug_rows)
    next
  }

  # Require exact agreement between the two D-I predictor sources.
  net_only <- anti_join(net, torvik, by = "team_key") |>
    transmute(tournament_year = yr, source = "Bracketologists",
              source_team = Team, team_key)
  torvik_only <- anti_join(torvik, net, by = "team_key") |>
    transmute(tournament_year = yr, source = "Torvik",
              source_team = torvik_team, team_key)
  unmatched <- bind_rows(net_only, torvik_only)

  if (nrow(unmatched)) {
    unmatched_rows[[as.character(yr)]] <- unmatched
    join_failures[[as.character(yr)]] <- unmatched
    message("NET/Torvik join issues found for ", yr, ":")
    print(unmatched, n = Inf)
    next
  }

  # Team crosswalk records exact source spellings after normalized matching.
  crosswalk_rows[[as.character(yr)]] <- net |>
    select(tournament_year, net_team = Team, team_key) |>
    left_join(torvik |> select(team_key, torvik_team), by = "team_key") |>
    left_join(labels |> select(team_key, label_team, seed), by = "team_key")

  merged <- net |>
    select(
      tournament_year, snapshot_date, Team, team_key, NET,
      Q1_wins, Q1_losses, Q2_wins, Q2_losses,
      Q3_wins, Q3_losses, Q4_wins, Q4_losses
    ) |>
    inner_join(
      torvik |> select(
        tournament_year, team_key, adj_oe, adj_de, barthag, wab
      ),
      by = c("tournament_year", "team_key")
    ) |>
    left_join(
      labels |> select(tournament_year, team_key, seed, selected),
      by = c("tournament_year", "team_key")
    ) |>
    mutate(
      selected = if_else(is.na(selected), 0L, as.integer(selected)),
      seed = as.integer(seed),
      Q1_pct = if_else(Q1_wins + Q1_losses > 0,
                       Q1_wins / (Q1_wins + Q1_losses), NA_real_),
      Q2_pct = if_else(Q2_wins + Q2_losses > 0,
                       Q2_wins / (Q2_wins + Q2_losses), NA_real_),
      Q3_pct = if_else(Q3_wins + Q3_losses > 0,
                       Q3_wins / (Q3_wins + Q3_losses), NA_real_),
      Q4_pct = if_else(Q4_wins + Q4_losses > 0,
                       Q4_wins / (Q4_wins + Q4_losses), NA_real_)
    ) |>
    arrange(NET)

  if (nrow(merged) != nrow(net) || nrow(merged) != nrow(torvik)) {
    stop("Merged row count does not match both predictor sources for ", yr, ".")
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

  season_file <- file.path(processed_dir, paste0("bracketology_", yr, ".csv"))
  write_csv(merged, season_file, na = "")
  season_data[[as.character(yr)]] <- merged
  message("Validated ", yr, ": ", nrow(merged), " D-I teams; 68 selected.")
}

if (length(join_failures)) {
  unmatched_all <- bind_rows(join_failures)
  write_csv(unmatched_all,
            file.path(processed_dir, "unmatched_teams.csv"))
  message("")
  message("NET/TORVIK JOIN ISSUES ACROSS ALL HISTORICAL SEASONS")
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
            file.path(processed_dir, "torvik_canonical_names.csv"))

  message("")
  message("============================================================")
  message("TEAM-NAME RESOLUTION ISSUES ACROSS ALL HISTORICAL SEASONS")
  message("============================================================")
  print(unresolved_all, n = Inf)
  message("Detailed prefix candidates: ",
          file.path(processed_dir, "team_resolution_debug.csv"))
  message("All Torvik canonical names: ",
          file.path(processed_dir, "torvik_canonical_names.csv"))
  stop(
    "Historical source-name validation failed. Resolution-failure seasons: ",
    length(resolution_failures), "; NET/Torvik join-failure seasons: ",
    length(join_failures),
    ". All seasons were checked; review consolidated diagnostics."
  )
}

historical <- bind_rows(season_data) |>
  arrange(tournament_year, NET)

if (nrow(historical) != sum(c(353L, 347L, 358L, 363L, 362L, 364L, 365L))) {
  warning("Combined historical row count differs from the previously validated source counts.")
}

write_csv(historical,
          file.path(processed_dir, "historical_bracketology_new_sources.csv"),
          na = "")
write_csv(bind_rows(crosswalk_rows),
          file.path(processed_dir, "historical_team_crosswalk_new_sources.csv"),
          na = "")

# ---------------------------------------------------------------------------
# 7. Model features and preprocessing
# ---------------------------------------------------------------------------

feature_columns <- c(
  "NET", "adj_oe", "adj_de", "barthag", "wab",
  "Q1_wins", "Q1_losses", "Q1_pct",
  "Q2_wins", "Q2_losses", "Q2_pct",
  "Q3_wins", "Q3_losses", "Q3_pct",
  "Q4_wins", "Q4_losses", "Q4_pct"
)
seed_feature_columns <- feature_columns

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

  selection_fit <- glm(
    stats::reformulate(feature_columns, response = "selected"),
    data = train_s,
    family = binomial()
  )
  if (!isTRUE(selection_fit$converged) ||
      any(!is.finite(coef(selection_fit)))) {
    stop("Selection model failed to converge with ", held_year, " held out.")
  }

  p <- as.numeric(predict(selection_fit, newdata = test_s, type = "response"))
  cls <- as.integer(p >= 0.5)
  actual <- as.integer(test_s$selected)
  p_safe <- pmin(pmax(p, 1e-15), 1 - 1e-15)

  selection_predictions[[as.character(held_year)]] <- test |>
    transmute(
      tournament_year, Team, selected,
      predicted_probability = p,
      predicted_class = cls
    )

  selection_metrics[[as.character(held_year)]] <- tibble(
    held_out_year = held_year,
    teams = nrow(test_s),
    selected = sum(actual),
    accuracy = mean(cls == actual),
    sensitivity = sum(cls == 1L & actual == 1L) / sum(actual == 1L),
    specificity = sum(cls == 0L & actual == 0L) / sum(actual == 0L),
    auc = auc_rank(actual, p),
    brier_score = mean((p - actual)^2),
    log_loss = -mean(actual * log(p_safe) + (1 - actual) * log(1 - p_safe)),
    false_positives = sum(cls == 1L & actual == 0L),
    false_negatives = sum(cls == 0L & actual == 1L)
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
# 9. Fit final production models on all historical seasons
# ---------------------------------------------------------------------------

final_scaler <- fit_scaler(historical, feature_columns)
historical_scaled <- apply_scaler(historical, final_scaler)

final_selection_model <- glm(
  stats::reformulate(feature_columns, response = "selected"),
  data = historical_scaled,
  family = binomial()
)
final_seed_model <- lm(
  stats::reformulate(seed_feature_columns, response = "seed"),
  data = historical_scaled |> filter(selected == 1L, !is.na(seed))
)

models <- list(
  selection_model = final_selection_model,
  seed_model = final_seed_model,
  feature_columns = feature_columns,
  seed_feature_columns = seed_feature_columns,
  scaler = final_scaler,
  historical_years = years,
  selection_training_rows = nrow(historical_scaled),
  seed_training_rows = sum(historical_scaled$selected == 1L),
  q1a_included = FALSE,
  source_version = "NET+quadrants from Bracketologists; efficiencies/Barthag/WAB from Torvik daily Parquet"
)

saveRDS(models, file.path(model_dir, "bracketology_models_new_sources.rds"))

meta <- list(
  trained_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  historical_years = years,
  predictors = feature_columns,
  seed_predictors = seed_feature_columns,
  q1a_included = FALSE,
  selection_model = "Logistic regression; leave-one-season-out validation",
  seed_model = "Linear regression on selected teams; leave-one-season-out validation",
  selection_source = "Bracketologists Selection Sunday NET and quadrant records",
  torvik_source = "Bart Torvik daily Parquet Selection Sunday snapshots",
  label_source = "NCAA historical bracket API",
  selection_metrics = selection_metrics_df,
  seed_metrics = seed_metrics_df
)
jsonlite::write_json(
  meta, file.path(model_dir, "model_meta_new_sources.json"),
  auto_unbox = TRUE, pretty = TRUE, dataframe = "rows"
)

message("")
message("============================================================")
message("NEW-SOURCE HISTORICAL BRACKETOLOGY COMPLETE")
message("Historical dataset: ", file.path(processed_dir, "historical_bracketology_new_sources.csv"))
message("Selection LOSO metrics:")
print(selection_metrics_df)
message("Seeding LOSO metrics:")
print(seed_metrics_df)
message("Models saved: ", file.path(model_dir, "bracketology_models_new_sources.rds"))
message("Q1A excluded from both initial models.")
message("============================================================")
