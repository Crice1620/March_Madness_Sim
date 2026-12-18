# Historical NCAA bracketology data and model training.
#
# Raw source files stay in data/bracketology/historical/raw/.
# All standardized / labeled CSVs go in data/bracketology/historical/processed/.
# Fitted models go in data/bracketology/model/.
#
# First run:
#   - Reads the 2019, 2021-2026 Team Sheets CSVs already in historical/raw/.
#   - Extracts selection status and seed from the trailing seed in Team.
#   - Matches actual conference tournament champions to identify AQs.
#   - Writes standardized historical CSVs to historical/processed/.
#
# Annual June run:
#   - Finds the next tournament year not already processed.
#   - Uses that season's exact Selection Sunday daily resume snapshot.
#   - Caches the NCAA bracket response in historical/raw/ before parsing it.
#   - Adds actual seeds / selected labels, identifies AQs, and retrains.
#
# No CBBData, toRvik, hoopR, or game-results archive is used.

options(stringsAsFactors = FALSE)

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite", "httr2", "rvest")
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
# 1. Paths and season dates
# ---------------------------------------------------------------------------

root_dir <- "data/bracketology"
historical_dir <- file.path(root_dir, "historical")
raw_dir <- file.path(historical_dir, "raw")
processed_dir <- file.path(historical_dir, "processed")
daily_dir <- file.path(root_dir, "daily")
model_dir <- file.path(root_dir, "model")

for (path in c(raw_dir, processed_dir, daily_dir, model_dir)) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}

current_year <- as.integer(format(Sys.Date(), "%Y"))
current_month <- as.integer(format(Sys.Date(), "%m"))
# By March the current tournament season has completed (Selection Sunday
# occurs in March). This keeps the just-finished season in the first backfill
# even when the annual workflow is run later in the calendar year.
latest_completed_year <- if (current_month >= 3L) current_year else current_year - 1L

# Selection Sunday dates are used only to select the correct saved daily
# snapshot. Add the next known date when the NCAA publishes the tournament
# calendar; never substitute the latest available daily snapshot.
selection_sunday_dates <- c(
  "2019" = "2019-03-17",
  "2021" = "2021-03-14",
  "2022" = "2022-03-13",
  "2023" = "2023-03-12",
  "2024" = "2024-03-17",
  "2025" = "2025-03-16",
  "2026" = "2026-03-15",
  "2027" = "2027-03-14"
)

historical_seed_years <- c(2019L, 2021L, 2022L, 2023L, 2024L, 2025L, 2026L)
processed_years <- function() {
  files <- list.files(processed_dir, pattern = "^bracketology_[0-9]{4}\\.csv$", full.names = FALSE)
  suppressWarnings(as.integer(str_match(files, "^bracketology_([0-9]{4})\\.csv$")[, 2]))
}
already_processed <- processed_years()
years_to_process <- setdiff(seq.int(2019L, latest_completed_year), c(2020L, already_processed))
years_to_process <- years_to_process[!is.na(years_to_process)]

if (!length(years_to_process)) {
  message("No new completed tournament seasons to process. Rebuilding models from processed data.")
}

# ---------------------------------------------------------------------------
# 2. Utilities
# ---------------------------------------------------------------------------

write_csv_atomic <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp <- paste0(path, ".tmp")
  readr::write_csv(x, temp, na = "")
  if (file.exists(path)) unlink(path)
  if (!file.rename(temp, path)) {
    if (file.exists(temp)) unlink(temp)
    stop("Could not finalize CSV: ", path, call. = FALSE)
  }
  invisible(path)
}

write_raw_bytes <- function(bytes, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp <- paste0(path, ".tmp")
  con <- file(temp, open = "wb")
  writeBin(bytes, con)
  close(con)
  if (file.exists(path)) unlink(path)
  if (!file.rename(temp, path)) {
    if (file.exists(temp)) unlink(temp)
    stop("Could not finalize raw file: ", path, call. = FALSE)
  }
  invisible(path)
}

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
    "eastern kentucky" = "eastern ky",
    "central arkansas" = "central ark",
    "north florida" = "north fla",
    "long beach state" = "long beach st",
    "cal state fullerton" = "cal st fullerton",
    "california state fullerton" = "cal st fullerton",
    "georgia southern" = "ga southern",
    "georgia state" = "georgia st",
    "north carolina central" = "nc central",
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
    "saint francis u" = "saint francis university"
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
  m <- stringr::str_match(as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}

parse_num <- function(x) suppressWarnings(as.numeric(gsub(",", "", as.character(x))))

# ---------------------------------------------------------------------------
# 3. Standardize historical Team Sheets CSVs
# ---------------------------------------------------------------------------

standardize_historical_sheet <- function(path, year) {
  if (!file.exists(path)) stop("Missing historical source CSV: ", path, call. = FALSE)

  # Read every cell as text. This preserves quadrant records such as 17-2.
  raw <- suppressMessages(readr::read_csv(
    path,
    col_names = FALSE,
    col_types = readr::cols(.default = readr::col_character()),
    na = c("", "NA"),
    trim_ws = TRUE,
    show_col_types = FALSE,
    progress = FALSE
  ))
  if (nrow(raw) < 3L) stop("Historical Team Sheets file is too short: ", path)

  header <- tolower(trimws(as.character(unlist(raw[2, ], use.names = FALSE))))
  header[is.na(header)] <- ""
  col_index <- function(candidates, occurrence = 1L, required = FALSE) {
    hits <- which(header %in% tolower(candidates))
    if (length(hits) < occurrence) {
      if (required) stop("Missing required column (", paste(candidates, collapse = "/"),
                         ") in ", basename(path), call. = FALSE)
      return(NA_integer_)
    }
    hits[[occurrence]]
  }
  cell <- function(i) {
    if (is.na(i)) return(rep(NA_character_, nrow(raw) - 2L))
    as.character(raw[[i]][-(1:2)])
  }

  team_i <- col_index("team", required = TRUE)
  rank_i <- col_index(c("rk", "rank"))
  avg_i <- which(header == "avg")
  if (length(avg_i) < 2L) {
    stop("Expected separate Resume Avg and Quality Avg columns in ", basename(path),
         "; found ", length(avg_i), ".", call. = FALSE)
  }

  team_raw <- trimws(cell(team_i))
  rank_raw <- if (is.na(rank_i)) rep(NA_character_, length(team_raw)) else cell(rank_i)

  # Some exports repeat the header row after every page. Keep only actual
  # ranked team rows and discard embedded headers / blank lines.
  valid <- !is.na(team_raw) & nzchar(team_raw) &
    !tolower(team_raw) %in% c("team", "rk", "rank") &
    !is.na(parse_num(rank_raw))
  if (!any(valid)) stop("No ranked team rows found in ", basename(path))

  team_raw <- team_raw[valid]
  seed_match <- stringr::str_match(team_raw, "\\s+(1[0-6]|[1-9])$")
  seed <- suppressWarnings(as.integer(seed_match[, 2]))
  team <- ifelse(!is.na(seed), str_trim(str_remove(team_raw, "\\s+(1[0-6]|[1-9])$")),
                 team_raw)

  pick <- function(candidates, required = FALSE) {
    i <- col_index(candidates, required = required)
    if (is.na(i)) return(rep(NA_character_, length(team)))
    cell(i)[valid]
  }

  out <- tibble(
    tournament_year = as.integer(year),
    Team = team,
    team_key = team_key(team),
    NET = parse_num(pick("net")),
    KPI = parse_num(pick("kpi")),
    SOR = parse_num(pick("sor")),
    Resume_Avg = parse_num(cell(avg_i[[1]])[valid]),
    BPI = parse_num(pick("bpi")),
    KP = parse_num(pick("kp")),
    TRK = parse_num(pick(c("trk", "sag"))),
    Quality_Avg = parse_num(cell(avg_i[[2]])[valid]),
    WAB = parse_num(pick("wab")),
    Q1A_Record = pick(c("q1a", "q1-a", "q1 a")),
    Q1_Record = pick("q1"),
    Q2_Record = pick("q2"),
    Q3_Record = pick("q3"),
    Q4_Record = pick("q4"),
    seed = seed,
    selected = as.integer(!is.na(seed))
  )

  for (q in c("Q1A", "Q1", "Q2", "Q3", "Q4")) {
    rec <- parse_record(out[[paste0(q, "_Record")]])
    out[[paste0(q, "_W")]] <- ifelse(is.na(rec$wins), 0, rec$wins)
    out[[paste0(q, "_L")]] <- ifelse(is.na(rec$losses), 0, rec$losses)
    total <- out[[paste0(q, "_W")]] + out[[paste0(q, "_L")]]
    out[[paste0(q, "_Pct")]] <- ifelse(total > 0, out[[paste0(q, "_W")]] / total, NA_real_)
  }

  out <- out |>
    select(
      tournament_year, Team, team_key, NET, KPI, SOR, Resume_Avg, BPI, KP, TRK,
      Quality_Avg, WAB,
      Q1A_W, Q1A_L, Q1A_Pct, Q1_W, Q1_L, Q1_Pct,
      Q2_W, Q2_L, Q2_Pct, Q3_W, Q3_L, Q3_Pct, Q4_W, Q4_L, Q4_Pct,
      seed, selected
    )

  if (nrow(out) < 300L) {
    stop("Only ", nrow(out), " ranked teams parsed from ", basename(path), ".")
  }
  expected <- if (as.integer(year) >= 2027L) 76L else 68L
  if (sum(out$selected) != expected) {
    stop(
      basename(path), " produced ", sum(out$selected), " seeded teams; expected ",
      expected, ". Check the Team seed suffix parsing. No processed file was written.",
      call. = FALSE
    )
  }
  dupes <- out |> count(team_key) |> filter(n > 1L)
  if (nrow(dupes)) {
    stop("Duplicate team names after normalization in ", year, ": ",
         paste(dupes$team_key, collapse = ", "), call. = FALSE)
  }
  out
}

# ---------------------------------------------------------------------------
# 4. Actual automatic qualifiers from each tournament's published AQ table
# ---------------------------------------------------------------------------

# The NCAA PDF's visual table layout is not reliably represented by its text
# layer in GitHub Actions. Instead, use each tournament's published
# "Automatic qualifiers" table. This table lists the actual AQ recipient,
# including cases where a conference tournament winner was ineligible.
# Conferences that did not sponsor/play a season (e.g. the Ivy League in
# 2020-21) can appear with a placeholder instead of a qualifying team; those
# rows are excluded rather than counted as AQs.
get_automatic_qualifiers <- function(year) {
  raw_html <- file.path(raw_dir, paste0("automatic_qualifiers_", year, ".html"))
  page_url <- paste0(
    "https://en.wikipedia.org/wiki/",
    year,
    "_NCAA_Division_I_men%27s_basketball_tournament"
  )

  if (!file.exists(raw_html)) {
    message("Downloading published automatic-qualifier table for ", year, "...")
    resp <- httr2::request(page_url) |>
      httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
      httr2::req_timeout(90) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform()
    httr2::resp_check_status(resp)
    bytes <- httr2::resp_body_raw(resp)
    if (length(bytes) < 10000L) {
      stop("Tournament page for ", year, " was unexpectedly small.")
    }
    write_raw_bytes(bytes, raw_html)
  }

  doc <- rvest::read_html(raw_html)

  # On Wikipedia these tables use the first column for Conference (<td>)
  # and the second for Team (<th scope="row">). html_table() can promote
  # that row-header column to row names, so identify the section and read
  # the actual cell nodes instead of relying on html_table() column names.
  aq_section <- rvest::html_element(
    doc, "section[aria-labelledby='Automatic_qualifiers']"
  )
  if (inherits(aq_section, "xml_missing")) {
    aq_heading <- rvest::html_element(doc, "#Automatic_qualifiers")
    if (!inherits(aq_heading, "xml_missing")) {
      aq_table <- rvest::html_element(aq_heading, xpath = "following::table[1]")
    } else {
      aq_table <- rvest::html_element(doc, "table.wikitable")
    }
  } else {
    aq_table <- rvest::html_element(aq_section, "table")
  }

  if (inherits(aq_table, "xml_missing")) {
    stop("Could not find the Automatic qualifiers table in cached ",
         year, " HTML: ", raw_html,
         ". The cached page is preserved; no web request is needed.")
  }

  rows <- rvest::html_elements(aq_table, "tr")
  row_cells <- lapply(rows, function(row) {
    stringr::str_squish(rvest::html_text2(
      rvest::html_elements(row, "th, td")
    ))
  })
  data_rows <- lapply(row_cells, function(cells) {
    if (length(cells) < 2L) return(NULL)
    if (tolower(cells[[1]]) == "conference" &&
        tolower(cells[[2]]) == "team") return(NULL)
    tibble(conference = cells[[1]], aq_team = cells[[2]])
  })
  aq_rows <- dplyr::bind_rows(data_rows)

  if (!nrow(aq_rows)) {
    stop("Found the Automatic qualifiers table but extracted no team rows for ",
         year, ". Cached HTML: ", raw_html,
         ". No web request is needed after correcting the parser.")
  }

  out <- tibble(
    tournament_year = as.integer(year),
    conference = str_squish(aq_rows$conference),
    # This table identifies the actual tournament AQ recipient. It does not
    # always identify the conference tournament winner when that winner was
    # ineligible, so do not mislabel the AQ recipient as the champion.
    conference_champion = NA_character_,
    aq_team = str_squish(aq_rows$aq_team),
    champion_key = NA_character_,
    aq_team_key = team_key(aq_rows$aq_team),
    source_url = page_url
  ) |>
    filter(
      !is.na(aq_team),
      nzchar(aq_team),
      !grepl(
        "^(team|tbd|to be determined|season not played|not played|no team|none|n/a)$",
        aq_team,
        ignore.case = TRUE
      )
    ) |>
    distinct(aq_team_key, .keep_all = TRUE)

  expected_counts <- c("2019" = 32L, "2021" = 31L, "2022" = 32L,
                       "2023" = 32L, "2024" = 32L, "2025" = 31L,
                       "2026" = 31L)
  expected_count <- unname(expected_counts[as.character(year)])
  if (is.na(expected_count)) {
    stop("No validated historical AQ count configured for ", year, ".")
  }
  if (nrow(out) != expected_count) {
    diagnostic <- file.path(raw_dir, paste0("aq_parser_diagnostic_", year, ".csv"))
    readr::write_csv(out, diagnostic)
    stop("Automatic-qualifier table produced ", nrow(out), " teams for ", year,
         " (expected exactly ", expected_count,
         "). Parsed rows saved to ", diagnostic,
         ". The cached tournament HTML will be reused on rerun.")
  }
  out
}

# ---------------------------------------------------------------------------
# 5. NCAA bracket response for future seasons (seed labels)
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

get_future_bracket_labels <- function(year) {
  raw_bracket <- file.path(raw_dir, paste0("ncaa_bracket_", year, ".json"))
  if (!file.exists(raw_bracket)) {
    url <- paste0("https://ncaa-api.henrygd.me/brackets/basketball-men/d1/", year)
    message("Retrieving NCAA bracket labels for ", year, "...")
    resp <- httr2::request(url) |>
      httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
      httr2::req_timeout(90) |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform()
    httr2::resp_check_status(resp)
    bytes <- httr2::resp_body_raw(resp)
    if (length(bytes) < 100L) stop("NCAA bracket response for ", year, " was unexpectedly small.")
    # Cache untouched response before parsing. A parser fix will not make another request.
    write_raw_bytes(bytes, raw_bracket)
  }
  payload <- jsonlite::fromJSON(raw_bracket, simplifyVector = FALSE)
  labels <- extract_bracket_teams(payload)
  expected <- if (year >= 2027L) 76L else 68L
  if (nrow(labels) != expected) {
    stop("Parsed ", nrow(labels), " unique seeded teams from NCAA bracket JSON for ",
         year, "; expected ", expected, ". Raw response preserved at ", raw_bracket,
         ". Fix extract_bracket_teams() and rerun; it will reuse the cached JSON.")
  }
  labels
}

standardize_daily_resume <- function(path, year) {
  if (!file.exists(path)) stop("Missing exact Selection Sunday resume snapshot: ", path,
                               call. = FALSE)
  x <- suppressMessages(readr::read_csv(
    path, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  ))
  names(x) <- tolower(gsub("[^a-z0-9]+", "_", names(x)))
  team_col <- intersect(c("team", "team_name"), names(x))[1]
  if (is.na(team_col)) stop("Daily resume snapshot has no Team column: ", path)
  out <- tibble(
    tournament_year = as.integer(year),
    Team = as.character(x[[team_col]]),
    team_key = team_key(x[[team_col]])
  )
  metric_map <- c(
    NET = "net", KPI = "kpi", SOR = "sor", Resume_Avg = "resume_avg",
    BPI = "bpi", KP = "kp", TRK = "trk", Quality_Avg = "quality_avg", WAB = "wab"
  )
  for (nm in names(metric_map)) {
    source <- metric_map[[nm]]
    out[[nm]] <- if (source %in% names(x)) parse_num(x[[source]]) else NA_real_
  }
  for (q in c("Q1A", "Q1", "Q2", "Q3", "Q4")) {
    for (suffix in c("W", "L", "Pct")) {
      source <- tolower(paste0(q, "_", suffix))
      out[[paste0(q, "_", suffix)]] <- if (source %in% names(x)) {
        parse_num(x[[source]])
      } else NA_real_
    }
  }
  out
}

# ---------------------------------------------------------------------------
# 6. Preflight every season before writing any season outputs
# ---------------------------------------------------------------------------

# Validate every Torvik team—not only tournament selections or AQs—against
# Wikipedia's complete current/former Division I program alignment list.
# This catches newly added D-I programs and unfamiliar source abbreviations.
wikipedia_programs <- get_wikipedia_d1_names()
preflight_years <- sort(unique(c(historical_seed_years, years_to_process)))
crosswalk_rows <- list()

if (length(preflight_years)) {
  preflight_issues <- character()

  for (check_year in preflight_years) {
    message("\\nChecking team names for season ", check_year, "...")
    check_year_issues <- character()

    if (check_year %in% historical_seed_years) {
      check_sheet <- standardize_historical_sheet(
        file.path(raw_dir, paste0(check_year, "_teamsheets.csv")),
        check_year
      )
    } else {
      check_date <- unname(selection_sunday_dates[as.character(check_year)])
      if (is.na(check_date) || !nzchar(check_date)) {
        check_year_issues <- c(check_year_issues,
          paste0(check_year, ": no Selection Sunday date configured"))
        preflight_issues <- c(preflight_issues, check_year_issues)
        message("  NAME CHECK FAILED: ", paste(check_year_issues, collapse = "; "))
        next
      }

      check_snapshot <- file.path(
        daily_dir, as.character(check_year), paste0("resume_", check_date, ".csv")
      )
      if (!file.exists(check_snapshot)) {
        check_year_issues <- c(check_year_issues,
          paste0(check_year, ": missing exact Selection Sunday snapshot: ", check_snapshot))
        preflight_issues <- c(preflight_issues, check_year_issues)
        message("  NAME CHECK FAILED: ", paste(check_year_issues, collapse = "; "))
        next
      }

      check_sheet <- standardize_daily_resume(check_snapshot, check_year)
      check_bracket <- get_future_bracket_labels(check_year)
      missing_bracket <- setdiff(check_bracket$team_key, check_sheet$team_key)
      if (length(missing_bracket)) {
        check_year_issues <- c(check_year_issues,
          paste0(check_year, " NCAA bracket teams not matched to resume: ",
                 paste(missing_bracket, collapse = "; ")))
      }
    }

    torvik_teams <- unique(tibble(
      torvik_team = str_squish(as.character(check_sheet$Team)),
      torvik_key = team_key(check_sheet$Team)
    ) |> filter(!is.na(torvik_team), nzchar(torvik_team), !is.na(torvik_key)))

    matched <- torvik_teams |>
      left_join(wikipedia_programs, by = c("torvik_key" = "wikipedia_key"))
    missing_programs <- matched |> filter(is.na(wikipedia_team))

    if (nrow(missing_programs)) {
      check_year_issues <- c(check_year_issues,
        paste0(check_year, " Torvik teams not found in Wikipedia D-I alignment list: ",
               paste(missing_programs$torvik_team, collapse = "; ")))
    } else {
      crosswalk_rows[[as.character(check_year)]] <- matched |>
        transmute(
          season = as.integer(check_year),
          torvik_team,
          wikipedia_team,
          normalized_key = torvik_key
        )
    }

    check_aqs <- get_automatic_qualifiers(check_year)
    missing_aqs <- check_aqs[!check_aqs$aq_team_key %in% check_sheet$team_key, ]
    if (nrow(missing_aqs)) {
      check_year_issues <- c(check_year_issues,
        paste0(check_year, " automatic qualifiers not matched to resume: ",
               paste(missing_aqs$aq_team, collapse = "; ")))
    }

    if (length(check_year_issues)) {
      preflight_issues <- c(preflight_issues, check_year_issues)
      message("  NAME CHECK FAILED:")
      for (issue in check_year_issues) message("    - ", issue)
    } else {
      message("  NAME CHECK PASSED: all ", nrow(torvik_teams),
              " Torvik teams matched Wikipedia, and all NCAA bracket/AQ names matched for ",
              check_year, ".")
    }
  }

  if (length(preflight_issues)) {
    stop(
      "Team-name preflight found mismatches or missing source data across seasons:\\n- ",
      paste(preflight_issues, collapse = "\\n- "),
      "\\nNo new season outputs were written. Review the listed names and update the crosswalk.",
      call. = FALSE
    )
  }

  crosswalk <- bind_rows(crosswalk_rows) |>
    distinct(season, torvik_team, .keep_all = TRUE) |>
    arrange(season, torvik_team)
  crosswalk_path <- file.path(processed_dir, "team_name_crosswalk.csv")
  write_csv_atomic(crosswalk, crosswalk_path)
  message("\\nTeam-name preflight passed for every checked season.")
  message("Saved complete Torvik-to-Wikipedia crosswalk: ", crosswalk_path)
}

# 7. Build / append processed season data
# ---------------------------------------------------------------------------

for (yr in years_to_process) {
  message("Processing historical bracketology season ", yr, "...")
  if (yr %in% historical_seed_years) {
    source_file <- file.path(raw_dir, paste0(yr, "_teamsheets.csv"))
    sheet <- standardize_historical_sheet(source_file, yr)
  } else {
    date <- unname(selection_sunday_dates[as.character(yr)])
    if (is.na(date) || !nzchar(date)) {
      stop("No Selection Sunday date configured for ", yr,
           ". Add the official date; no other snapshot will be substituted.")
    }
    snapshot_file <- file.path(daily_dir, as.character(yr),
                               paste0("resume_", date, ".csv"))
    sheet <- standardize_daily_resume(snapshot_file, yr)
    bracket_labels <- get_future_bracket_labels(yr)
    missing_bracket_teams <- setdiff(bracket_labels$team_key, sheet$team_key)
    if (length(missing_bracket_teams)) {
      stop("NCAA bracket teams missing from the Selection Sunday resume for ", yr, ": ",
           paste(missing_bracket_teams, collapse = "; "),
           ". Check team-name aliases. No season output was written.")
    }
    sheet <- sheet |>
      left_join(bracket_labels |> select(team_key, seed), by = "team_key") |>
      mutate(selected = as.integer(!is.na(seed)))
    expected_bracket_size <- if (yr >= 2027L) 76L else 68L
    if (sum(sheet$selected) != expected_bracket_size) {
      stop("NCAA bracket labels did not produce the expected field size for ", yr, ".")
    }
  }

  champs <- get_automatic_qualifiers(yr) |>
    mutate(
      is_override = FALSE,
      override_reason = NA_character_
    )
  if (!nrow(champs)) stop("No automatic qualifiers retrieved for ", yr, ".")

  if (anyDuplicated(champs$aq_team_key)) {
    stop("Duplicate AQ recipients for ", yr, ". Review the published automatic-qualifier table and team-name aliases.")
  }
  aq_idx <- match(champs$aq_team_key, sheet$team_key)
  if (anyNA(aq_idx)) {
    stop("AQ team(s) did not match the resume for ", yr, ": ",
         paste(champs$aq_team[is.na(aq_idx)], collapse = "; "),
         ". Add a precise alias or AQ override; no labels were written.")
  }
  if (any(!sheet$selected[aq_idx])) {
    stop("An AQ recipient is not in the tournament field for ", yr, ": ",
         paste(champs$aq_team[!sheet$selected[aq_idx]], collapse = "; "),
         ". Correct the source/override rather than guessing.")
  }

  aq_map <- champs |>
    transmute(
      team_key = aq_team_key,
      aq_conference = conference,
      conference_champion,
      aq_team,
      aq_override = is_override,
      aq_override_reason = override_reason
    )
  processed <- sheet |>
    left_join(aq_map, by = "team_key") |>
    mutate(
      is_aq = as.integer(selected == 1L & !is.na(aq_team)),
      selection_type = case_when(
        selected == 0L ~ "Not_Selected",
        is_aq == 1L ~ "AQ",
        TRUE ~ "At_Large"
      )
    )

  field_size <- if (yr >= 2027L) 76L else 68L
  if (sum(processed$selected) != field_size) {
    stop("Selected count for ", yr, " is ", sum(processed$selected),
         "; expected ", field_size, ".")
  }
  if (sum(processed$is_aq) != nrow(champs)) {
    stop("AQ count did not reconcile for ", yr, ".")
  }

  # Save only after all team / seed / AQ checks pass.
  write_csv_atomic(processed, file.path(processed_dir, paste0("bracketology_", yr, ".csv")))
  write_csv_atomic(
    champs |> transmute(tournament_year, conference, conference_champion,
                        aq_team, is_override, override_reason, source_url),
    file.path(processed_dir, paste0("aq_champions_", yr, ".csv"))
  )
  message("Validated ", yr, ": ", sum(processed$selected), " selected; ",
          sum(processed$is_aq), " AQs; ",
          sum(processed$selected == 1L & processed$is_aq == 0L), " at-large.")
}

# ---------------------------------------------------------------------------
# 7. Rebuild combined processed data and fit the two-stage models
# ---------------------------------------------------------------------------

processed_files <- list.files(
  processed_dir, pattern = "^bracketology_[0-9]{4}\\.csv$", full.names = TRUE
)
if (!length(processed_files)) stop("No processed historical seasons are available.")

historical <- bind_rows(lapply(processed_files, function(path) {
  suppressMessages(readr::read_csv(path, show_col_types = FALSE,
                                   col_types = readr::cols(.default = readr::col_guess())))
})) |>
  arrange(tournament_year, NET)

valid_years <- sort(unique(as.integer(historical$tournament_year)))
if (any(valid_years == 2020L)) stop("2020 must remain excluded; its tournament was canceled.")
if (any(!valid_years %in% c(2019L, 2021L:2035L))) stop("Unexpected tournament year in processed data.")

expected_rows <- sum(ifelse(valid_years >= 2027L, 76L, 68L))
actual_selected <- sum(historical$selected == 1L, na.rm = TRUE)
if (actual_selected != expected_rows) {
  stop("Combined processed selected-team count is ", actual_selected,
       "; expected ", expected_rows, " across seasons ", paste(valid_years, collapse = ", "), ".")
}

# Keep the three agreed processed outputs distinct:
#   historical_teamsheets.csv = standardized team-sheet features for all teams
#   historical_labels.csv     = actual selection / AQ / seed labels
#   historical_bracketology.csv = joined model-ready training table
write_csv_atomic(
  historical |>
    select(tournament_year, Team, team_key, all_of(setdiff(names(historical),
      c("tournament_year", "Team", "team_key", "seed", "selected",
        "is_aq", "selection_type", "aq_conference", "conference_champion",
        "aq_team", "aq_override", "aq_override_reason")))),
  file.path(processed_dir, "historical_teamsheets.csv")
)
write_csv_atomic(
  historical |>
    select(tournament_year, Team, team_key, seed, selected, is_aq,
           selection_type, any_of(c("aq_conference", "conference_champion",
                                    "aq_team", "aq_override", "aq_override_reason"))),
  file.path(processed_dir, "historical_labels.csv")
)
write_csv_atomic(historical, file.path(processed_dir, "historical_bracketology.csv"))

feature_columns <- c(
  "NET", "KPI", "SOR", "Resume_Avg", "BPI", "KP", "TRK", "Quality_Avg", "WAB",
  "Q1A_W", "Q1A_L", "Q1A_Pct", "Q1_W", "Q1_L", "Q1_Pct",
  "Q2_W", "Q2_L", "Q2_Pct", "Q3_W", "Q3_L", "Q3_Pct",
  "Q4_W", "Q4_L", "Q4_Pct"
)

# Selection model retains all 24 features. The seed model excludes the five
# highly redundant individual ranking metrics identified in LOSO testing.
seed_feature_columns <- setdiff(
  feature_columns,
  c("KPI", "SOR", "BPI", "KP", "TRK")
)
for (feature in feature_columns) {
  if (!feature %in% names(historical)) historical[[feature]] <- NA_real_
  historical[[feature]] <- parse_num(historical[[feature]])
}

# ---------------------------------------------------------------------------
# 7A. Leave-one-season-out validation
# ---------------------------------------------------------------------------
# Each tournament season is held out once. Imputation values are calculated
# from that fold's training seasons only, so the held-out season cannot leak
# information into preprocessing. These metrics estimate generalization;
# they do not alter the final production models fitted below.

auc_rank <- function(actual, probability) {
  keep <- !is.na(actual) & is.finite(probability)
  actual <- as.integer(actual[keep])
  probability <- as.numeric(probability[keep])
  n_pos <- sum(actual == 1L)
  n_neg <- sum(actual == 0L)
  if (n_pos == 0L || n_neg == 0L) return(NA_real_)
  ranks <- rank(probability, ties.method = "average")
  (sum(ranks[actual == 1L]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

loso_selection_predictions <- list()
loso_selection_metrics <- list()
loso_seed_predictions <- list()
loso_seed_metrics <- list()

for (held_year in valid_years) {
  message("Running leave-one-season-out validation; held-out season: ", held_year)
  fold_train <- historical |> filter(tournament_year != held_year)
  fold_test <- historical |> filter(tournament_year == held_year)

  fold_impute <- vapply(feature_columns, function(feature) {
    value <- median(fold_train[[feature]], na.rm = TRUE)
    if (!is.finite(value)) 0 else value
  }, numeric(1))

  apply_fold_imputation <- function(data) {
    for (feature in feature_columns) {
      missing_idx <- is.na(data[[feature]])
      if (any(missing_idx)) data[[feature]][missing_idx] <- fold_impute[[feature]]
    }
    data
  }
  fold_train <- apply_fold_imputation(fold_train)
  fold_test <- apply_fold_imputation(fold_test)

  fold_selection_train <- fold_train |> filter(is_aq == 0L)
  fold_selection_test <- fold_test |> filter(is_aq == 0L)
  selection_formula <- stats::reformulate(feature_columns, response = "selected")

  fold_selection_model <- tryCatch(
    suppressWarnings(stats::glm(
      selection_formula, data = fold_selection_train,
      family = stats::binomial(),
      control = stats::glm.control(maxit = 200)
    )),
    error = function(e) NULL
  )

  if (is.null(fold_selection_model) ||
      !isTRUE(fold_selection_model$converged) ||
      any(!is.finite(stats::coef(fold_selection_model)))) {
    stop("LOSO selection model failed for held-out season ", held_year,
         ". Review fold data / model stability before trusting validation.")
  }

  fold_prob <- as.numeric(stats::predict(
    fold_selection_model, newdata = fold_selection_test, type = "response"
  ))
  fold_actual <- as.integer(fold_selection_test$selected)
  fold_class <- as.integer(fold_prob >= 0.5)
  fold_prob_safe <- pmin(pmax(fold_prob, 1e-15), 1 - 1e-15)

  tp <- sum(fold_class == 1L & fold_actual == 1L)
  tn <- sum(fold_class == 0L & fold_actual == 0L)
  fp <- sum(fold_class == 1L & fold_actual == 0L)
  fn <- sum(fold_class == 0L & fold_actual == 1L)

  loso_selection_metrics[[as.character(held_year)]] <- tibble(
    held_out_year = held_year,
    teams = length(fold_actual),
    selected = sum(fold_actual == 1L),
    not_selected = sum(fold_actual == 0L),
    accuracy = mean(fold_class == fold_actual),
    sensitivity = if ((tp + fn) > 0) tp / (tp + fn) else NA_real_,
    specificity = if ((tn + fp) > 0) tn / (tn + fp) else NA_real_,
    precision = if ((tp + fp) > 0) tp / (tp + fp) else NA_real_,
    auc = auc_rank(fold_actual, fold_prob),
    brier_score = mean((fold_prob - fold_actual)^2),
    log_loss = -mean(fold_actual * log(fold_prob_safe) +
                       (1 - fold_actual) * log(1 - fold_prob_safe)),
    true_positive = tp, true_negative = tn,
    false_positive = fp, false_negative = fn
  )
  loso_selection_predictions[[as.character(held_year)]] <- fold_selection_test |>
    transmute(
      tournament_year, Team, team_key, selected,
      predicted_probability = fold_prob,
      predicted_class = fold_class,
      prediction_error = selected - predicted_probability
    )

  fold_seed_train <- fold_train |> filter(selected == 1L, !is.na(seed))
  fold_seed_test <- fold_test |> filter(selected == 1L, !is.na(seed))
  fold_seed_model <- tryCatch(
    stats::lm(stats::reformulate(seed_feature_columns, response = "seed"),
              data = fold_seed_train),
    error = function(e) NULL
  )
  if (is.null(fold_seed_model)) {
    stop("LOSO seed model failed for held-out season ", held_year, ".")
  }

  seed_pred_raw <- as.numeric(stats::predict(fold_seed_model, newdata = fold_seed_test))
  seed_pred_clamped <- pmin(pmax(seed_pred_raw, 1), 16)
  seed_error_raw <- fold_seed_test$seed - seed_pred_raw
  seed_error_clamped <- fold_seed_test$seed - seed_pred_clamped

  loso_seed_metrics[[as.character(held_year)]] <- tibble(
    held_out_year = held_year,
    teams = nrow(fold_seed_test),
    mae = mean(abs(seed_error_raw), na.rm = TRUE),
    rmse = sqrt(mean(seed_error_raw^2, na.rm = TRUE)),
    mean_error = mean(seed_error_raw, na.rm = TRUE),
    clamped_mae = mean(abs(seed_error_clamped), na.rm = TRUE),
    clamped_rmse = sqrt(mean(seed_error_clamped^2, na.rm = TRUE)),
    predictions_below_1 = sum(seed_pred_raw < 1, na.rm = TRUE),
    predictions_above_16 = sum(seed_pred_raw > 16, na.rm = TRUE)
  )
  loso_seed_predictions[[as.character(held_year)]] <- fold_seed_test |>
    transmute(
      tournament_year, Team, team_key, actual_seed = seed,
      predicted_seed = seed_pred_raw,
      predicted_seed_clamped = seed_pred_clamped,
      seed_error = actual_seed - predicted_seed
    )
}

loso_selection_metrics_df <- bind_rows(loso_selection_metrics)
loso_seed_metrics_df <- bind_rows(loso_seed_metrics)
write_csv_atomic(
  bind_rows(loso_selection_predictions),
  file.path(processed_dir, "selection_loso_predictions.csv")
)
write_csv_atomic(
  loso_selection_metrics_df,
  file.path(processed_dir, "selection_loso_metrics.csv")
)
write_csv_atomic(
  bind_rows(loso_seed_predictions),
  file.path(processed_dir, "seed_loso_predictions.csv")
)
write_csv_atomic(
  loso_seed_metrics_df,
  file.path(processed_dir, "seed_loso_metrics.csv")
)

message("LOSO selection validation by held-out season:")
print(loso_selection_metrics_df)
message("LOSO seed validation by held-out season:")
print(loso_seed_metrics_df)
message("LOSO overall selection accuracy: ",
        round(mean(loso_selection_metrics_df$accuracy, na.rm = TRUE), 4),
        "; mean AUC: ", round(mean(loso_selection_metrics_df$auc, na.rm = TRUE), 4),
        "; mean Brier score: ",
        round(mean(loso_selection_metrics_df$brier_score, na.rm = TRUE), 4))
message("LOSO overall seed MAE: ",
        round(mean(loso_seed_metrics_df$mae, na.rm = TRUE), 3),
        "; RMSE: ", round(mean(loso_seed_metrics_df$rmse, na.rm = TRUE), 3))
message("LOSO validation files saved in ", processed_dir)

impute_values <- vapply(feature_columns, function(feature) {
  value <- median(historical[[feature]], na.rm = TRUE)
  if (!is.finite(value)) 0 else value
}, numeric(1))
for (feature in feature_columns) {
  historical[[feature]][is.na(historical[[feature]])] <- impute_values[[feature]]
}

selection_training <- historical |>
  filter(is_aq == 0L) |>
  mutate(selected = as.integer(selected))
if (nrow(selection_training) < 1000L ||
    length(unique(selection_training$selected)) != 2L) {
  stop("Insufficient non-AQ selection training data.")
}

selection_model <- stats::glm(
  stats::reformulate(feature_columns, response = "selected"),
  data = selection_training,
  family = stats::binomial(),
  control = stats::glm.control(maxit = 200)
)
if (!isTRUE(selection_model$converged) ||
    any(!is.finite(stats::coef(selection_model)))) {
  stop("At-large selection model failed to converge with finite coefficients.")
}

seed_training <- historical |> filter(selected == 1L, !is.na(seed))
if (nrow(seed_training) != expected_rows) {
  stop("Seed model has ", nrow(seed_training), " rows; expected ", expected_rows, ".")
}
seed_model <- stats::lm(
  stats::reformulate(seed_feature_columns, response = "seed"),
  data = seed_training
)
if (any(!is.finite(stats::coef(seed_model)))) stop("Seed model has non-finite coefficients.")

# ---------------------------------------------------------------------------
# 8. Model diagnostics
# ---------------------------------------------------------------------------
# Save coefficient-level diagnostics and in-sample fitted probabilities so
# convergence warnings / near-perfect separation can be reviewed before the
# model is used for live bracket predictions. These are diagnostic outputs,
# not out-of-sample performance estimates.

selection_coef <- as.data.frame(summary(selection_model)$coefficients)
selection_coef$term <- rownames(selection_coef)
rownames(selection_coef) <- NULL
names(selection_coef) <- c("estimate", "std_error", "z_value", "p_value", "term")
selection_coef <- selection_coef |>
  mutate(
    odds_ratio_per_unit = exp(pmax(pmin(estimate, 700), -700)),
    abs_z_value = abs(z_value),
    significant_05 = !is.na(p_value) & p_value < 0.05
  ) |>
  select(term, estimate, std_error, z_value, p_value,
         odds_ratio_per_unit, abs_z_value, significant_05) |>
  arrange(desc(abs_z_value))
write_csv_atomic(
  selection_coef,
  file.path(processed_dir, "selection_model_coefficients.csv")
)

selection_training$predicted_probability <- as.numeric(
  stats::predict(selection_model, newdata = selection_training, type = "response")
)
selection_training$predicted_class <- as.integer(
  selection_training$predicted_probability >= 0.5
)
selection_training$prediction_error <- selection_training$selected -
  selection_training$predicted_probability
selection_predictions <- selection_training |>
  select(tournament_year, Team, team_key, is_aq, selected,
         predicted_probability, predicted_class, prediction_error) |>
  arrange(predicted_probability)
write_csv_atomic(
  selection_predictions,
  file.path(processed_dir, "selection_model_training_predictions.csv")
)

probability_diagnostics <- selection_training |>
  mutate(
    probability_band = cut(
      predicted_probability,
      breaks = c(-Inf, 0.01, 0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95, 0.99, Inf),
      labels = c("0-.01", ".01-.05", ".05-.10", ".10-.25", ".25-.50",
                 ".50-.75", ".75-.90", ".90-.95", ".95-.99", ".99-1"),
      include.lowest = TRUE
    )
  ) |>
  group_by(selected, probability_band) |>
  summarise(
    teams = n(),
    mean_predicted_probability = mean(predicted_probability, na.rm = TRUE),
    observed_selection_rate = mean(selected, na.rm = TRUE),
    .groups = "drop"
  )
write_csv_atomic(
  probability_diagnostics,
  file.path(processed_dir, "selection_probability_diagnostics.csv")
)

seed_training$predicted_seed <- as.numeric(stats::predict(seed_model, newdata = seed_training))
seed_training$seed_residual <- seed_training$seed - seed_training$predicted_seed
seed_diagnostics <- tibble(
  metric = c("training_rows", "seed_mae", "seed_rmse", "seed_mean_error",
             "predicted_seed_below_1", "predicted_seed_above_16"),
  value = c(
    nrow(seed_training),
    mean(abs(seed_training$seed_residual), na.rm = TRUE),
    sqrt(mean(seed_training$seed_residual^2, na.rm = TRUE)),
    mean(seed_training$seed_residual, na.rm = TRUE),
    sum(seed_training$predicted_seed < 1, na.rm = TRUE),
    sum(seed_training$predicted_seed > 16, na.rm = TRUE)
  )
)
write_csv_atomic(seed_diagnostics, file.path(processed_dir, "seed_model_diagnostics.csv"))

extreme_low <- sum(selection_training$predicted_probability < 1e-6, na.rm = TRUE)
extreme_high <- sum(selection_training$predicted_probability > 1 - 1e-6, na.rm = TRUE)
message("Selection model diagnostics:")
message("  In-sample probabilities below 0.000001: ", extreme_low)
message("  In-sample probabilities above 0.999999: ", extreme_high)
message("  Largest absolute z-score: ",
        round(max(abs(selection_coef$z_value), na.rm = TRUE), 2))
message("  Coefficients saved: ",
        file.path(processed_dir, "selection_model_coefficients.csv"))
message("  Training probabilities saved: ",
        file.path(processed_dir, "selection_model_training_predictions.csv"))
message("  Probability bands saved: ",
        file.path(processed_dir, "selection_probability_diagnostics.csv"))
message("  Seed diagnostics saved: ",
        file.path(processed_dir, "seed_model_diagnostics.csv"))

write_csv_atomic(historical, file.path(processed_dir, "training_data.csv"))

models <- list(
  selection_model = selection_model,
  seed_model = seed_model,
  feature_columns = feature_columns,
  seed_feature_columns = seed_feature_columns,
  impute_values = impute_values,
  historical_years = valid_years,
  field_sizes = setNames(ifelse(valid_years >= 2027L, 76L, 68L), valid_years),
  aq_counts = tapply(historical$is_aq, historical$tournament_year, sum, na.rm = TRUE),
  selection_training_rows = nrow(selection_training),
  seed_training_rows = nrow(seed_training)
)
saveRDS(models, file.path(model_dir, "bracketology_models.rds"))

meta <- list(
  trained_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  historical_years = valid_years,
  excluded_year = 2020L,
  historical_sources = "User-uploaded BartTorvik Team Sheets CSVs; future seasons use the exact Selection Sunday daily resume snapshot.",
  aq_source = "Each tournament Wikipedia article: published Automatic qualifiers table; raw HTML cached by year in historical/raw/automatic_qualifiers_YYYY.html.",
  raw_directory = "data/bracketology/historical/raw/",
  processed_directory = "data/bracketology/historical/processed/",
  model_directory = "data/bracketology/model/",
  feature_columns = feature_columns,
  seed_feature_columns = seed_feature_columns,
  selection_model = "Logistic regression trained on non-AQ teams; target is selected for the tournament, using all 24 résumé features.",
  seed_model = "Linear regression trained on selected teams with actual tournament seeds, using 19 features after removing KPI, SOR, BPI, KP, and TRK.",
  selection_training_rows = nrow(selection_training),
  seed_training_rows = nrow(seed_training),
  aq_counts = as.list(models$aq_counts),
  field_sizes = as.list(models$field_sizes)
)
jsonlite::write_json(meta, file.path(model_dir, "model_meta.json"),
                     auto_unbox = TRUE, pretty = TRUE)

message("============================================================")
message("HISTORICAL BRACKETOLOGY COMPLETE")
message("Processed years: ", paste(valid_years, collapse = ", "))
message("Processed CSVs: ", processed_dir)
message("Raw source files preserved: ", raw_dir)
message("Selection training rows: ", nrow(selection_training))
message("Seed training rows: ", nrow(seed_training))
message("Models saved: ", file.path(model_dir, "bracketology_models.rds"))
message("============================================================")
