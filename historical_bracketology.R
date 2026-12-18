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

packages <- c("dplyr", "readr", "stringr", "tibble", "jsonlite", "httr2", "pdftools")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing, dependencies = TRUE)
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
    "prairie view a and m" = "prairie view",
    "prairie view am" = "prairie view",
    "north ala" = "north alabama",
    "saint marys ca" = "saint marys",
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
    "long island" = "liu",
    "liu brooklyn campus" = "liu"
  )
  idx <- match(x, names(aliases))
  x[!is.na(idx)] <- unname(aliases[idx[!is.na(idx)]])
  x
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
# 4. Conference tournament champions (automatic qualifier source)
# ---------------------------------------------------------------------------

# Use the canonical S3 endpoint. The legacy virtual-host URL
# fs.ncaa.org.s3.amazonaws.com presents a certificate whose SAN does not
# match that hostname in GitHub Actions' curl/OpenSSL stack.
aq_pdf_url <- paste0(
  "https://s3.amazonaws.com/fs.ncaa.org/Docs/stats/",
  "m_basketball_RB/DI_ConfHistory.pdf"
)
aq_pdf_file <- file.path(raw_dir, "ncaa_di_conference_history.pdf")

if (file.exists(aq_pdf_file) &&
    !identical(readBin(aq_pdf_file, "raw", n = 5L), charToRaw("%PDF-"))) {
  warning("Cached NCAA conference-history file is not a PDF; replacing it.")
  unlink(aq_pdf_file)
}

if (!file.exists(aq_pdf_file)) {
  message("Downloading NCAA Division I conference-history record book...")
  resp <- httr2::request(aq_pdf_url) |>
    httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  httr2::resp_check_status(resp)
  bytes <- httr2::resp_body_raw(resp)
  if (length(bytes) < 10000L ||
      !identical(bytes[seq_len(5L)], charToRaw("%PDF-"))) {
    stop("NCAA conference-history response was not a valid PDF. No source file was cached.")
  }
  write_raw_bytes(bytes, aq_pdf_file)
} else {
  message("Using cached NCAA conference-history PDF: ", aq_pdf_file)
}

extract_ncaa_conference_champions <- function(pdf_path, requested_years) {
  # pdf_text() flattens table columns inconsistently across NCAA PDF pages.
  # Rebuild each visual text row from word coordinates instead, preserving
  # Season / No. / Conference Tournament as one row before parsing.
  page_words <- pdftools::pdf_data(pdf_path)
  page_lines <- lapply(seq_along(page_words), function(page_num) {
    words <- page_words[[page_num]]
    if (!nrow(words)) return(character())
    words |>
      mutate(y_row = round(y, 1)) |>
      arrange(desc(y_row), x) |>
      group_by(y_row) |>
      summarise(line = str_squish(paste(text, collapse = " ")),
                .groups = "drop") |>
      arrange(desc(y_row)) |>
      pull(line)
  })

  in_d1 <- FALSE
  in_tournament <- FALSE
  current_conf <- NA_character_
  rows <- list()

  for (page_num in seq_along(page_lines)) {
    for (line in page_lines[[page_num]]) {
      z <- str_squish(gsub("[|]", " ", line))
      if (!nzchar(z)) next
      upper <- toupper(z)

      if (grepl("DIVISION I CONFERENCE CHAMPIONS HISTORY", upper, fixed = TRUE)) {
        in_d1 <- TRUE
        in_tournament <- FALSE
        next
      }
      if (grepl("DIVISION I CONFERENCE ALIGNMENT HISTORY", upper, fixed = TRUE) ||
          grepl("DIVISION I ALIGNMENT HISTORY", upper, fixed = TRUE)) {
        in_d1 <- FALSE
        in_tournament <- FALSE
        next
      }
      if (!in_d1) next

      # Conference names are not consistently formatted in the PDF's text
      # layer, so recognize the common suffixes without requiring uppercase.
      if (nchar(upper) < 100L &&
          grepl("(CONFERENCE|LEAGUE|ASSOCIATION)$", upper)) {
        current_conf <- str_trim(z)
        in_tournament <- FALSE
      }

      if (grepl("CONFERENCE TOURNAMENT", upper, fixed = TRUE)) {
        in_tournament <- TRUE
        next
      }
      if (grepl("REGULAR SEASON", upper, fixed = TRUE)) {
        in_tournament <- FALSE
        next
      }
      if (!in_tournament) next

      # Coordinate-reconstructed rows may have tabs or multiple spaces;
      # accept a dash in the conference-size column as NCAA prints it.
      m <- str_match(z, "^\\s*(20\\d{2})\\s+(?:\\d+|[-—])\\s+(.+?)\\s*$")
      if (is.na(m[1, 2])) next
      yr <- suppressWarnings(as.integer(m[1, 2]))
      champ <- str_trim(m[1, 3])
      if (!yr %in% requested_years ||
          grepl("not played|incomplete|canceled|cancelled|no champion",
                champ, ignore.case = TRUE)) next

      champ <- str_trim(gsub("^[*†$]+|[*†$]+$", "", champ))
      teams <- str_trim(unlist(str_split(champ, "\\s*/\\s*"), use.names = FALSE))
      teams <- teams[nzchar(teams)]
      if (!length(teams)) next

      rows[[length(rows) + 1L]] <- tibble(
        tournament_year = yr,
        conference = current_conf,
        conference_champion = teams,
        champion_key = team_key(teams),
        source_page = page_num
      )
    }
  }

  result <- bind_rows(rows) |>
    filter(!is.na(champion_key), nzchar(champion_key)) |>
    distinct(tournament_year, champion_key, .keep_all = TRUE)

  if (!nrow(result)) {
    stop("Could not parse conference tournament champions from the cached NCAA PDF. ",
         "The PDF and all original Team Sheets remain in historical/raw/.")
  }
  for (yr in requested_years) {
    n <- sum(result$tournament_year == yr)
    if (n < 30L || n > 33L) {
      diagnostic <- result |>
        filter(tournament_year == yr) |>
        select(conference, conference_champion, source_page)
      diagnostic_path <- file.path(raw_dir, paste0("aq_parser_diagnostic_", yr, ".csv"))
      readr::write_csv(diagnostic, diagnostic_path)
      stop("NCAA PDF parser found ", n, " unique conference tournament champions for ",
           yr, " (expected roughly 31-32). Parsed rows were saved to ",
           diagnostic_path, ". The cached PDF is reused on the next run.")
    }
  }
  result
}

# Explicit historical exceptions where the conference tournament champion
# could not receive the NCAA bid because of Division I reclassification.
override_file <- file.path(processed_dir, "aq_overrides.csv")
if (!file.exists(override_file)) {
  defaults <- tibble(
    tournament_year = c(2022L, 2023L),
    conference_champion = c("Bellarmine", "Merrimack"),
    aq_team = c("Jacksonville State", "Fairleigh Dickinson"),
    reason = c(
      "Bellarmine was ineligible during its Division I reclassification; Jacksonville State received the ASUN AQ.",
      "Merrimack was ineligible during its Division I reclassification; Fairleigh Dickinson received the NEC AQ."
    )
  )
  write_csv_atomic(defaults, override_file)
}

overrides <- readr::read_csv(
  override_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
required_override_cols <- c("tournament_year", "conference_champion", "aq_team", "reason")
if (length(setdiff(required_override_cols, names(overrides)))) {
  stop("processed/aq_overrides.csv must contain: ",
       paste(required_override_cols, collapse = ", "))
}
overrides <- overrides |>
  mutate(
    tournament_year = as.integer(tournament_year),
    champion_key = team_key(conference_champion),
    aq_team_key = team_key(aq_team)
  )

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
# 6. Build / append processed season data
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

  champions_all <- extract_ncaa_conference_champions(aq_pdf_file, yr)
  champs <- champions_all |> filter(tournament_year == yr)
  if (!nrow(champs)) stop("No NCAA conference tournament champions parsed for ", yr, ".")

  champs <- champs |>
    left_join(
      overrides |> filter(tournament_year == yr) |>
        select(champion_key, override_aq_team = aq_team,
               override_aq_key = aq_team_key, override_reason = reason),
      by = "champion_key"
    ) |>
    mutate(
      aq_team = if_else(!is.na(override_aq_team) & nzchar(override_aq_team),
                        override_aq_team, conference_champion),
      aq_team_key = if_else(!is.na(override_aq_key) & nzchar(override_aq_key),
                            override_aq_key, champion_key),
      is_override = !is.na(override_aq_key) & nzchar(override_aq_key)
    )

  if (anyDuplicated(champs$aq_team_key)) {
    stop("Duplicate AQ recipients for ", yr, ". Review conference source and aq_overrides.csv.")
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
                        aq_team, is_override, override_reason, source_page),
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
for (feature in feature_columns) {
  if (!feature %in% names(historical)) historical[[feature]] <- NA_real_
  historical[[feature]] <- parse_num(historical[[feature]])
}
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
  stats::reformulate(feature_columns, response = "seed"),
  data = seed_training
)
if (any(!is.finite(stats::coef(seed_model)))) stop("Seed model has non-finite coefficients.")

write_csv_atomic(historical, file.path(processed_dir, "training_data.csv"))

models <- list(
  selection_model = selection_model,
  seed_model = seed_model,
  feature_columns = feature_columns,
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
  aq_source = aq_pdf_url,
  raw_directory = "data/bracketology/historical/raw/",
  processed_directory = "data/bracketology/historical/processed/",
  model_directory = "data/bracketology/model/",
  feature_columns = feature_columns,
  selection_model = "Logistic regression trained on non-AQ teams; target is selected for the tournament.",
  seed_model = "Linear regression trained on selected teams with actual tournament seeds.",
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
