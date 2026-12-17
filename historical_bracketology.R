# Historical NCAA bracketology data and model training.
#
# Data architecture:
#   raw/       Untouched CBBData Selection Sunday resumes and NCAA conference-history PDF.
#   processed/ AQ labels, selection labels, cleaned features, training data.
#   model/     Selection and seeding models.
#
# IMPORTANT:
#   - Each CBBData season's Selection Sunday resume is downloaded only when its raw CSV is missing.
#   - The raw CSV is written immediately after the function returns.
#   - All seasons are downloaded/cached BEFORE AQ parsing or model training.
#   - Processing is rebuilt from raw files on every run, so fixes do not
#     require another CBBData request.
#   - Set REFRESH_TORVIK=TRUE only when you intentionally want new raw files.
#   - Set REFRESH_AQ_SOURCE=TRUE only to refresh the cached NCAA conference-history PDF.
#
# This script intentionally has no schedule. Run it manually / annually in June.

options(stringsAsFactors = FALSE)

# ---------------------------------------------------------------------------
# 1. Packages
# ---------------------------------------------------------------------------

cran_packages <- c(
  "dplyr", "readr", "stringr", "purrr", "tibble", "jsonlite",
  "httr2", "pdftools", "remotes"
)

missing_packages <- cran_packages[
  !vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing_packages, dependencies = TRUE)
}

if (!requireNamespace("cbbdata", quietly = TRUE)) {
  if (!requireNamespace("remotes", quietly = TRUE)) {
    install.packages("remotes", repos = "https://cloud.r-project.org")
  }
  remotes::install_github(
    "andreweatherman/cbbdata",
    dependencies = TRUE,
    upgrade = "never"
  )
}

required_packages <- c(cran_packages, "cbbdata")
still_missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(still_missing)) {
  stop(
    "Could not install required packages: ",
    paste(still_missing, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(purrr)
  library(tibble)
})

# ---------------------------------------------------------------------------
# 2. Paths, years, and cache controls
# ---------------------------------------------------------------------------

root_dir <- "data/bracketology"
raw_dir <- file.path(root_dir, "raw")
processed_dir <- file.path(root_dir, "processed")
model_dir <- file.path(root_dir, "model")

dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

# Tournament years are named by the calendar year in which the tournament
# is played. June or later means the current calendar year's tournament has
# finished; before June, use the prior completed tournament year.
current_year <- as.integer(format(Sys.Date(), "%Y"))
current_month <- as.integer(format(Sys.Date(), "%m"))
latest_completed_year <- if (current_month >= 6L) current_year else current_year - 1L

years <- seq.int(2019L, latest_completed_year)
years <- years[years != 2020L]

if (!length(years)) {
  stop("No completed tournament seasons are available to process.")
}

# Selection Sunday snapshots are used to compute conference records. Add the
# official date here when a new completed season is added to the backfill.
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
missing_selection_dates <- setdiff(as.character(years), names(selection_sunday_dates))
if (length(missing_selection_dates)) {
  stop(
    "Add the official Selection Sunday date(s) to selection_sunday_dates before ",
    "running historical backfill for: ",
    paste(missing_selection_dates, collapse = ", "),
    ". No data requests have been made."
  )
}

refresh_torvik <- identical(
  toupper(Sys.getenv("REFRESH_TORVIK", "FALSE")), "TRUE"
)

message("Historical tournament years: ", paste(years, collapse = ", "))
refresh_aq_source <- identical(toupper(Sys.getenv("REFRESH_AQ_SOURCE", "FALSE")), "TRUE")
message("Refresh Torvik raw files: ", refresh_torvik)
message("Refresh NCAA AQ source: ", refresh_aq_source)

# ---------------------------------------------------------------------------
# 3. Small utilities
# ---------------------------------------------------------------------------

replace_file_atomic <- function(temp_path, path) {
  # Windows file.rename() does not replace an existing destination. Move the
  # old file aside first, then restore it if installing the new file fails.
  backup_path <- paste0(path, ".bak")
  had_old <- file.exists(path)

  if (file.exists(backup_path)) unlink(backup_path)
  if (had_old && !file.rename(path, backup_path)) {
    if (file.exists(temp_path)) unlink(temp_path)
    stop("Could not move existing file aside before replacement: ", path,
         call. = FALSE)
  }

  if (!file.rename(temp_path, path)) {
    if (file.exists(temp_path)) unlink(temp_path)
    if (had_old && file.exists(backup_path)) {
      file.rename(backup_path, path)
    }
    stop("Could not finalize file: ", path, call. = FALSE)
  }

  if (file.exists(backup_path)) unlink(backup_path)
  invisible(path)
}

write_csv_atomic <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp_path <- paste0(path, ".tmp")
  readr::write_csv(x, temp_path, na = "")
  replace_file_atomic(temp_path, path)
}

write_binary_atomic <- function(bytes, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp_path <- paste0(path, ".tmp")
  con <- file(temp_path, open = "wb")
  writeBin(bytes, con)
  close(con)
  replace_file_atomic(temp_path, path)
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
    "college of charleston" = "college of charleston",
    "east tennessee state" = "etsu",
    "east tennessee st" = "etsu",
    "unc greensboro" = "unc greensboro",
    "saint josephs" = "st josephs",
    "saint joseph" = "st joseph",
    "mount saint marys" = "mount st marys",
    "mount st mary s" = "mount st marys",
    "st francis pa" = "saint francis pa",
    "st francis pennsylvania" = "saint francis pa",
    "southern miss" = "southern miss",
    "southeast missouri state" = "se missouri st",
    "southeastern louisiana" = "se louisiana",
    "texas a m corpus christi" = "texas am corpus christi",
    "texas am corpus christi" = "texas am corpus christi",
    "uc santa barbara" = "uc santa barbara",
    "unc wilmington" = "unc wilmington",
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
# 4. Download/cache ALL raw Torvik Selection Sunday resumes FIRST
# ---------------------------------------------------------------------------

# Do not move AQ processing or model training above this section.
# Every successful CBBData response is saved before any later processing.
for (yr in years) {
  raw_file <- file.path(raw_dir, paste0("torvik_resumes_", yr, ".csv"))

  if (file.exists(raw_file) && !refresh_torvik) {
    message("Using cached raw Torvik Selection Sunday resume for ", yr, ": ", raw_file)
    next
  }

  message("Downloading CBBData Selection Sunday Torvik resumes for ", yr, "...")
  raw_sheet <- tryCatch(
    cbbdata::cbd_torvik_resume_database(n = 500, min_year = yr, max_year = yr),
    error = function(e) {
      stop(
        "CBBData Selection Sunday resume retrieval failed for ", yr, ": ",
        conditionMessage(e),
        ". No response was returned, so no raw file could be saved.",
        call. = FALSE
      )
    }
  )

  # CRITICAL CACHE RULE:
  # Persist the function's returned data frame immediately, before changing
  # column names, checking the schema, parsing records, matching AQs, or
  # fitting models. If any of those later steps fail, the original response
  # is already on disk and the next run will reuse it without another call.
  raw_sheet <- as.data.frame(raw_sheet, stringsAsFactors = FALSE)
  if (ncol(raw_sheet) == 0L) {
    stop(
      "CBBData returned an object with no columns for ", yr,
      "; it cannot be represented as a raw CSV.",
      call. = FALSE
    )
  }

  # Even a zero-row response is cached before we reject it. That way, a
  # transient/partial response is visible for inspection and never triggers
  # an accidental repeat request on the next run. Set REFRESH_TORVIK=TRUE
  # only when deliberately replacing a cached response.
  write_csv_atomic(raw_sheet, raw_file)
  message(
    "RAW SELECTION SUNDAY RESUME SAVED immediately for ", yr, " (", nrow(raw_sheet),
    " rows, ", ncol(raw_sheet), " columns): ", raw_file
  )

  # Validation happens ONLY after the raw response has been saved.
  if (nrow(raw_sheet) == 0L) {
    stop(
      "CBBData returned zero rows for ", yr,
      ". The raw CSV has already been saved at ", raw_file,
      ". Inspect it or set REFRESH_TORVIK=TRUE to deliberately retry.",
      call. = FALSE
    )
  }

  checked_sheet <- raw_sheet
  names(checked_sheet) <- tolower(names(checked_sheet))
  # Validate only the basic row identity here. The resume database's exact
  # quadrant/seed header variants are normalized in the cached-file parser.
  has_resume_schema <- "team" %in% names(checked_sheet)
  if (nrow(checked_sheet) < 300L || !has_resume_schema) {
    stop(
      "Cached Torvik response for ", yr, " has an unexpected schema (",
      nrow(checked_sheet), " rows; columns: ",
      paste(names(checked_sheet), collapse = ", "),
      "). The raw CSV has already been saved at ", raw_file,
      ". Fix the processing code and rerun; this season will NOT be downloaded again.",
      call. = FALSE
    )
  }

  # This is the CBBData Selection Sunday resume database, cached exactly once
  # per season. It provides the same resume-time perspective used for model
  # training rather than relying on a separately scraped team-sheet table.
}

# ---------------------------------------------------------------------------
# 5. Cache the NCAA's official Division I conference-history record book
# ---------------------------------------------------------------------------

# The PDF lists Division I conference tournament champions by season.
# It is cached separately from the Torvik sheets and is not a CBBData call.
aq_pdf_url <- paste0(
  "https://fs.ncaa.org.s3.amazonaws.com/Docs/stats/",
  "m_basketball_RB/DI_ConfHistory.pdf"
)
aq_pdf_file <- file.path(raw_dir, "ncaa_di_conference_history.pdf")

if (!file.exists(aq_pdf_file) || refresh_aq_source) {
  message("Downloading NCAA Division I conference-history PDF...")
  response <- httr2::request(aq_pdf_url) |>
    httr2::req_user_agent("Mozilla/5.0 (compatible; bracketology-research/1.0)") |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()

  httr2::resp_check_status(response)
  pdf_bytes <- httr2::resp_body_raw(response)

  if (length(pdf_bytes) < 10000L) {
    stop("NCAA conference-history PDF download was unexpectedly small.")
  }

  write_binary_atomic(pdf_bytes, aq_pdf_file)
  message("Saved raw NCAA conference-history PDF: ", aq_pdf_file)
} else {
  message("Using cached NCAA conference-history PDF: ", aq_pdf_file)
}

# ---------------------------------------------------------------------------
# 6. Read raw sheets and standardize the shared model features
# ---------------------------------------------------------------------------

standardize_torvik_resume <- function(path, yr) {
  x <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    progress = FALSE
  )
  names(x) <- tolower(names(x))

  column_alias <- function(candidates, label, required = TRUE) {
    found <- candidates[candidates %in% names(x)]
    if (!length(found)) {
      if (required) {
        stop("Raw Selection Sunday resume ", yr, " is missing ", label,
             ". Available columns: ", paste(names(x), collapse = ", "),
             ". Raw file is preserved.")
      }
      return(NULL)
    }
    found[[1]]
  }

  value_num <- function(candidates) {
    col <- column_alias(candidates, candidates[[1]], required = FALSE)
    if (is.null(col)) return(rep(NA_real_, nrow(x)))
    suppressWarnings(readr::parse_number(as.character(x[[col]])))
  }

  make_record <- function(existing_candidates, win_candidates, loss_candidates) {
    existing <- column_alias(existing_candidates, "quadrant record", required = FALSE)
    if (!is.null(existing)) return(as.character(x[[existing]]))
    wins_col <- column_alias(win_candidates, "quadrant wins", required = FALSE)
    losses_col <- column_alias(loss_candidates, "quadrant losses", required = FALSE)
    if (is.null(wins_col) || is.null(losses_col)) return(rep(NA_character_, nrow(x)))
    wins <- suppressWarnings(readr::parse_number(as.character(x[[wins_col]])))
    losses <- suppressWarnings(readr::parse_number(as.character(x[[losses_col]])))
    ifelse(is.na(wins) | is.na(losses), NA_character_, paste0(wins, "-", losses))
  }

  team_col <- column_alias(c("team"), "team")
  seed_col <- column_alias(c("seed", "ncaa_seed", "tourney_seed"), "NCAA seed")
  net_col <- column_alias(c("net", "net_rk", "net_rank"), "NET rank")
  q1_col <- column_alias(c("q1_w", "q1w"), "Q1 wins", required = FALSE)
  q2_col <- column_alias(c("q2_w", "q2w"), "Q2 wins", required = FALSE)
  q34_loss_col <- column_alias(
    c("q3q4_l", "q3q4l", "q3_q4_l"), "combined Q3/Q4 losses", required = FALSE
  )
  q3_loss_col <- column_alias(c("q3_l", "q3l"), "Q3 losses", required = FALSE)
  q4_loss_col <- column_alias(c("q4_l", "q4l"), "Q4 losses", required = FALSE)
  conf_col <- column_alias(c("conf", "conference"), "conference")

  # Selection Sunday resume database and current_resume do not necessarily
  # expose every field in every season. Build the documented current_resume
  # schema and leave genuinely unavailable historical fields as NA.
  canonical <- tibble(
    seed = suppressWarnings(readr::parse_number(as.character(x[[seed_col]]))),
    team = trimws(as.character(x[[team_col]])),
    conf = as.character(x[[conf_col]]),
    barthag = value_num(c("barthag")),
    t_rank = value_num(c("t_rank", "rank", "barthag_rk")),
    net = suppressWarnings(readr::parse_number(as.character(x[[net_col]]))),
    elo = value_num(c("elo")),
    resume = value_num(c("resume")),
    wab_rk = value_num(c("wab_rk")),
    wab = value_num(c("wab")),
    quad1 = make_record(c("quad1", "q1"), c("q1_w", "q1w"), c("q1_l", "q1l")),
    quad2 = make_record(c("quad2", "q2"), c("q2_w", "q2w"), c("q2_l", "q2l")),
    quad3 = make_record(c("quad3", "q3"), c("q3_w", "q3w"), c("q3_l", "q3l")),
    quad4 = make_record(c("quad4", "q4"), c("q4_w", "q4w"), c("q4_l", "q4l")),
    adj_o = value_num(c("adj_o", "adjoe")),
    adj_o_rk = value_num(c("adj_o_rk", "adjoe_rk", "oe_rank")),
    adj_d = value_num(c("adj_d", "adjde")),
    adj_d_rk = value_num(c("adj_d_rk", "adjde_rk", "de_rank")),
    adj_t = value_num(c("adj_t", "adjt", "adj_tempo")),
    adj_t_rk = value_num(c("adj_t_rk", "adjt_rk", "tempo_rank"))
  )

  parse_pair <- function(z) {
    m <- stringr::str_match(as.character(z), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
    tibble(
      wins = suppressWarnings(as.numeric(m[, 2])),
      losses = suppressWarnings(as.numeric(m[, 3]))
    )
  }
  q1_pair <- parse_pair(canonical$quad1)
  q2_pair <- parse_pair(canonical$quad2)

  out <- canonical |>
    mutate(
      tournament_year = as.integer(yr),
      team_key = team_key(team),
      net_rank = net,
      q1_wins = if (!is.null(q1_col)) {
        ifelse(is.na(q1_pair$wins),
               suppressWarnings(readr::parse_number(as.character(x[[q1_col]]))),
               q1_pair$wins)
      } else q1_pair$wins,
      q2_wins = if (!is.null(q2_col)) {
        ifelse(is.na(q2_pair$wins),
               suppressWarnings(readr::parse_number(as.character(x[[q2_col]]))),
               q2_pair$wins)
      } else q2_pair$wins,
      q3q4_losses = if (!is.null(q34_loss_col)) {
        suppressWarnings(readr::parse_number(as.character(x[[q34_loss_col]])))
      } else if (!is.null(q3_loss_col) && !is.null(q4_loss_col)) {
        suppressWarnings(readr::parse_number(as.character(x[[q3_loss_col]]))) +
          suppressWarnings(readr::parse_number(as.character(x[[q4_loss_col]])))
      } else {
        q3_pair <- parse_pair(make_record(c("quad3", "q3"), c("q3_w", "q3w"), c("q3_l", "q3l")))
        q4_pair <- parse_pair(make_record(c("quad4", "q4"), c("q4_w", "q4w"), c("q4_l", "q4l")))
        q3_pair$losses + q4_pair$losses
      },
      conf_wins = NA_real_,
      conf_losses = NA_real_,
      proj_conf_wins = NA_real_,
      proj_conf_losses = NA_real_
    ) |>
    filter(
      !is.na(team), nzchar(team),
      !str_detect(team, regex("^first teams out$", ignore_case = TRUE)),
      !is.na(team_key), nzchar(team_key)
    ) |>
    mutate(
      selected = !is.na(seed) & seed >= 1 & seed <= 16,
      seed = if_else(selected, seed, NA_real_)
    )

  if (nrow(out) < 300L) stop("Torvik resume ", yr, " has fewer than 300 teams.")
  dupes <- out |> count(team_key) |> filter(n > 1L)
  if (nrow(dupes)) stop("Duplicate normalized team keys in ", yr, ": ",
                        paste(dupes$team_key, collapse = "; "))
  expected_field_size <- if (as.integer(yr) >= 2027L) 76L else 68L
  if (sum(out$selected) != expected_field_size) {
    stop("Torvik Selection Sunday resume ", yr, " identifies ",
         sum(out$selected), " seeded teams; expected ", expected_field_size, ".")
  }

  current_resume_columns <- c(
    "seed", "team", "conf", "barthag", "t_rank", "net", "elo", "resume",
    "wab_rk", "wab", "quad1", "quad2", "quad3", "quad4", "adj_o",
    "adj_o_rk", "adj_d", "adj_d_rk", "adj_t", "adj_t_rk"
  )
  schema_output <- out |>
    select(all_of(current_resume_columns), tournament_year,
           team_key, net_rank, q1_wins, q2_wins, q3q4_losses,
           conf_wins, conf_losses, proj_conf_wins, proj_conf_losses,
           selected)
  write_csv_atomic(
    schema_output,
    file.path(processed_dir, paste0("historical_resume_schema_", yr, ".csv"))
  )

  out
}
sheets <- setNames(
  lapply(years, function(yr) {
    standardize_torvik_resume(
      file.path(raw_dir, paste0("torvik_resumes_", yr, ".csv")),
      yr
    )
  }),
  as.character(years)
)

# ---------------------------------------------------------------------------
# 7. Parse AQ champions from the cached NCAA record book
# ---------------------------------------------------------------------------

extract_ncaa_conference_champions <- function(pdf_path, requested_years) {
  pages <- pdftools::pdf_text(pdf_path)
  in_division_one <- FALSE
  in_conference_tournament <- FALSE
  current_conference <- NA_character_
  rows <- list()

  for (page_num in seq_along(pages)) {
    page_lines <- unlist(
      strsplit(pages[[page_num]], "\n", fixed = TRUE),
      use.names = FALSE
    )

    for (line in page_lines) {
      # Normalize PDF text extraction across pdftools versions. The NCAA
      # tables are laid out as columns in the PDF; some extractors expose
      # vertical separators while others return whitespace-aligned columns.
      # Strip table pipes and Markdown-style decoration before parsing.
      z <- gsub("\\|", " ", line)
      z <- gsub("^[[:space:]#*]+|[[:space:]#*]+$", "", z)
      z <- stringr::str_squish(z)
      if (!nzchar(z)) next
      upper <- toupper(z)

      if (grepl("DIVISION I CONFERENCE CHAMPIONS HISTORY", upper, fixed = TRUE)) {
        in_division_one <- TRUE
        in_conference_tournament <- FALSE
        next
      }

      if (grepl("DIVISION I CONFERENCE ALIGNMENT HISTORY", upper, fixed = TRUE)) {
        in_division_one <- FALSE
        in_conference_tournament <- FALSE
        next
      }

      if (!in_division_one) next

      # Conference headings include CONFERENCE, LEAGUE, and ASSOCIATION names.\n      # The NCAA renamed the CAA to Coastal Athletic Association, so ASSOCIATION\n      # must be recognized or its champions would inherit the prior conference.
      heading_text <- gsub("[[:space:]]+", " ", upper)
      heading_text <- stringr::str_trim(heading_text)
      if (
        nchar(heading_text) < 90L &&
        (
          grepl("^[A-Z0-9 .&'()/’-]+ (CONFERENCE|LEAGUE|ASSOCIATION)$", heading_text) ||
          grepl("^CONFERENCE [A-Z0-9 .&'()/’-]+$", heading_text)
        )
      ) {
        current_conference <- stringr::str_to_title(stringr::str_to_lower(z))
        in_conference_tournament <- FALSE
      }

      if (grepl("CONFERENCE TOURNAMENT", upper, fixed = TRUE)) {
        in_conference_tournament <- TRUE
        next
      }

      if (grepl("REGULAR SEASON", upper, fixed = TRUE)) {
        in_conference_tournament <- FALSE
        next
      }

      if (!in_conference_tournament) next

      # NCAA PDF table rows are: season, number of teams, tournament champion.
      # The dash variant is allowed for a "not played" entry; those are removed.
      m <- stringr::str_match(
        z,
        "^\\s*(20\\d{2})\\s+(?:\\d+|[-—])\\s+(.+?)\\s*$"
      )

      if (is.na(m[1, 2])) next

      season <- suppressWarnings(as.integer(m[1, 2]))
      champion_text <- stringr::str_trim(m[1, 3])

      if (!season %in% requested_years) next
      if (grepl(
        "not played|incomplete|canceled|cancelled|no champion",
        champion_text,
        ignore.case = TRUE
      )) next

      champion_text <- gsub("^[*†$]+", "", champion_text)
      champion_text <- gsub("[*†$]+$", "", champion_text)
      champion_text <- stringr::str_trim(champion_text)

      # A slash denotes multiple co-champions, if present in the source table.
      champions <- unlist(
        stringr::str_split(champion_text, "\\s*/\\s*"),
        use.names = FALSE
      )
      champions <- stringr::str_trim(champions)
      champions <- champions[nzchar(champions)]

      if (!length(champions)) next

      rows[[length(rows) + 1L]] <- tibble(
        tournament_year = season,
        conference = current_conference,
        conference_champion = champions,
        champion_key = team_key(champions),
        source_page = page_num
      )
    }
  }

  result <- bind_rows(rows) |>
    filter(!is.na(champion_key), nzchar(champion_key)) |>
    distinct(tournament_year, conference, champion_key, .keep_all = TRUE)

  if (!nrow(result)) {
    stop(
      "Could not extract any conference tournament champions from the cached ",
      "NCAA PDF. The PDF and all Torvik raw files are preserved. Fix the parser ",
      "and rerun; do not redownload the Torvik sheets."
    )
  }

  for (yr in requested_years) {
    n <- sum(result$tournament_year == yr)
    if (n < 30L || n > 33L) {
      stop(
        "NCAA PDF parser found ", n, " conference tournament champions for ",
        yr, "; expected roughly 31-32. The raw PDF and Torvik files are ",
        "preserved. Review the parser before training."
      )
    }
  }

  result
}

aq_champions <- extract_ncaa_conference_champions(aq_pdf_file, years)

# Historical ineligible-champion exceptions:
# Bellarmine won the 2022 ASUN tournament but was ineligible for the NCAA
# tournament, so Jacksonville State received the automatic bid.
# This CSV is created once and can be edited to add future exceptions.
override_file <- file.path(processed_dir, "aq_overrides.csv")
if (!file.exists(override_file)) {
  default_overrides <- tibble(
    tournament_year = c(2022L, 2023L),
    conference_champion = c("Bellarmine", "Merrimack"),
    aq_team = c("Jacksonville State", "Fairleigh Dickinson"),
    reason = c(
      paste(
        "Bellarmine won the ASUN tournament but was ineligible during",
        "its Division I reclassification; Jacksonville State received the AQ."
      ),
      paste(
        "Merrimack won the 2023 NEC tournament but was ineligible during",
        "its Division I reclassification; Fairleigh Dickinson received the AQ."
      )
    )
  )
  write_csv_atomic(default_overrides, override_file)
}

overrides <- readr::read_csv(
  override_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)

if (nrow(overrides)) {
  required_override_cols <- c(
    "tournament_year", "conference_champion", "aq_team", "reason"
  )
  missing_override_cols <- setdiff(required_override_cols, names(overrides))
  if (length(missing_override_cols)) {
    stop(
      "AQ override file is missing columns: ",
      paste(missing_override_cols, collapse = ", ")
    )
  }

  overrides <- overrides |>
    mutate(
      tournament_year = as.integer(tournament_year),
      champion_key = team_key(conference_champion),
      aq_team_key = team_key(aq_team)
    )
} else {
  overrides <- tibble(
    tournament_year = integer(),
    conference_champion = character(),
    aq_team = character(),
    reason = character(),
    champion_key = character(),
    aq_team_key = character()
  )
}

# Historical AQ counts are used as a parser audit, not to manufacture labels.
# Later seasons are validated against the count actually present in the NCAA
# source because conference membership can change over time.
known_aq_counts <- c(
  "2019" = 32L,
  "2021" = 31L,
  "2022" = 32L,
  "2023" = 32L,
  "2024" = 32L,
  "2025" = 31L,
  "2026" = 31L,
  "2027" = 32L
)

# ---------------------------------------------------------------------------
# 8. Match champions to the seeded field and label AQ / at-large / not selected
# ---------------------------------------------------------------------------

processed_by_year <- list()

for (yr in years) {
  ys <- as.character(yr)
  sheet <- sheets[[ys]]
  champs <- aq_champions |> filter(tournament_year == yr)

  if (!nrow(champs)) {
    stop("No BartTorvik conference tournament champion rows found for ", yr, ".")
  }
  expected_field_size <- if (yr >= 2027L) 76L else 68L

  # Apply only explicit exceptions. If a champion is absent from the selected
  # field and no override exists, stop rather than guessing the AQ recipient.
  champs <- champs |>
    left_join(
      overrides |>
        filter(tournament_year == yr) |>
        select(champion_key, override_aq_team = aq_team,
               override_aq_key = aq_team_key, override_reason = reason),
      by = "champion_key"
    ) |>
    mutate(
      aq_team = if_else(
        !is.na(override_aq_team) & nzchar(override_aq_team),
        override_aq_team,
        conference_champion
      ),
      aq_team_key = if_else(
        !is.na(override_aq_key) & nzchar(override_aq_key),
        override_aq_key,
        champion_key
      ),
      is_override = !is.na(override_aq_key) & nzchar(override_aq_key)
    )

  # Each conference contributes one AQ. Duplicate AQ teams are invalid.
  if (anyDuplicated(champs$aq_team_key)) {
    dup <- champs |> count(aq_team_key) |> filter(n > 1L)
    stop(
      "Duplicate AQ recipients in ", yr, ": ",
      paste(dup$aq_team_key, collapse = "; "),
      ". Review the NCAA source or AQ overrides."
    )
  }

  aq_match <- match(champs$aq_team_key, sheet$team_key)
  missing_aq <- is.na(aq_match)
  if (any(missing_aq)) {
    stop(
      "Could not match AQ recipient(s) to the Torvik Selection Sunday resume for ", yr,
      ": ", paste(champs$aq_team[missing_aq], collapse = "; "),
      ". Add an explicit team-name alias or AQ override. Raw data is preserved."
    )
  }

  not_selected_aq <- !sheet$selected[aq_match]
  if (any(not_selected_aq)) {
    bad <- champs[not_selected_aq, , drop = FALSE]
    stop(
      "AQ recipient(s) are not among the ", expected_field_size, " seeded teams for ", yr, ": ",
      paste(bad$aq_team, collapse = "; "),
      ". Do not guess a replacement. Add/correct an AQ override."
    )
  }

  aq_count <- nrow(champs)
  if (aq_count < 30L || aq_count > 33L) {
    stop("Unreasonable AQ count for ", yr, ": ", aq_count, ".")
  }
  if (ys %in% names(known_aq_counts) &&
      aq_count != unname(known_aq_counts[[ys]])) {
    stop(
      "AQ count for ", yr, " is ", aq_count, "; expected ",
      unname(known_aq_counts[[ys]]),
      ". Check the NCAA PDF parser / AQ overrides before training."
    )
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
      is_aq = selected & !is.na(aq_team),
      selection_type = case_when(
        !selected ~ "Not_Selected",
        is_aq ~ "AQ",
        TRUE ~ "At_Large"
      ),
      selected = as.integer(selected),
      is_aq = as.integer(is_aq),
      tournament_year = as.integer(tournament_year)
    ) |>
    arrange(desc(selected), seed, net_rank)

  if (sum(processed$selected) != expected_field_size) {
    stop("Selected-team count failed for ", yr, ": expected ", expected_field_size, ".")
  }
  if (sum(processed$is_aq) != aq_count) {
    stop("AQ labels did not reconcile for ", yr, ".")
  }
  if (sum(processed$selected == 1L & processed$is_aq == 0L) != expected_field_size - aq_count) {
    stop("At-large count did not reconcile for ", yr, ".")
  }

  # Save processed season and AQ audit as soon as that season validates.
  write_csv_atomic(
    processed,
    file.path(processed_dir, paste0("bracketology_", yr, ".csv"))
  )

  aq_audit <- champs |>
    transmute(
      tournament_year,
      conference,
      conference_champion,
      aq_team,
      is_override,
      override_reason,
      source_page
    )
  write_csv_atomic(
    aq_audit,
    file.path(processed_dir, paste0("aq_champions_", yr, ".csv"))
  )

  processed_by_year[[ys]] <- processed

  message(
    "Validated ", yr, ": ", nrow(processed), " teams; ",
    sum(processed$is_aq), " AQs; ",
    sum(processed$selected == 1L & processed$is_aq == 0L),
    " at-large; ",
    sum(processed$selected == 0L), " not selected."
  )
}

# ---------------------------------------------------------------------------
# 9. Build training data and fit the two models
# ---------------------------------------------------------------------------

historical <- bind_rows(processed_by_year) |>
  arrange(tournament_year, net_rank)

# These features are intentionally shared with mbb_bracket.R's current-resume
# data, so the daily script can use the fitted models without a schema change.
feature_columns <- c(
  "net_rank", "q1_wins", "q2_wins", "q3q4_losses",
  "t_rank", "barthag", "adj_o", "adj_d", "adj_t", "wab"
)

for (feature in feature_columns) {
  historical[[feature]] <- suppressWarnings(as.numeric(historical[[feature]]))
}

impute_values <- vapply(feature_columns, function(feature) {
  value <- median(historical[[feature]], na.rm = TRUE)
  if (!is.finite(value)) 0 else value
}, numeric(1))

for (feature in feature_columns) {
  historical[[feature]][is.na(historical[[feature]])] <- impute_values[[feature]]
}

# Stage 1: train selection only on teams that did NOT receive an AQ.
selection_training <- historical |>
  filter(is_aq == 0L) |>
  mutate(selected = as.integer(selected))

if (
  nrow(selection_training) < 1500L ||
  length(unique(selection_training$selected)) != 2L
) {
  stop("Insufficient non-AQ selection training data.")
}

selection_model <- stats::glm(
  stats::reformulate(feature_columns, response = "selected"),
  data = selection_training,
  family = stats::binomial(),
  control = stats::glm.control(maxit = 200)
)

if (!isTRUE(selection_model$converged)) {
  stop("At-large selection model did not converge.")
}
if (any(!is.finite(stats::coef(selection_model)))) {
  stop("At-large selection model contains non-finite coefficients.")
}

# Stage 2: train seed prediction only on the actual tournament field
# (68 teams through 2026; 76 teams beginning in 2027).
seed_training <- historical |>
  filter(selected == 1L, !is.na(seed))

expected_seed_rows <- sum(ifelse(years >= 2027L, 76L, 68L))
if (nrow(seed_training) != expected_seed_rows) {
  stop(
    "Seed training has ", nrow(seed_training),
    " rows; expected ", expected_seed_rows, "."
  )
}

seed_model <- stats::lm(
  stats::reformulate(feature_columns, response = "seed"),
  data = seed_training
)

if (any(!is.finite(stats::coef(seed_model)))) {
  stop("Seed model contains non-finite coefficients.")
}

# Save combined training data and both models only after all seasons validate.
write_csv_atomic(
  historical,
  file.path(processed_dir, "training_data.csv")
)

models <- list(
  selection_model = selection_model,
  seed_model = seed_model,
  feature_columns = feature_columns,
  impute_values = impute_values,
  historical_years = years,
  field_sizes = setNames(ifelse(years >= 2027L, 76L, 68L), years),
  aq_counts = vapply(processed_by_year, function(x) sum(x$is_aq), integer(1)),
  selection_training_rows = nrow(selection_training),
  selection_training_at_large = sum(selection_training$selected == 1L),
  selection_training_not_selected = sum(selection_training$selected == 0L),
  seed_training_rows = nrow(seed_training)
)

saveRDS(models, file.path(model_dir, "bracketology_models.rds"))

model_meta <- list(
  trained_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
  historical_years = as.integer(years),
  excluded_year = 2020L,
  raw_torvik_source = "cbbdata::cbd_torvik_resume_database(n=500, min_year=year, max_year=year)",
  aq_source = aq_pdf_url,
  raw_torvik_files = paste0("raw/torvik_resumes_", years, ".csv"),
  raw_aq_source_file = "raw/ncaa_di_conference_history.pdf",
  processed_directory = "processed/",
  aq_method = paste(
    "NCAA Division I conference tournament champions, matched to the",
    "season-appropriate selected teams in the CBBData Selection Sunday resume database; explicit overrides",
    "are stored in processed/aq_overrides.csv."
  ),
  selection_model = "Logistic regression; AQ teams excluded from training.",
  seed_model = "Linear regression; actual seeded tournament teams only.",
  feature_columns = feature_columns,
  selection_training_rows = nrow(selection_training),
  selected_non_aq = sum(selection_training$selected == 1L),
  not_selected_non_aq = sum(selection_training$selected == 0L),
  seed_training_rows = nrow(seed_training),
  aq_counts = as.list(models$aq_counts),
  field_sizes = as.list(models$field_sizes)
)

jsonlite::write_json(
  model_meta,
  file.path(model_dir, "model_meta.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

message("------------------------------------------------------------")
message("HISTORICAL BRACKETOLOGY COMPLETE")
message("Years: ", paste(years, collapse = ", "))
message("Selection training rows: ", nrow(selection_training))
message("Selected non-AQs: ", sum(selection_training$selected == 1L))
message("Not selected: ", sum(selection_training$selected == 0L))
message("Seed training rows: ", nrow(seed_training))
message("Models saved: ", file.path(model_dir, "bracketology_models.rds"))
message("Raw files were preserved in: ", raw_dir)
message("------------------------------------------------------------")
