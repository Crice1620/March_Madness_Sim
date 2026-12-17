# Historical NCAA bracketology data and model training.
#
# Data architecture:
#   raw/       Untouched CBBData Selection Sunday resume downloads and NCAA source PDF.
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
#   - Set REFRESH_TORVIK=TRUE only to refresh cached CBBData source files.
#
# This script intentionally has no schedule. Run it manually / annually in June.

options(stringsAsFactors = FALSE)

# ---------------------------------------------------------------------------
# 1. Packages
# ---------------------------------------------------------------------------

cran_packages <- c(
  "dplyr", "readr", "stringr", "purrr", "tibble", "jsonlite",
  "remotes"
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

# The daily ratings archive and game-stats endpoints require a CBBData API key.
# cbd_login() can populate it from CBD_USER/CBD_PW without interactive prompts.
if (!nzchar(Sys.getenv("CBD_API_KEY"))) {
  has_login <- nzchar(Sys.getenv("CBD_USER")) && nzchar(Sys.getenv("CBD_PW"))
  if (!has_login) {
    stop(
      "CBBData API authentication is missing. Set CBD_API_KEY or both ",
      "CBD_USER and CBD_PW in your .Renviron before running historical backfill.",
      call. = FALSE
    )
  }
  cbbdata::cbd_login()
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

refresh_torvik <- identical(
  toupper(Sys.getenv("REFRESH_TORVIK", "FALSE")), "TRUE"
)
refresh_aq_source <- identical(
  toupper(Sys.getenv("REFRESH_AQ_SOURCE", "FALSE")), "TRUE"
)

message("Historical tournament years: ", paste(years, collapse = ", "))
message("Refresh Torvik raw files: ", refresh_torvik)
message("Refresh NCAA AQ source PDF: ", refresh_aq_source)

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
  if (
    nrow(checked_sheet) < 300L ||
    !all(c("team", "year", "seed", "net", "q1_w", "q2_w", "q3q4_l") %in% names(checked_sheet))
  ) {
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

# Cache the daily ratings archive and game-level results for each historical
# season. These enrich the Selection Sunday resume with same-day BARTHAG,
# adjusted efficiencies, WAB, projected conference record, and actual
# conference record. Raw API responses are persisted before processing.
selection_sunday_dates <- c(
  "2019" = "2019-03-17",
  "2021" = "2021-03-14",
  "2022" = "2022-03-13",
  "2023" = "2023-03-12",
  "2024" = "2024-03-17",
  "2025" = "2025-03-16",
  "2026" = "2026-03-15"
)

for (yr in years) {
  date_tag <- gsub("-", "", unname(selection_sunday_dates[as.character(yr)]))
  if (is.na(date_tag) || !nzchar(date_tag)) {
    stop("Missing Selection Sunday date for historical year ", yr, ".")
  }

  archive_file <- file.path(raw_dir, paste0("torvik_ratings_archive_", yr, ".csv"))
  if (!file.exists(archive_file) || refresh_torvik) {
    message("Downloading CBBData daily ratings archive for ", yr, "...")
    archive_raw <- cbbdata::cbd_torvik_ratings_archive(year = yr)
    archive_raw <- as.data.frame(archive_raw, stringsAsFactors = FALSE)
    if (ncol(archive_raw) == 0L) {
      stop("CBBData ratings archive returned no columns for ", yr, ".")
    }
    write_csv_atomic(archive_raw, archive_file)
    message("Saved raw ratings archive immediately: ", archive_file)
  } else {
    message("Using cached raw ratings archive for ", yr, ": ", archive_file)
  }

  games_file <- file.path(raw_dir, paste0("torvik_game_stats_", yr, ".csv"))
  if (!file.exists(games_file) || refresh_torvik) {
    message("Downloading CBBData game stats for ", yr, "...")
    games_raw <- cbbdata::cbd_torvik_game_stats(year = yr)
    games_raw <- as.data.frame(games_raw, stringsAsFactors = FALSE)
    if (ncol(games_raw) == 0L) {
      stop("CBBData game stats returned no columns for ", yr, ".")
    }
    write_csv_atomic(games_raw, games_file)
    message("Saved raw game stats immediately: ", games_file)
  } else {
    message("Using cached raw game stats for ", yr, ": ", games_file)
  }
}

# ---------------------------------------------------------------------------
# 5. Historical AQ source
# ---------------------------------------------------------------------------

# Automatic qualifiers are derived from the same cached CBBData game-level
# results used to calculate conference records. This avoids a fragile PDF
# text-layout parser and keeps the raw source reproducible by season.

# ---------------------------------------------------------------------------
# 6. Read raw sheets and standardize the shared model features
# ---------------------------------------------------------------------------

standardize_torvik_sheet <- function(path, yr) {
  x <- readr::read_csv(
    path,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    progress = FALSE
  )
  names(x) <- tolower(names(x))

  column_alias <- function(candidates, label) {
    found <- candidates[candidates %in% names(x)]
    if (!length(found)) {
      stop("Raw Selection Sunday resume ", yr, " is missing ", label,
           ". Available columns: ", paste(names(x), collapse = ", "),
           ". Raw file is preserved.")
    }
    found[[1]]
  }
  team_col <- column_alias(c("team"), "team")
  seed_col <- column_alias(c("seed"), "seed")
  net_col <- column_alias(c("net"), "NET rank")
  q1_col <- column_alias(c("q1_w", "q1w"), "Q1 wins")
  q2_col <- column_alias(c("q2_w", "q2w"), "Q2 wins")
  q34_loss_col <- column_alias(c("q3q4_l", "q3q4l", "q3_q4_l"), "combined Q3/Q4 losses")
  if (length(missing)) {
    stop(
      "Raw Selection Sunday resume ", yr, " is missing columns: ",
      paste(missing, collapse = ", "),
      ". Raw file is preserved; no additional CBBData request is needed.",
      call. = FALSE
    )
  }

  out <- tibble(
    tournament_year = as.integer(yr),
    team = trimws(as.character(x[[team_col]])),
    team_key = team_key(x[[team_col]]),
    seed = suppressWarnings(readr::parse_number(as.character(x[[seed_col]]))),
    net_rank = suppressWarnings(readr::parse_number(as.character(x[[net_col]]))),
    q1_wins = suppressWarnings(readr::parse_number(as.character(x[[q1_col]]))),
    q2_wins = suppressWarnings(readr::parse_number(as.character(x[[q2_col]]))),
    q3q4_losses = suppressWarnings(readr::parse_number(as.character(x[[q34_loss_col]])))
  ) |>
    filter(!is.na(team), nzchar(team), !is.na(team_key), nzchar(team_key)) |>
    mutate(
      selected = !is.na(seed) & seed >= 1 & seed <= 16,
      seed = if_else(selected, seed, NA_real_)
    )

  if (nrow(out) < 300L) {
    stop("Torvik Selection Sunday resume ", yr, " has only ", nrow(out),
         " teams; expected a full Division I team list. Raw file is preserved.")
  }
  dupes <- out |> count(team_key) |> filter(n > 1L)
  if (nrow(dupes)) {
    stop("Team-name normalization created duplicate keys in ", yr, ": ",
         paste(dupes$team_key, collapse = "; "),
         ". Add/fix an explicit alias. Raw file is preserved.")
  }
  selected_n <- sum(out$selected)
  if (selected_n != 68L) {
    stop("Torvik Selection Sunday resume ", yr, " identifies ", selected_n,
         " seeded tournament teams; expected 68. Raw file is preserved.")
  }

  selection_date <- as.Date(unname(selection_sunday_dates[as.character(yr)]))
  archive_path <- file.path(raw_dir, paste0("torvik_ratings_archive_", yr, ".csv"))
  archive <- readr::read_csv(
    archive_path, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
  names(archive) <- tolower(names(archive))
  archive_column <- function(candidates, label) {
    found <- candidates[candidates %in% names(archive)]
    if (!length(found)) {
      stop(
        "Historical ratings archive for ", yr, " is missing ", label,
        ". Expected one of: ", paste(candidates, collapse = ", "),
        ". Available columns: ", paste(names(archive), collapse = ", "),
        ". Raw archive is preserved; fix processing and rerun."
      )
    }
    found[[1]]
  }
  archive_date_col <- archive_column(c("date", "as_of_date", "snapshot_date"), "snapshot date")
  archive_team_col <- archive_column(c("team"), "team")
  archive_conf_col <- archive_column(c("conf"), "conference")
  archive_rank_col <- archive_column(c("rk", "rank", "barthag_rk"), "T-Rank")
  archive_barthag_col <- archive_column(c("barthag"), "BARTHAG")
  archive_adjo_col <- archive_column(c("adjoe", "adj_o"), "adjusted offense")
  archive_adjo_rank_col <- archive_column(c("oe_rank", "adj_o_rk"), "adjusted offense rank")
  archive_adjd_col <- archive_column(c("adjde", "adj_d"), "adjusted defense")
  archive_adjd_rank_col <- archive_column(c("de_rank", "adj_d_rk"), "adjusted defense rank")
  archive_adjt_col <- archive_column(c("adj_tempo", "adjt", "adj_t"), "adjusted tempo")
  archive_adjt_rank_col <- archive_column(c("adj_tempo_rk", "adjt_rk", "adj_t_rk"), "adjusted tempo rank")
  archive_proj_conf_col <- archive_column(c("proj_conf_rec", "projected_conf_record"), "projected conference record")
  archive_wab_col <- archive_column(c("wab"), "WAB")
  archive_date <- suppressWarnings(as.Date(
    as.character(archive[[archive_date_col]]),
    tryFormats = c("%Y-%m-%d", "%Y%m%d", "%m/%d/%Y")
  ))
  usable_archive <- archive |>
    mutate(snapshot_date = archive_date) |>
    filter(!is.na(snapshot_date), snapshot_date <= selection_date)
  if (!nrow(usable_archive)) {
    stop("No historical ratings archive snapshot on/before Selection Sunday ",
         yr, ". Raw archive is preserved.")
  }
  latest_date <- max(usable_archive$snapshot_date)
  archive_latest <- usable_archive |>
    filter(snapshot_date == latest_date) |>
    transmute(
      team_key = team_key(.data[[archive_team_col]]),
      conf = as.character(.data[[archive_conf_col]]),
      t_rank = suppressWarnings(as.numeric(.data[[archive_rank_col]])),
      barthag = suppressWarnings(as.numeric(.data[[archive_barthag_col]])),
      adj_o = suppressWarnings(as.numeric(.data[[archive_adjo_col]])),
      adj_o_rk = suppressWarnings(as.numeric(.data[[archive_adjo_rank_col]])),
      adj_d = suppressWarnings(as.numeric(.data[[archive_adjd_col]])),
      adj_d_rk = suppressWarnings(as.numeric(.data[[archive_adjd_rank_col]])),
      adj_t = suppressWarnings(as.numeric(.data[[archive_adjt_col]])),
      adj_t_rk = suppressWarnings(as.numeric(.data[[archive_adjt_rank_col]])),
      wab = suppressWarnings(as.numeric(.data[[archive_wab_col]])),
      proj_conf_rec = as.character(.data[[archive_proj_conf_col]])
    ) |>
    distinct(team_key, .keep_all = TRUE)

  parse_projected_record <- function(z) {
    m <- stringr::str_match(as.character(z), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
    tibble(
      proj_conf_wins = suppressWarnings(as.numeric(m[, 2])),
      proj_conf_losses = suppressWarnings(as.numeric(m[, 3]))
    )
  }
  projected <- parse_projected_record(archive_latest$proj_conf_rec)
  archive_latest <- bind_cols(archive_latest, projected) |>
    select(-proj_conf_rec)

  games_path <- file.path(raw_dir, paste0("torvik_game_stats_", yr, ".csv"))
  games <- readr::read_csv(
    games_path, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
  names(games) <- tolower(names(games))
  game_required <- c("date", "type", "team", "conf", "opp_conf", "pts_scored", "pts_allowed")
  game_missing <- setdiff(game_required, names(games))
  if (length(game_missing)) {
    stop("Historical game stats for ", yr, " are missing: ",
         paste(game_missing, collapse = ", "),
         ". Raw game stats are preserved; fix processing and rerun.")
  }
  game_date <- suppressWarnings(as.Date(
    as.character(games$date),
    tryFormats = c("%Y-%m-%d", "%Y%m%d", "%m/%d/%Y")
  ))
  conference_records <- tibble(
    date = game_date,
    type = tolower(trimws(as.character(games$type))),
    team_key = team_key(games$team),
    conf = as.character(games$conf),
    opp_conf = as.character(games$opp_conf),
    points_for = suppressWarnings(as.numeric(games$pts_scored)),
    points_against = suppressWarnings(as.numeric(games$pts_allowed))
  ) |>
    filter(
      !is.na(date), date <= selection_date, type == "conf",
      !is.na(conf), conf == opp_conf,
      is.finite(points_for), is.finite(points_against),
      points_for != points_against
    ) |>
    group_by(team_key) |>
    summarise(
      conf_wins = sum(points_for > points_against),
      conf_losses = sum(points_for < points_against),
      .groups = "drop"
    )

  out <- out |>
    left_join(archive_latest, by = "team_key") |>
    left_join(conference_records, by = "team_key")

  out
}
sheets <- setNames(
  lapply(years, function(yr) {
    standardize_torvik_sheet(
      file.path(raw_dir, paste0("torvik_resumes_", yr, ".csv")),
      yr
    )
  }),
  as.character(years)
)

# ---------------------------------------------------------------------------
# 7. Parse AQ champions from the cached NCAA record book
# ---------------------------------------------------------------------------

extract_conference_tournament_champions <- function(requested_years) {
  result <- list()

  for (yr in requested_years) {
    games_path <- file.path(raw_dir, paste0("torvik_game_stats_", yr, ".csv"))
    games <- readr::read_csv(
      games_path,
      col_types = readr::cols(.default = readr::col_character()),
      show_col_types = FALSE,
      progress = FALSE
    )
    names(games) <- tolower(names(games))

    required <- c(
      "game_id", "date", "type", "team", "conf", "opp_conf",
      "pts_scored", "pts_allowed"
    )
    missing <- setdiff(required, names(games))
    if (length(missing)) {
      stop(
        "Cached CBBData game stats for ", yr, " are missing: ",
        paste(missing, collapse = ", "),
        ". Raw file is preserved; fix processing and rerun."
      )
    }

    game_date <- suppressWarnings(as.Date(
      as.character(games$date),
      tryFormats = c("%Y-%m-%d", "%Y%m%d", "%m/%d/%Y")
    ))
    tournament_rows <- tibble(
      game_id = as.character(games$game_id),
      date = game_date,
      type = tolower(trimws(as.character(games$type))),
      team = trimws(as.character(games$team)),
      conf = trimws(as.character(games$conf)),
      opp_conf = trimws(as.character(games$opp_conf)),
      points_for = suppressWarnings(as.numeric(games$pts_scored)),
      points_against = suppressWarnings(as.numeric(games$pts_allowed))
    ) |>
      filter(
        type == "conf_t",
        !is.na(date),
        !is.na(team), nzchar(team),
        !is.na(conf), nzchar(conf),
        conf == opp_conf,
        is.finite(points_for), is.finite(points_against),
        points_for != points_against
      )

    if (!nrow(tournament_rows)) {
      stop(
        "No conf_t games found in cached CBBData game stats for ", yr,
        ". Raw file is preserved. Check the CBBData type values before training."
      )
    }

    champions <- tournament_rows |>
      group_by(conf, team) |>
      summarise(
        tournament_wins = sum(points_for > points_against),
        tournament_losses = sum(points_for < points_against),
        .groups = "drop"
      ) |>
      filter(tournament_losses == 0L, tournament_wins > 0L) |>
      group_by(conf) |>
      filter(n() == 1L) |>
      ungroup() |>
      transmute(
        tournament_year = as.integer(yr),
        conference = conf,
        conference_champion = team,
        champion_key = team_key(team),
        source_page = NA_integer_
      )

    if (nrow(champions) < 30L || nrow(champions) > 33L) {
      stop(
        "CBBData game stats identified ", nrow(champions),
        " undefeated conference-tournament winners for ", yr,
        "; expected roughly 31-32. Raw game stats are preserved. ",
        "Review type values, duplicated games, and conference labels."
      )
    }

    result[[as.character(yr)]] <- champions
  }

  bind_rows(result) |>
    distinct(tournament_year, conference, champion_key, .keep_all = TRUE)
}

aq_champions <- extract_conference_tournament_champions(years)

# The only historical exception currently required:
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
  "2026" = 31L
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
    stop("No NCAA conference tournament champion rows found for ", yr, ".")
  }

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
      "Could not match AQ recipient(s) to the Torvik team sheet for ", yr,
      ": ", paste(champs$aq_team[missing_aq], collapse = "; "),
      ". Add an explicit team-name alias or AQ override. Raw data is preserved."
    )
  }

  not_selected_aq <- !sheet$selected[aq_match]
  if (any(not_selected_aq)) {
    bad <- champs[not_selected_aq, , drop = FALSE]
    stop(
      "AQ recipient(s) are not among the 68 seeded teams for ", yr, ": ",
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

  if (sum(processed$selected) != 68L) {
    stop("Selected-team count failed for ", yr, ".")
  }
  if (sum(processed$is_aq) != aq_count) {
    stop("AQ labels did not reconcile for ", yr, ".")
  }
  if (sum(processed$selected == 1L & processed$is_aq == 0L) != 68L - aq_count) {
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
  "t_rank", "barthag", "wab",
  "adj_o", "adj_o_rk", "adj_d", "adj_d_rk", "adj_t", "adj_t_rk",
  "conf_wins", "conf_losses", "proj_conf_wins", "proj_conf_losses"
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

# Stage 2: train seed prediction only on the 68 actual tournament teams
# from each historical season.
seed_training <- historical |>
  filter(selected == 1L, !is.na(seed))

expected_seed_rows <- length(years) * 68L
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
  aq_source = "CBBData cbd_torvik_game_stats(type = conf_t)",
  raw_torvik_files = paste0("raw/torvik_resumes_", years, ".csv"),
  raw_aq_source_files = paste0("raw/torvik_game_stats_", years, ".csv"),
  processed_directory = "processed/",
  aq_method = paste(
    "CBBData conference-tournament game results, matched to the",
    "68 selected teams in the Torvik Selection Sunday resume database; explicit overrides",
    "are stored in processed/aq_overrides.csv."
  ),
  selection_model = "Logistic regression; AQ teams excluded from training.",
  seed_model = "Linear regression; actual seeded tournament teams only.",
  feature_columns = feature_columns,
  selection_training_rows = nrow(selection_training),
  selected_non_aq = sum(selection_training$selected == 1L),
  not_selected_non_aq = sum(selection_training$selected == 0L),
  seed_training_rows = nrow(seed_training),
  aq_counts = as.list(models$aq_counts)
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
