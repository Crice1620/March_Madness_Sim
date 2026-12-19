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
              "httr2", "rvest", "arrow")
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
# SELECTION SUNDAY CALENDAR — EASY MANUAL UPDATE
# ---------------------------------------------------------------------------
# Keep one row per completed or announced tournament year. Update this table
# when the NCAA announces a new Selection Sunday date. This intentionally uses
# base R date handling so the workflow does not need PDF/qpdf system libraries.
selection_calendar <- tibble(
  tournament_year = c(2019L, 2021L, 2022L, 2023L, 2024L, 2025L, 2026L, 2027L, 2028L),
  selection_date = as.Date(c(
    "2019-03-17", "2021-03-14", "2022-03-13",
    "2023-03-12", "2024-03-17", "2025-03-16",
    "2026-03-15", "2027-03-14", "2028-03-12"
  ))
)

selection_calendar_cache_dir <- file.path(raw_dir, "selection_calendar")
dir.create(selection_calendar_cache_dir, recursive = TRUE, showWarnings = FALSE)

today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
write_csv(
  selection_calendar,
  file.path(selection_calendar_cache_dir, "selection_sunday_dates.csv")
)

selection_dates <- selection_calendar |>
  filter(selection_date <= today_et) |>
  arrange(tournament_year)

if (!nrow(selection_dates)) {
  stop("No completed tournament seasons are available in the Selection Sunday calendar.")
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

