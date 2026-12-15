# Shared helpers for NCAA bracketology scripts.
# Data sources: Bart Torvik daily archive / hoopR Torvik ratings and NCAA API bracket endpoint.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(jsonlite)
})

BT_ARCHIVE_BASE <- "https://barttorvik.com/timemachine/bundles/"
NCAA_API_BASE <- "https://ncaa-api.henrygd.me/brackets/basketball-men/d1/"

team_aliases <- c(
  "Ole Miss" = "Mississippi",
  "UConn" = "Connecticut",
  "McNeese" = "McNeese St.",
  "Omaha" = "Nebraska Omaha"
)

normalize_team <- function(x) {
  x <- stringr::str_to_lower(as.character(x))
  stringr::str_replace_all(x, "[^a-z0-9]", "")
}

clean_colnames <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_|_$", "", x)
  make.unique(x, sep = "_")
}

find_col <- function(data, candidates, required = TRUE, label = candidates[[1]]) {
  nms <- clean_colnames(names(data))
  names(data) <- nms
  hit <- candidates[candidates %in% nms]
  if (length(hit)) return(hit[[1]])
  if (required) stop("Could not identify ", label, " column. Available columns: ", paste(nms, collapse = ", "))
  NULL
}

parse_torvik_date <- function(x) {
  x <- as.character(x)
  out <- suppressWarnings(lubridate::ymd(x, quiet = TRUE))
  missing <- is.na(out)
  if (any(missing)) out[missing] <- suppressWarnings(lubridate::mdy(x[missing], quiet = TRUE))
  missing <- is.na(out)
  if (any(missing)) {
    digits <- gsub("[^0-9]", "", x[missing])
    out[missing] <- suppressWarnings(lubridate::ymd(digits, quiet = TRUE))
  }
  as.Date(out)
}

read_torvik_daily_archive <- function(year) {
  url <- paste0(BT_ARCHIVE_BASE, year, "_team_results_daily.zip")
  zip_path <- tempfile(fileext = ".zip")

  # Bart Torvik can reject the default R download user-agent. Use a browser-like
  # request and retry transient failures before stopping with the HTTP status.
  response <- httr::RETRY(
    "GET",
    url,
    httr::user_agent("Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 Chrome/131.0.0.0 Safari/537.36"),
    httr::add_headers(Referer = "https://barttorvik.com/", Accept = "application/zip,application/octet-stream,*/*"),
    httr::timeout(180),
    times = 4,
    pause_base = 2,
    pause_cap = 15,
    terminate_on = c(400, 401, 403, 404)
  )

  if (httr::status_code(response) != 200L) {
    detail <- tryCatch(
      substr(httr::content(response, "text", encoding = "UTF-8"), 1, 400),
      error = function(e) "No response body was available."
    )
    stop(
      "Bart Torvik archive request failed for ", year,
      " (HTTP ", httr::status_code(response), "). ",
      "The hosted runner may be blocked by Torvik. Response: ", detail,
      call. = FALSE
    )
  }

  writeBin(httr::content(response, "raw"), zip_path)
  members <- utils::unzip(zip_path, list = TRUE)$Name
  csv_member <- members[grepl("\\.csv$", members, ignore.case = TRUE)][1]
  if (is.na(csv_member)) stop("No CSV found in Torvik archive for ", year)
  extract_dir <- tempfile("torvik_")
  dir.create(extract_dir)
  utils::unzip(zip_path, files = csv_member, exdir = extract_dir)
  csv_path <- file.path(extract_dir, csv_member)
  dat <- readr::read_csv(csv_path, show_col_types = FALSE, progress = FALSE)
  unlink(c(zip_path, extract_dir), recursive = TRUE)
