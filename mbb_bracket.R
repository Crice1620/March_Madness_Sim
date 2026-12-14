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
  download.file(url, zip_path, mode = "wb", quiet = TRUE)
  members <- utils::unzip(zip_path, list = TRUE)$Name
  csv_member <- members[grepl("\\.csv$", members, ignore.case = TRUE)][1]
  if (is.na(csv_member)) stop("No CSV found in Torvik archive for ", year)
  extract_dir <- tempfile("torvik_")
  dir.create(extract_dir)
  utils::unzip(zip_path, files = csv_member, exdir = extract_dir)
  csv_path <- file.path(extract_dir, csv_member)
  dat <- readr::read_csv(csv_path, show_col_types = FALSE, progress = FALSE)
  unlink(c(zip_path, extract_dir), recursive = TRUE)
  names(dat) <- clean_colnames(names(dat))

  team_col <- find_col(dat, c("team", "team_name", "school"), label = "team")
  date_col <- find_col(dat, c("date", "snapshot_date", "as_of", "day"), label = "snapshot date")
  rank_col <- find_col(dat, c("rank", "rk", "trank", "current_rank"), label = "rank")
  barthag_col <- find_col(dat, c("barthag", "bar_thag"), label = "barthag")
  off_col <- find_col(dat, c("adjoe", "adj_o", "adj_off", "adjusted_offense"), label = "adjusted offense")
  def_col <- find_col(dat, c("adjde", "adj_d", "adj_def", "adjusted_defense"), label = "adjusted defense")
  wab_col <- find_col(dat, c("wab", "wins_above_bubble"), required = FALSE, label = "WAB")

  out <- dat %>% transmute(
    team = as.character(.data[[team_col]]),
    snapshot_date = parse_torvik_date(.data[[date_col]]),
    rank = suppressWarnings(as.numeric(.data[[rank_col]])),
    barthag = suppressWarnings(as.numeric(.data[[barthag_col]])),
    adjoe = suppressWarnings(as.numeric(.data[[off_col]])),
    adjde = suppressWarnings(as.numeric(.data[[def_col]])),
    wab = if (is.null(wab_col)) NA_real_ else suppressWarnings(as.numeric(.data[[wab_col]]))
  ) %>% filter(!is.na(team), !is.na(snapshot_date))

  if (!nrow(out)) stop("Torvik daily archive for ", year, " contained no usable dated team rows.")
  out
}

fetch_ncaa_tournament_teams <- function(year) {
  url <- paste0(NCAA_API_BASE, year)
  response <- httr::GET(url, httr::timeout(30))
  httr::stop_for_status(response)
