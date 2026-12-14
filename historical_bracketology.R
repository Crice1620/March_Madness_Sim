# historical_bracketology.R

# ---------------------------------------------------------
# 1. INSTALL PACKAGES
# ---------------------------------------------------------

# Install required packages
packages <- c("dplyr", "readr", "remotes")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

# Install CBBData if it is not already installed
if (!requireNamespace("cbbdata", quietly = TRUE)) {

  cbbdata_url <- paste0(
    "https://codeload.github.com/andreweatherman/cbbdata/",
    "tar.gz/refs/heads/main"
  )

  cbbdata_file <- tempfile(fileext = ".tar.gz")

  download.file(
    url = cbbdata_url,
    destfile = cbbdata_file,
    mode = "wb",
    method = "libcurl"
  )

  install.packages(
    cbbdata_file,
    repos = NULL,
    type = "source",
    dependencies = TRUE
  )

  unlink(cbbdata_file)
}

library(dplyr)
library(readr)
library(cbbdata)

# ---------------------------------------------------------
# 2. DIRECTORIES
# ---------------------------------------------------------

base_dir <- "data/bracketology"
historical_dir <- file.path(base_dir, "historical")

dir.create(
  historical_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

historical_file <- file.path(
  historical_dir,
  "historical_team_sheets.csv"
)

# Migrate the file from the previous folder structure
old_file <- file.path(
  base_dir,
  "historical_team_sheets.csv"
)

if (!file.exists(historical_file) && file.exists(old_file)) {
  file.copy(old_file, historical_file)
}

# ---------------------------------------------------------
# 3. DETERMINE COMPLETED SEASONS
# ---------------------------------------------------------

today <- Sys.Date()

calendar_year <- as.integer(format(today, "%Y"))
calendar_month <- as.integer(format(today, "%m"))

active_season_year <- if (calendar_month >= 7) {
  calendar_year + 1L
} else {
  calendar_year
}

completed_seasons <- 2019:(active_season_year - 1L)

message("Active season: ", active_season_year)

# ---------------------------------------------------------
# 4. LOAD EXISTING HISTORICAL DATA
# ---------------------------------------------------------

if (file.exists(historical_file)) {

  historical_data <- read_csv(
    historical_file,
    show_col_types = FALSE
  )

  # Support the previous script's year column
  if (!"season_year" %in% names(historical_data)) {

    if ("year" %in% names(historical_data)) {
      historical_data <- historical_data %>%
        rename(season_year = year)
    } else {
      stop(
        "Cannot identify the season column in the existing historical file."
      )
    }
  }

  if (!"team" %in% names(historical_data)) {
    stop("The historical file does not contain a team column.")
  }

  historical_data <- historical_data %>%
    mutate(season_year = as.integer(season_year))

} else {

  historical_data <- tibble()

}

existing_seasons <- if (nrow(historical_data) > 0) {
  unique(historical_data$season_year)
} else {
  integer(0)
}

# ---------------------------------------------------------
# 5. DOWNLOAD MISSING SEASONS
# ---------------------------------------------------------

new_seasons <- list()

for (season_year in completed_seasons) {

  if (season_year %in% existing_seasons) {

    message("Already have season ", season_year, ". Skipping.")

    next
  }

  message("Downloading season ", season_year, "...")

  season_data <- tryCatch(
    cbbdata::cbd_torvik_ncaa_sheets(year = season_year),
    error = function(e) {
      message(
        "Download failed for ",
        season_year,
        ": ",
        conditionMessage(e)
      )
      NULL
    }
  )

  if (is.null(season_data) || nrow(season_data) == 0) {
    message("No data returned for ", season_year, ".")
    next
  }

  if (!"team" %in% names(season_data)) {
    stop("The returned team-sheet data does not contain a team column.")
  }

  season_data <- season_data %>%
    mutate(
      season_year = as.integer(season_year),
      season = sprintf(
        "%d-%02d",
        season_year - 1,
        season_year %% 100
      )
    )

  new_seasons[[as.character(season_year)]] <- season_data

  message(
    "Successfully downloaded ",
    nrow(season_data),
    " teams for ",
    season_year,
    "."
  )
}

# ---------------------------------------------------------
# 6. APPEND AND SAVE
# ---------------------------------------------------------

if (length(new_seasons) > 0) {

  new_data <- bind_rows(new_seasons)

  historical_data <- bind_rows(
    historical_data,
    new_data
  )

  historical_data <- historical_data %>%
    distinct(season_year, team, .keep_all = TRUE) %>%
    arrange(season_year, team)

  write_csv(
    historical_data,
    historical_file
  )

  message(
    "Added ",
    length(new_seasons),
    " new season(s)."
  )

} else if (!file.exists(historical_file)) {

  stop(
    "No historical data was downloaded and no historical file exists."
  )

} else {

  message("No new historical seasons to add.")

}

message("-----------------------------------")
message("HISTORICAL BACKFILL COMPLETE")
message("-----------------------------------")
message("Historical rows: ", nrow(historical_data))
message("Historical seasons: ", n_distinct(historical_data$season_year))
message("Saved: ", historical_file)
