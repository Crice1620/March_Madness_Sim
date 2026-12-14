
# historical_bracketology.R


# Install/load packages

packages <- c("dplyr", "readr", "tibble", "remotes")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(
      pkg,
      repos = "https://cloud.r-project.org"
    )
  }
}

# Install toRvik from GitHub if missing
if (!requireNamespace("toRvik", quietly = TRUE)) {

  remotes::install_github(
    "andreweatherman/toRvik",
    dependencies = TRUE,
    upgrade = "never"
  )

}

library(toRvik)
library(dplyr)
library(readr)
library(tibble)


# ---------------------------------------------------------
# DIRECTORIES
# ---------------------------------------------------------

base_dir <- "data/bracketology"
historical_dir <- file.path(base_dir, "historical")

dir.create(historical_dir, recursive = TRUE, showWarnings = FALSE)

historical_file <- file.path(
  historical_dir,
  "historical_team_sheets.csv"
)

# Support the file created by the earlier version of the script
old_historical_file <- file.path(
  base_dir,
  "historical_team_sheets.csv"
)

if (!file.exists(historical_file) &&
    file.exists(old_historical_file)) {

  message("Found existing historical file. Migrating it...")

  file.copy(
    old_historical_file,
    historical_file,
    overwrite = FALSE
  )
}

# ---------------------------------------------------------
# DETERMINE ACTIVE AND COMPLETED SEASONS
# ---------------------------------------------------------

today <- Sys.Date()

calendar_year <- as.integer(format(today, "%Y"))
calendar_month <- as.integer(format(today, "%m"))

# College basketball season is labeled by its ending year.
# July onward is treated as the next season.
active_season_year <- if (calendar_month >= 7) {
  calendar_year + 1L
} else {
  calendar_year
}

completed_seasons <- 2019:(active_season_year - 1L)

message("Active season: ", active_season_year)
message(
  "Checking completed seasons: ",
  min(completed_seasons),
  " through ",
  max(completed_seasons)
)

# ---------------------------------------------------------
# LOAD EXISTING HISTORICAL DATA
# ---------------------------------------------------------

if (file.exists(historical_file)) {

  historical_data <- read_csv(
    historical_file,
    show_col_types = FALSE
  )

  if (!"season_year" %in% names(historical_data)) {
    stop(
      "The existing historical file does not have a season_year column. ",
      "Please check the file before running the backfill."
    )
  }

} else {

  historical_data <- tibble()

}

existing_seasons <- if ("season_year" %in% names(historical_data)) {
  unique(as.integer(historical_data$season_year))
} else {
  integer(0)
}

# ---------------------------------------------------------
# DOWNLOAD MISSING COMPLETED SEASONS
# ---------------------------------------------------------

new_seasons <- list()

for (season_year in completed_seasons) {

  if (season_year %in% existing_seasons) {

    message(
      "Season ",
      season_year - 1,
      "-",
      substr(season_year, 3, 4),
      " already exists. Skipping."
    )

    next
  }

  message("Downloading season ", season_year, "...")

  season_data <- tryCatch({

    toRvik::bart_tourney_sheets(year = season_year)

  }, error = function(e) {

    message(
      "Could not download ",
      season_year,
      ": ",
      conditionMessage(e)
    )

    NULL

  })

  if (is.null(season_data) || nrow(season_data) == 0) {

    message(
      "No data returned for ",
      season_year,
      ". It will be checked again next week."
    )

    next
  }

  season_data <- season_data %>%
    mutate(
      season_year = as.integer(season_year),
      season = paste0(
        season_year - 1,
        "-",
        substr(season_year, 3, 4)
      )
    )

  new_seasons[[as.character(season_year)]] <- season_data

  message(
    "Downloaded ",
    nrow(season_data),
    " teams for ",
    season_data$season[1]
  )
}

# ---------------------------------------------------------
# APPEND AND SAVE
# ---------------------------------------------------------

if (length(new_seasons) > 0) {

  new_data <- bind_rows(new_seasons)

  historical_data <- bind_rows(
    historical_data,
    new_data
  )

  # Prevent duplicate team-season rows
  historical_data <- historical_data %>%
    distinct(season_year, team, .keep_all = TRUE) %>%
    arrange(season_year, team)

  write_csv(historical_data, historical_file)

  message(
    "Added ",
    length(new_seasons),
    " new season(s) to the historical file."
  )

} else if (!file.exists(historical_file)) {

  stop(
    "No historical data was downloaded and no historical file exists yet."
  )

} else {

  message("No new completed seasons were available.")

}

message("Historical backfill finished.")
message("Total historical rows: ", nrow(historical_data))
message("Saved to: ", historical_file)
