
# mbb_bracket.R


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
current_dir <- file.path(base_dir, "current")
snapshot_dir <- file.path(base_dir, "snapshots")

dir.create(historical_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(current_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(snapshot_dir, recursive = TRUE, showWarnings = FALSE)

historical_file <- file.path(
  historical_dir,
  "historical_team_sheets.csv"
)

# ---------------------------------------------------------
# CHECK HISTORICAL DATA
# ---------------------------------------------------------

if (!file.exists(historical_file)) {
  stop(
    "Historical data file is missing. ",
    "Run historical_bracketology.R first."
  )
}

historical_data <- read_csv(
  historical_file,
  show_col_types = FALSE
)

message(
  "Historical data loaded: ",
  nrow(historical_data),
  " rows."
)

# ---------------------------------------------------------
# DETERMINE ACTIVE SEASON
# ---------------------------------------------------------

today <- Sys.Date()

calendar_year <- as.integer(format(today, "%Y"))
calendar_month <- as.integer(format(today, "%m"))

# July onward is treated as the next college basketball season.
active_season_year <- if (calendar_month >= 7) {
  calendar_year + 1L
} else {
  calendar_year
}

run_date <- format(today, "%Y%m%d")

message("Updating season: ", active_season_year)

# ---------------------------------------------------------
# DOWNLOAD CURRENT TEAM SHEETS
# ---------------------------------------------------------

current_team_sheets <- toRvik::bart_tourney_sheets(
  year = active_season_year
)

if (is.null(current_team_sheets) ||
    nrow(current_team_sheets) == 0) {
  stop("No current team-sheet data was returned.")
}

current_team_sheets <- current_team_sheets %>%
  mutate(
    season_year = as.integer(active_season_year),
    season = paste0(
      active_season_year - 1,
      "-",
      substr(active_season_year, 3, 4)
    ),
    snapshot_date = today
  )

# ---------------------------------------------------------
# DOWNLOAD CURRENT T-RANK RATINGS
# ---------------------------------------------------------

current_ratings <- toRvik::bart_ratings(
  year = active_season_year
)

if (is.null(current_ratings) ||
    nrow(current_ratings) == 0) {
  stop("No current T-Rank ratings were returned.")
}

current_ratings <- current_ratings %>%
  mutate(
    season_year = as.integer(active_season_year),
    season = paste0(
      active_season_year - 1,
      "-",
      substr(active_season_year, 3, 4)
    ),
    snapshot_date = today
  )

# ---------------------------------------------------------
# SAVE LATEST CURRENT DATA
# ---------------------------------------------------------

write_csv(
  current_team_sheets,
  file.path(current_dir, "current_team_sheets.csv")
)

write_csv(
  current_ratings,
  file.path(current_dir, "current_ratings.csv")
)

# ---------------------------------------------------------
# SAVE DAILY SNAPSHOTS
# ---------------------------------------------------------

write_csv(
  current_team_sheets,
  file.path(
    snapshot_dir,
    paste0("team_sheets_", run_date, ".csv")
  )
)

write_csv(
  current_ratings,
  file.path(
    snapshot_dir,
    paste0("ratings_", run_date, ".csv")
  )
)

# ---------------------------------------------------------
# SUMMARY
# ---------------------------------------------------------

message("--------------------------------------")
message("CURRENT BRACKET DATA UPDATED")
message("--------------------------------------")
message("Season: ", active_season_year)
message("Team sheets: ", nrow(current_team_sheets), " teams")
message("T-Rank ratings: ", nrow(current_ratings), " teams")
message("Historical rows available: ", nrow(historical_data))
message("Date: ", today)
message("--------------------------------------")
