# mbb_bracket.R

# =========================================================
# 1. INSTALL PACKAGES
# =========================================================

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

# =========================================================
# 2. SET DIRECTORIES
# =========================================================

base_dir <- "data/bracketology"

historical_dir <- file.path(
  base_dir,
  "historical"
)

current_dir <- file.path(
  base_dir,
  "current"
)

snapshot_dir <- file.path(
  base_dir,
  "snapshots"
)

dir.create(
  historical_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  current_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  snapshot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

historical_file <- file.path(
  historical_dir,
  "historical_team_sheets.csv"
)

# =========================================================
# 3. LOAD HISTORICAL DATA
# =========================================================

if (!file.exists(historical_file)) {

  stop(
    "Historical data is missing. ",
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

# =========================================================
# 4. DETERMINE ACTIVE SEASON
# =========================================================

today <- Sys.Date()

calendar_year <- as.integer(
  format(today, "%Y")
)

calendar_month <- as.integer(
  format(today, "%m")
)

# College basketball seasons are labeled by ending year.
# July onward is treated as the next season.

active_season_year <- if (calendar_month >= 7) {

  calendar_year + 1L

} else {

  calendar_year

}

season_label <- sprintf(
  "%d-%02d",
  active_season_year - 1,
  active_season_year %% 100
)

run_date <- format(
  today,
  "%Y%m%d"
)

message("-----------------------------------")
message("CURRENT SEASON: ", season_label)
message("-----------------------------------")

# =========================================================
# 5. CBBDATA LOGIN
# =========================================================

cbd_user <- Sys.getenv("CBD_USER")
cbd_password <- Sys.getenv("CBD_PW")

if (cbd_user == "" || cbd_password == "") {

  stop(
    "Missing CBBData credentials. ",
    "Check CBD_USER and CBD_PW in GitHub Secrets."
  )

}

message("Logging into CBBData...")

cbbdata::cbd_login(
  username = cbd_user,
  password = cbd_password
)

message("CBBData login completed.")

# =========================================================
# 6. DOWNLOAD CURRENT COMMITTEE SHEETS
# =========================================================

message("Downloading current committee sheets...")

current_team_sheets <- cbbdata::cbd_torvik_ncaa_sheets(
  year = active_season_year
)

if (
  is.null(current_team_sheets) ||
  nrow(current_team_sheets) == 0
) {

  stop(
    "No current committee-sheet data was returned."
  )

}

current_team_sheets <- current_team_sheets %>%
  mutate(
    season_year = as.integer(active_season_year),
    season = season_label,
    snapshot_date = today
  )

message(
  "Committee sheets downloaded: ",
  nrow(current_team_sheets),
  " rows."
)

# =========================================================
# 7. DOWNLOAD CURRENT T-RANK RATINGS
# =========================================================

message("Downloading T-Rank ratings...")

current_ratings <- cbbdata::cbd_torvik_ratings_archive(
  year = active_season_year
)

if (
  is.null(current_ratings) ||
  nrow(current_ratings) == 0
) {

  stop(
    "No T-Rank ratings were returned."
  )

}

current_ratings <- current_ratings %>%
  mutate(
    season_year = as.integer(active_season_year),
    season = season_label,
    snapshot_date = today
  )

message(
  "T-Rank ratings downloaded: ",
  nrow(current_ratings),
  " rows."
)

# =========================================================
# 8. SAVE LATEST CURRENT DATA
# =========================================================

write_csv(
  current_team_sheets,
  file.path(
    current_dir,
    "current_team_sheets.csv"
  )
)

write_csv(
  current_ratings,
  file.path(
    current_dir,
    "current_ratings.csv"
  )
)

# =========================================================
# 9. SAVE DAILY SNAPSHOTS
# =========================================================

write_csv(
  current_team_sheets,
  file.path(
    snapshot_dir,
    paste0(
      "team_sheets_",
      run_date,
      ".csv"
    )
  )
)

write_csv(
  current_ratings,
  file.path(
    snapshot_dir,
    paste0(
      "ratings_",
      run_date,
      ".csv"
    )
  )
)

# =========================================================
# 10. FINAL SUMMARY
# =========================================================

message("")
message("-----------------------------------")
message("CURRENT BRACKET DATA UPDATED")
message("-----------------------------------")

message("Season: ", season_label)

message(
  "Committee sheet rows: ",
  nrow(current_team_sheets)
)

message(
  "T-Rank rating rows: ",
  nrow(current_ratings)
)

message(
  "Historical rows available: ",
  nrow(historical_data)
)

message("Snapshot date: ", today)

message("-----------------------------------")
message("All files saved successfully.")
message("-----------------------------------")
