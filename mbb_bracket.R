
# ============================================================
# MBB BRACKETOLOGY
# Daily NCAA Men's Basketball Data Collection
# Repository: Crice1620/March_Madness_Sim
# ============================================================

# ------------------------------------------------------------
# 1. PACKAGES
# ------------------------------------------------------------

required_packages <- c(
  "toRvik",
  "dplyr",
  "readr",
  "purrr",
  "tibble",
  "stringr",
  "lubridate"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

invisible(
  lapply(required_packages, library, character.only = TRUE)
)

# ------------------------------------------------------------
# 2. SETUP
# ------------------------------------------------------------

today <- Sys.Date()

run_date <- format(today, "%Y%m%d")

season <- as.integer(toRvik::current_season())

output_dir <- "data/bracketology"

snapshot_dir <- file.path(output_dir, "snapshots")

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  snapshot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

message("==========================================")
message("MBB BRACKETOLOGY DATA COLLECTION")
message("==========================================")

message("Current season: ", season)
message("Run date: ", today)

# ------------------------------------------------------------
# 3. HISTORICAL TEAM SHEETS
# ------------------------------------------------------------

historical_file <- file.path(
  output_dir,
  "historical_team_sheets.csv"
)

if (!file.exists(historical_file)) {

  message("Collecting historical Bart Torvik team sheets...")

  historical_years <- 2019:(season - 1)

  historical_data <- purrr::map_dfr(
    historical_years,
    function(year) {

      message("Downloading season: ", year)

      data <- tryCatch(
        {
          toRvik::bart_tourney_sheets(year = year)
        },
        error = function(e) {
          stop(
            "Failed to collect historical season ",
            year,
            ": ",
            conditionMessage(e)
          )
        }
      )

      if (nrow(data) == 0) {
        stop("No historical data returned for ", year)
      }

      data %>%
        mutate(
          season = year
        )
    }
  )

  write_csv(
    historical_data,
    historical_file
  )

  message(
    "Historical team sheets saved: ",
    nrow(historical_data),
    " observations"
  )

} else {

  message("Historical team sheets already exist. Skipping download.")

  historical_data <- read_csv(
    historical_file,
    show_col_types = FALSE
  )

}

# ------------------------------------------------------------
# 4. CURRENT SEASON TEAM SHEETS
# ------------------------------------------------------------

message("Downloading current team sheets...")

current_sheets <- toRvik::bart_tourney_sheets(
  year = season
)

if (nrow(current_sheets) == 0) {
  stop("Current team sheets returned zero observations.")
}

required_sheet_columns <- c(
  "team",
  "net",
  "kpi",
  "sor",
  "res_avg",
  "bpi",
  "kp",
  "sag",
  "qual_avg",
  "q1",
  "q2",
  "q3",
  "q4"
)

missing_columns <- setdiff(
  required_sheet_columns,
  names(current_sheets)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing expected team sheet columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

current_sheets <- current_sheets %>%
  mutate(
    season = season,
    snapshot_date = today
  )

write_csv(
  current_sheets,
  file.path(output_dir, "current_team_sheets.csv")
)

message(
  "Current team sheets saved: ",
  nrow(current_sheets),
  " teams"
)

# ------------------------------------------------------------
# 5. CURRENT T-RANK RATINGS
# ------------------------------------------------------------

message("Downloading current T-Rank ratings...")

current_ratings <- toRvik::bart_ratings(
  year = season
)

if (nrow(current_ratings) == 0) {
  stop("Current T-Rank ratings returned zero observations.")
}

current_ratings <- current_ratings %>%
  mutate(
    season = season,
    snapshot_date = today
  )

write_csv(
  current_ratings,
  file.path(output_dir, "current_ratings.csv")
)

message(
  "Current T-Rank ratings saved: ",
  nrow(current_ratings),
  " teams"
)

# ------------------------------------------------------------
# 6. DAILY TEAM SHEET SNAPSHOT
# ------------------------------------------------------------

message("Saving daily team sheet snapshot...")

team_snapshot_file <- file.path(
  snapshot_dir,
  paste0("team_sheets_", run_date, ".csv")
)

write_csv(
  current_sheets,
  team_snapshot_file
)

# ------------------------------------------------------------
# 7. DAILY T-RANK SNAPSHOT
# ------------------------------------------------------------

message("Saving daily T-Rank snapshot...")

rating_snapshot_file <- file.path(
  snapshot_dir,
  paste0("ratings_", run_date, ".csv")
)

write_csv(
  current_ratings,
  rating_snapshot_file
)

# ------------------------------------------------------------
# 8. DATA COLLECTION SUMMARY
# ------------------------------------------------------------

collection_summary <- tibble(
  season = season,
  collection_date = today,
  historical_observations = nrow(historical_data),
  current_team_sheet_observations = nrow(current_sheets),
  current_rating_observations = nrow(current_ratings),
  historical_seasons = paste(
    sort(unique(historical_data$season)),
    collapse = ", "
  ),
  status = "Successful"
)

write_csv(
  collection_summary,
  file.path(output_dir, "collection_summary.csv")
)

# ------------------------------------------------------------
# 9. COMPLETION
# ------------------------------------------------------------

message("==========================================")
message("DATA COLLECTION COMPLETE")
message("==========================================")

message("Season: ", season)

message(
  "Historical observations: ",
  nrow(historical_data)
)

message(
  "Current team sheets: ",
  nrow(current_sheets)
)

message(
  "Current ratings: ",
  nrow(current_ratings)
)

message("Output directory: ", output_dir)

message("==========================================")
