
# ============================================================
# BRACKET BACKFILL
# Historical Bart Torvik Team Sheets
# ============================================================

library(toRvik)
library(dplyr)
library(purrr)
library(readr)

# ------------------------------------------------------------
# 1. SETUP
# ------------------------------------------------------------

output_dir <- "data/bracketology"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

current_season <- as.integer(toRvik::current_season())

last_completed_season <- current_season - 1

# 2020 excluded: no NCAA tournament or committee selections

historical_seasons <- c(
  2019,
  if (last_completed_season >= 2021) {
    2021:last_completed_season
  }
)

message("Historical seasons: ", paste(historical_seasons, collapse = ", "))

# ------------------------------------------------------------
# 2. DOWNLOAD HISTORICAL TEAM SHEETS
# ------------------------------------------------------------

historical_data <- purrr::map_dfr(
  historical_seasons,
  function(year) {

    message("Downloading season: ", year)

    data <- tryCatch(
      toRvik::bart_tourney_sheets(year = year),
      error = function(e) {
        stop(
          "Historical download failed for ",
          year,
          ": ",
          conditionMessage(e)
        )
      }
    )

    if (nrow(data) == 0) {
      stop("No data returned for season ", year)
    }

    data %>%
      mutate(
        season = year,
        data_type = "historical"
      )
  }
)

# ------------------------------------------------------------
# 3. VALIDATE DATA
# ------------------------------------------------------------

required_columns <- c(
  "team",
  "seed",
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
  "q4",
  "season"
)

missing_columns <- setdiff(
  required_columns,
  names(historical_data)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing historical columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

if (anyDuplicated(
  historical_data[c("season", "team")]
)) {
  stop("Duplicate team-season observations found.")
}

# ------------------------------------------------------------
# 4. SAVE HISTORICAL DATA
# ------------------------------------------------------------

historical_file <- file.path(
  output_dir,
  "historical_team_sheets.csv"
)

write_csv(
  historical_data,
  historical_file
)

# ------------------------------------------------------------
# 5. SAVE SUMMARY
# ------------------------------------------------------------

summary_data <- historical_data %>%
  group_by(season) %>%
  summarise(
    teams = n(),
    selected_teams = sum(!is.na(seed)),
    .groups = "drop"
  )

write_csv(
  summary_data,
  file.path(output_dir, "historical_summary.csv")
)

# ------------------------------------------------------------
# 6. COMPLETION
# ------------------------------------------------------------

message("------------------------------------------")
message("HISTORICAL BACKFILL COMPLETE")
message("------------------------------------------")

print(summary_data)

message("Total observations: ", nrow(historical_data))
message("Saved to: ", historical_file)
