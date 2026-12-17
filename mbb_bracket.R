# Daily NCAA bracketology projection.
# Retrieves one CBBData current resume snapshot, archives it by date,
# then uses the latest valid snapshot to update the 76-team projection.
# The external scheduler controls when this script runs; no cron is configured here.

cran_packages <- c("dplyr", "readr", "stringr", "jsonlite", "purrr", "tibble", "remotes", "hoopR")
missing_cran <- cran_packages[
  !vapply(cran_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_cran)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  install.packages(missing_cran, dependencies = TRUE)
}
if (!requireNamespace("cbbdata", quietly = TRUE)) {
  remotes::install_github("andreweatherman/cbbdata", dependencies = TRUE, upgrade = "never")
}
required_packages <- c(cran_packages, "cbbdata")
still_missing <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(still_missing)) {
  stop("Could not install required packages: ",
       paste(still_missing, collapse = ", "), call. = FALSE)
}

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(purrr)
  library(tibble)
})

# Keep team-name normalization identical to the historical training pipeline.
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

regions <- c("East", "West", "South", "Midwest")

# Authenticate only when credentials are available. Without a key/login,
# skip the helper that requires authentication and use its public resume
# database fallback instead of opening an interactive login prompt.
has_cbb_api_key <- nzchar(Sys.getenv("CBD_API_KEY"))
has_cbb_login <- nzchar(Sys.getenv("CBD_USER")) && nzchar(Sys.getenv("CBD_PW"))
if (!has_cbb_api_key && has_cbb_login) {
  tryCatch(
    cbbdata::cbd_login(),
    error = function(e) {
      message(
        "CBBData login failed (", conditionMessage(e),
        "); the script will try the public resume database fallback."
      )
    }
  )
}

# College basketball seasons are labeled by ending year.
today_et <- as.Date(format(Sys.time(), tz = "America/New_York", "%Y-%m-%d"))
year_now <- as.integer(format(today_et, "%Y"))
month_now <- as.integer(format(today_et, "%m"))
season_year <- if (month_now >= 7L) year_now + 1L else year_now
season_label <- sprintf("%d-%02d", season_year - 1L, season_year %% 100L)
date_tag <- format(today_et, "%Y-%m-%d")

base_dir <- "data/bracketology"
daily_year_dir <- file.path(base_dir, "daily", as.character(season_year))
historical_dir <- file.path(base_dir, "historical")
model_dir <- file.path(base_dir, "model")
dir.create(daily_year_dir, recursive = TRUE, showWarnings = FALSE)

model_file <- file.path(model_dir, "bracketology_models.rds")
meta_file <- file.path(model_dir, "model_meta.json")
if (!file.exists(model_file)) {
  stop("Model file not found. Run historical_bracketology.R first: ", model_file)
}
models <- readRDS(model_file)
model_meta <- if (file.exists(meta_file)) {
  jsonlite::read_json(meta_file, simplifyVector = TRUE)
} else {
  list()
}

# Retrieve one current resume per date. Save the untouched CBBData response
# immediately so a later failure (ratings refresh, team matching, or model
# prediction) does not force another CBBData request when rerun that day.
raw_resume_file <- file.path(
  daily_year_dir, paste0("raw_resume_", date_tag, ".csv")
)
if (file.exists(raw_resume_file)) {
  message("Using today's cached raw CBBData resume: ", raw_resume_file)
  raw_resume <- readr::read_csv(
    raw_resume_file,
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE,
    progress = FALSE
  )
} else {
  message("Retrieving current Bart Torvik resume via cbd_torvik_current_resume()...")
  use_current_resume <- nzchar(Sys.getenv("CBD_API_KEY"))
  raw_resume <- if (use_current_resume) {
    tryCatch(
      cbbdata::cbd_torvik_current_resume(),
      error = function(e) {
        message(
          "cbd_torvik_current_resume() failed (", conditionMessage(e),
          "). Falling back to the same-season public resume database."
        )
        cbbdata::cbd_torvik_resume_database(
          n = 500, min_year = season_year, max_year = season_year
        )
      }
    )
  } else {
    message("No CBBData API key is configured; using the public same-season resume database.")
    cbbdata::cbd_torvik_resume_database(
      n = 500, min_year = season_year, max_year = season_year
    )
  }
  raw_resume <- as.data.frame(raw_resume, stringsAsFactors = FALSE)
  if (ncol(raw_resume) == 0L) {
    stop("CBBData returned an object with no columns; no raw resume can be cached.")
  }
  temp_raw_resume <- paste0(raw_resume_file, ".tmp")
  readr::write_csv(raw_resume, temp_raw_resume)
  if (!file.rename(temp_raw_resume, raw_resume_file)) {
    if (file.exists(temp_raw_resume)) unlink(temp_raw_resume)
    stop("Could not save raw CBBData resume immediately: ", raw_resume_file)
  }
  message("Saved raw CBBData resume immediately: ", raw_resume_file)
}
resume <- as.data.frame(raw_resume, stringsAsFactors = FALSE)
names(resume) <- tolower(names(resume))
# Accept the full current-resume schema or the fallback Selection Sunday
# resume-database schema. Convert both to one shared feature representation.
current_resume_columns <- c("team", "conf", "net", "quad1", "quad2", "quad3", "quad4")
database_resume_columns_present <-
  all(c("team", "conf", "net") %in% names(resume)) &&
  any(c("q1_w", "q1w") %in% names(resume)) &&
  any(c("q2_w", "q2w") %in% names(resume)) &&
  any(c("q3q4_l", "q3q4l", "q3_q4_l") %in% names(resume))
if (all(current_resume_columns %in% names(resume))) {
  resume_source_schema <- "current_resume"
} else if (database_resume_columns_present) {
  resume_source_schema <- "resume_database_fallback"
  resume_q1_col <- c("q1_w", "q1w")[c("q1_w", "q1w") %in% names(resume)][[1]]
  resume_q2_col <- c("q2_w", "q2w")[c("q2_w", "q2w") %in% names(resume)][[1]]
  resume_q34_col <- c("q3q4_l", "q3q4l", "q3_q4_l")[c("q3q4_l", "q3q4l", "q3_q4_l") %in% names(resume)][[1]]
} else {
  stop(
    "Cached CBBData resume has neither supported schema. Available columns: ",
    paste(names(resume), collapse = ", "),
    ". Raw response is preserved at ", raw_resume_file, "."
  )
}
resume$team <- trimws(as.character(resume$team))
resume$conf <- as.character(resume$conf)
resume <- resume |>
  filter(!is.na(team), nzchar(team), !str_detect(team, regex("^first teams out$", ignore_case = TRUE))) |>
  distinct(team, .keep_all = TRUE)
if (nrow(resume) < 300L) {
  stop("CBBData returned only ", nrow(resume),
       " teams; expected a full Division I resume table. Snapshot not saved.")
}

# BartTorvik current ratings are retrieved directly through hoopR.
# The current resume table remains the NET/quadrant source; ratings supply
# current efficiencies, WAB, and actual/projected conference records.
ratings_cache_file <- file.path(
  daily_year_dir, paste0("raw_torvik_ratings_", date_tag, ".csv")
)
if (file.exists(ratings_cache_file)) {
  raw_torvik_ratings <- readr::read_csv(
    ratings_cache_file, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
} else {
  raw_torvik_ratings <- hoopR::torvik_ratings(year = season_year)
  raw_torvik_ratings <- as.data.frame(raw_torvik_ratings, stringsAsFactors = FALSE)
  temp <- paste0(ratings_cache_file, ".tmp")
  readr::write_csv(raw_torvik_ratings, temp)
  if (!file.rename(temp, ratings_cache_file)) {
    if (file.exists(temp)) unlink(temp)
    stop("Could not save raw BartTorvik ratings immediately: ", ratings_cache_file)
  }
}
names(raw_torvik_ratings) <- tolower(names(raw_torvik_ratings))
rating_required <- c(
  "team", "conf", "rank", "barthag", "adjoe", "oe_rank",
  "adjde", "de_rank", "adjt", "wab", "pro_con_w", "pro_con_l", "con_rec"
)
rating_missing <- setdiff(rating_required, names(raw_torvik_ratings))
if (length(rating_missing)) {
  stop("BartTorvik ratings missing required fields: ",
       paste(rating_missing, collapse = ", "),
       ". Raw ratings are cached; fix processing and rerun.")
}
parse_record <- function(x) {
  m <- stringr::str_match(as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}
conf_record <- parse_record(raw_torvik_ratings$con_rec)
fresh_ratings <- tibble(
  team = as.character(raw_torvik_ratings$team),
  team_key = team_key(raw_torvik_ratings$team),
  conf = as.character(raw_torvik_ratings$conf),
  fresh_t_rank = as.numeric(raw_torvik_ratings$rank),
  fresh_barthag = as.numeric(raw_torvik_ratings$barthag),
  fresh_adj_o = as.numeric(raw_torvik_ratings$adjoe),
  fresh_adj_o_rk = as.numeric(raw_torvik_ratings$oe_rank),
  fresh_adj_d = as.numeric(raw_torvik_ratings$adjde),
  fresh_adj_d_rk = as.numeric(raw_torvik_ratings$de_rank),
  fresh_adj_t = as.numeric(raw_torvik_ratings$adjt),
  fresh_wab = as.numeric(raw_torvik_ratings$wab),
  conf_wins = conf_record$wins,
  conf_losses = conf_record$losses,
  proj_conf_wins = as.numeric(raw_torvik_ratings$pro_con_w),
  proj_conf_losses = as.numeric(raw_torvik_ratings$pro_con_l)
) |>
  mutate(
    conf_games = conf_wins + conf_losses,
    conf_win_pct = if_else(conf_games > 0, conf_wins / conf_games, NA_real_),
    proj_conf_games = proj_conf_wins + proj_conf_losses,
    proj_conf_win_pct = if_else(
      proj_conf_games > 0, proj_conf_wins / proj_conf_games, NA_real_
    )
  ) |>
  filter(!is.na(team_key), nzchar(team_key)) |>
  distinct(team_key, .keep_all = TRUE)

if (nrow(fresh_ratings) < 300L ||
    dplyr::n_distinct(fresh_ratings$conf) < 30L) {
  stop(
    "Direct BartTorvik ratings returned incomplete coverage: ",
    nrow(fresh_ratings), " teams across ",
    dplyr::n_distinct(fresh_ratings$conf), " conferences. ",
    "Raw ratings are cached; fix processing and rerun."
  )
}
ratings_match <- mean(team_key(resume$team) %in% fresh_ratings$team_key)
if (!is.finite(ratings_match) || ratings_match < 0.98) {
  stop("Only ", round(100 * ratings_match, 1),
       "% of resume teams match direct BartTorvik ratings. Fix aliases first.")
}
resume <- resume |>
  select(-any_of(c("conf_wins", "conf_losses", "proj_conf_wins", "proj_conf_losses"))) |>
  mutate(team_key = team_key(team)) |>
  left_join(
    fresh_ratings |>
      select(
        team_key, fresh_conf = conf, fresh_t_rank, fresh_barthag,
        fresh_adj_o, fresh_adj_o_rk, fresh_adj_d, fresh_adj_d_rk,
        fresh_adj_t, fresh_wab, conf_wins, conf_losses,
        proj_conf_wins, proj_conf_losses
      ),
    by = "team_key"
  ) |>
  mutate(
    conf = fresh_conf,
    t_rank = fresh_t_rank,
    barthag = fresh_barthag,
    wab = fresh_wab,
    adj_o = fresh_adj_o,
    adj_o_rk = fresh_adj_o_rk,
    adj_d = fresh_adj_d,
    adj_d_rk = fresh_adj_d_rk,
    adj_t = fresh_adj_t
  ) |>
  select(-starts_with("fresh_"), -team_key)

# Cache direct BartTorvik game stats for conference tournament champions.
game_stats_cache_file <- file.path(
  daily_year_dir, paste0("raw_torvik_game_stats_", date_tag, ".csv")
)
if (file.exists(game_stats_cache_file)) {
  raw_game_stats <- readr::read_csv(
    game_stats_cache_file, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
} else {
  raw_game_stats <- hoopR::torvik_game_stats(year = season_year)
  raw_game_stats <- as.data.frame(raw_game_stats, stringsAsFactors = FALSE)
  temp_game_stats <- paste0(game_stats_cache_file, ".tmp")
  readr::write_csv(raw_game_stats, temp_game_stats)
  if (!file.rename(temp_game_stats, game_stats_cache_file)) {
    if (file.exists(temp_game_stats)) unlink(temp_game_stats)
    stop("Could not save raw BartTorvik game stats immediately: ", game_stats_cache_file)
  }
}
names(raw_game_stats) <- tolower(names(raw_game_stats))
required_game_stats <- c("type", "team", "conf", "opp_conf", "result")
missing_game_stats <- setdiff(required_game_stats, names(raw_game_stats))
if (length(missing_game_stats)) {
  stop("BartTorvik game stats missing: ", paste(missing_game_stats, collapse = ", "),
       ". Raw response is preserved at ", game_stats_cache_file, ".")
}
# BartTorvik game-type codes: 0 = non-conference, 1 = conference,
# 2 = conference tournament, 3 = postseason, 99 = non-DI.
game_type <- suppressWarnings(as.integer(raw_game_stats$type))
result_code <- toupper(substr(trimws(as.character(raw_game_stats$result)), 1, 1))
conference_tournament <- tibble(
  type = game_type,
  team = trimws(as.character(raw_game_stats$team)),
  conf = trimws(as.character(raw_game_stats$conf)),
  opp_conf = trimws(as.character(raw_game_stats$opp_conf)),
  result = result_code
) |>
  filter(type == 2L, !is.na(conf), conf == opp_conf,
         result %in% c("W", "L")) |>
  group_by(conf, team) |>
  summarise(
    tournament_wins = sum(result == "W"),
    tournament_losses = sum(result == "L"),
    .groups = "drop"
  ) |>
  filter(tournament_wins >= 2L, tournament_losses == 0L) |>
  group_by(conf) |>
  filter(n() == 1L) |>
  ungroup() |>
  transmute(conf, champion_team = team, champion_key = team_key(team))

# By March 20 all conference tournaments should be complete. Fail
# visibly if the export does not identify a champion in every conference.
day_now <- as.integer(format(today_et, "%d"))
if (month_now == 3L && day_now >= 20L &&
    dplyr::n_distinct(conference_tournament$conf) != 32L) {
  stop(
    "Expected 32 completed conference tournament champions by March 20, but found ",
    dplyr::n_distinct(conference_tournament$conf),
    ". Check cached BartTorvik game stats and type-2 mapping before using the field."
  )
}

# Add reproducible snapshot metadata and write atomically. Never overwrite an
# existing date's snapshot; the first successful run for that date is retained.
resume$season_year <- season_year
resume$season <- season_label
resume$snapshot_date <- as.character(today_et)
resume$snapshot_timestamp_et <- format(Sys.time(), tz = "America/New_York", usetz = TRUE)
snapshot_file <- file.path(daily_year_dir, paste0("resume_", date_tag, ".csv"))
if (!file.exists(snapshot_file)) {
  temp_snapshot <- paste0(snapshot_file, ".tmp")
  readr::write_csv(resume, temp_snapshot)
  if (!file.rename(temp_snapshot, snapshot_file)) {
    if (file.exists(temp_snapshot)) unlink(temp_snapshot)
    stop("Could not finalize daily resume snapshot: ", snapshot_file)
  }
  message("Saved daily resume snapshot: ", snapshot_file)
} else {
  message("Today's snapshot already exists; preserving it: ", snapshot_file)
}

# Always use the latest valid archived snapshot as the bracket input.
snapshot_files <- list.files(
  daily_year_dir, pattern = "^resume_[0-9]{4}-[0-9]{2}-[0-9]{2}\\.csv$",
  full.names = TRUE
)
if (!length(snapshot_files)) stop("No archived daily resume snapshots were found.")
snapshot_dates <- as.Date(stringr::str_match(basename(snapshot_files),
  "^resume_([0-9]{4}-[0-9]{2}-[0-9]{2})\\.csv$")[, 2])
latest_file <- snapshot_files[which.max(snapshot_dates)]
ratings <- readr::read_csv(latest_file, show_col_types = FALSE)
message("Using latest resume snapshot: ", latest_file)

# Convert either supported resume schema into the shared historical
# feature columns.
if (identical(resume_source_schema, "current_resume")) {
  parse_quad_record <- function(x) {
    m <- stringr::str_match(
      as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$"
    )
    tibble(
      wins = suppressWarnings(as.numeric(m[, 2])),
      losses = suppressWarnings(as.numeric(m[, 3]))
    )
  }
  quad1_record <- parse_quad_record(ratings$quad1)
  quad2_record <- parse_quad_record(ratings$quad2)
  quad3_record <- parse_quad_record(ratings$quad3)
  quad4_record <- parse_quad_record(ratings$quad4)
  ratings$q1_wins <- quad1_record$wins
  ratings$q2_wins <- quad2_record$wins
  ratings$q3q4_losses <- quad3_record$losses + quad4_record$losses
} else {
  ratings$q1_wins <- suppressWarnings(readr::parse_number(as.character(ratings[[resume_q1_col]])))
  ratings$q2_wins <- suppressWarnings(readr::parse_number(as.character(ratings[[resume_q2_col]])))
  ratings$q3q4_losses <- suppressWarnings(readr::parse_number(as.character(ratings[[resume_q34_col]])))
}
ratings <- ratings |>
  mutate(net_rank = suppressWarnings(readr::parse_number(as.character(net))))
ratings <- ratings |>
  mutate(
    across(c(barthag, t_rank, net, wab, adj_o, adj_o_rk,
             adj_d, adj_d_rk, adj_t),
           ~ suppressWarnings(as.numeric(.x)))
  )

# Identify one provisional AQ per conference. Use actual conference win
# percentage first, projected conference record when available, and BARTHAG
# as the final tie-breaker. Before conference play starts, BARTHAG breaks ties.
unmatched_tournament_champions <- conference_tournament |>
  anti_join(
    fresh_ratings |> select(team_key, conf),
    by = c("champion_key" = "team_key", "conf" = "conf")
  )
if (nrow(unmatched_tournament_champions)) {
  stop(
    "Completed conference tournament champion(s) could not be matched ",
    "to the current ratings: ",
    paste(unmatched_tournament_champions$champion_team, collapse = ", "),
    ". Raw CBBData responses are cached; add an alias before rerunning."
  )
}

conference_leaders <- fresh_ratings |>
  left_join(
    conference_tournament |>
      transmute(conf, champion_key, tournament_champion = TRUE),
    by = "conf"
  ) |>
  mutate(
    tournament_champion = if_else(
      is.na(tournament_champion), FALSE, tournament_champion
    ),
    is_tournament_champion = team_key == champion_key
  ) |>
  filter(!is.na(conf), nzchar(conf)) |>
  group_by(conf) |>
  arrange(
    desc(is_tournament_champion),
    desc(conf_win_pct),
    desc(proj_conf_win_pct),
    desc(proj_conf_wins),
    desc(fresh_barthag),
    team,
    .by_group = TRUE
  ) |>
  slice_head(n = 1) |>
  ungroup()

if (nrow(conference_leaders) != 32L) {
  stop(
    "Expected 32 conference leaders for the 32 automatic bids, but found ",
    nrow(conference_leaders),
    ". Check conference labels/alignment. Raw resume and ratings are cached."
  )
}

ratings <- ratings |>
  mutate(team_key = team_key(team)) |>
  left_join(
    conference_leaders |> transmute(team_key, is_auto = TRUE),
    by = "team_key"
  ) |>
  mutate(is_auto = if_else(is.na(is_auto), FALSE, is_auto)) |>
  select(-team_key)

# Match the model's historical feature schema and impute with training medians.
feature_columns <- models$feature_columns
for (v in feature_columns) {
  if (!v %in% names(ratings)) {
    stop("Current resume cannot supply historical model feature: ", v)
  }
  ratings[[v]] <- suppressWarnings(as.numeric(ratings[[v]]))
  med <- models$impute_values[[v]]
  if (is.null(med) || !is.finite(med)) med <- 0
  ratings[[v]][is.na(ratings[[v]])] <- med
}
ratings$selection_probability <- pmin(0.999, pmax(0.001, as.numeric(
  stats::predict(models$selection_model,
    newdata = ratings[, feature_columns, drop = FALSE], type = "response")
)))
ratings$predicted_seed <- as.numeric(stats::predict(
  models$seed_model, newdata = ratings[, feature_columns, drop = FALSE]
))
ratings$predicted_seed <- pmin(16, pmax(1, ratings$predicted_seed))

automatic <- ratings |>
  filter(is_auto) |>
  arrange(desc(selection_probability), predicted_seed)
if (nrow(automatic) != 32L) {
  stop("Matched ", nrow(automatic), " automatic qualifiers; expected 32.")
}
at_large <- ratings |>
  filter(!is_auto) |>
  arrange(desc(selection_probability)) |>
  slice_head(n = 44)
if (nrow(at_large) != 44L) {
  stop("Could only identify ", nrow(at_large), " at-large teams; expected 44.")
}

# Build a 76-team field as 64 main-bracket slots: 52 direct-entry
# teams plus 12 play-in games (24 teams).
automatic <- automatic |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(bid_type_rank = row_number(), opening_round = bid_type_rank > 20L)
at_large <- at_large |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(bid_type_rank = row_number(), opening_round = bid_type_rank > 32L)

field <- bind_rows(
  automatic |> mutate(bid_type = "Automatic"),
  at_large |> mutate(bid_type = "At-Large")
) |>
  distinct(team, .keep_all = TRUE)
if (nrow(field) != 76L) stop("Expected 76 unique teams; generated ", nrow(field), ".")

# Pair each bid type's 12 lowest-ranked teams into six games (weakest vs
# strongest, working inward). This produces six AQ and six at-large games.
play_in <- field |>
  filter(opening_round) |>
  group_by(bid_type) |>
  arrange(bid_type_rank, .by_group = TRUE) |>
  mutate(
    play_in_order = row_number(),
    play_in_game_in_type = pmin(play_in_order, 13L - play_in_order)
  ) |>
  ungroup() |>
  mutate(
    game_offset = if_else(bid_type == "Automatic", 0L, 6L),
    opening_round_game_number = game_offset + play_in_game_in_type,
    opening_round_game = paste0(if_else(bid_type == "Automatic", "AQ", "AL"),
                                "-", play_in_game_in_type),
    region_index = ((opening_round_game_number - 1L) %% 4L) + 1L,
    region = regions[region_index],
    regional_seed = 14L + ((opening_round_game_number - 1L) %/% 4L),
    opening_round_slot = paste0("Play-In for ", regional_seed, "-seed")
  ) |>
  select(team, opening_round_game, opening_round_game_number,
         region, regional_seed, opening_round_slot)

# The 52 direct-entry teams are distributed in seed order, four per seed
# line, giving each region 13 direct-entry seeds (1-13).
direct <- field |>
  filter(!opening_round) |>
  arrange(predicted_seed, desc(selection_probability), team) |>
  mutate(
    direct_rank = row_number(),
    region_index = ((direct_rank - 1L) %% 4L) + 1L,
    region = regions[region_index],
    regional_seed = ((direct_rank - 1L) %/% 4L) + 1L,
    opening_round_game = NA_character_,
    opening_round_game_number = NA_integer_,
    opening_round_slot = NA_character_
  ) |>
  select(team, opening_round_game, opening_round_game_number,
         region, regional_seed, opening_round_slot)

field <- field |>
  left_join(bind_rows(direct, play_in), by = "team") |>
  arrange(match(region, regions), regional_seed, opening_round_game, team) |>
  mutate(
    overall_seed = row_number(),
    logo = NA_character_,
    season_year = season_year,
    season = season_label
  ) |>
  select(
    team, overall_seed, regional_seed, region, bid_type, opening_round,
    opening_round_game, opening_round_game_number, opening_round_slot,
    bid_type_rank, selection_probability, predicted_seed,
    conf, conf_wins, conf_losses, proj_conf_wins, proj_conf_losses,
    net, t_rank, barthag, wab, q1_wins, q2_wins, q3q4_losses,
    adj_o, adj_d, adj_t,
    logo, season_year, season
  ) |>
  arrange(match(region, regions), regional_seed, opening_round_game, team)

if (
  sum(field$opening_round & field$bid_type == "Automatic") != 12L ||
  sum(field$opening_round & field$bid_type == "At-Large") != 12L ||
  sum(!field$opening_round) != 52L ||
  dplyr::n_distinct(field$opening_round_game[!is.na(field$opening_round_game)]) != 12L
) {
  stop("Opening Round validation failed: expected 12 AQ teams, 12 at-large teams, 52 direct-entry teams, and 12 play-in games.")
}
slot_audit <- field |>
  distinct(region, regional_seed) |>
  count(region, name = "slots")
if (nrow(slot_audit) != 4L || any(slot_audit$slots != 16L)) {
  stop("Regional slot validation failed: expected 16 bracket slots per region.")
}

bubble <- ratings |>
  filter(!team %in% field$team) |>
  arrange(desc(selection_probability)) |>
  slice_head(n = 8) |>
  mutate(status = if_else(row_number() <= 4L, "First Four Out", "Next Four Out")) |>
  transmute(team, status, selection_probability, predicted_seed,
            conf, conf_wins, conf_losses, proj_conf_wins, proj_conf_losses,
            net, t_rank, barthag, wab)

readr::write_csv(field, file.path(base_dir, "bracketology_teams.csv"))
readr::write_csv(bubble, file.path(base_dir, "bracketology_bubble.csv"))
jsonlite::write_json(
  list(
    season = season_label,
    season_year = season_year,
    updated_at = format(Sys.time(), tz = "America/New_York", usetz = TRUE),
    snapshot_date = as.character(today_et),
    snapshot_file = latest_file,
    torvik_ratings_file = ratings_cache_file,
    torvik_game_stats_file = game_stats_cache_file,
    torvik_ratings_as_of = date_tag,
    source = "CBBData current resume (with public resume-database fallback) plus direct BartTorvik ratings via hoopR",
    resume_source_schema = resume_source_schema,
    raw_resume_file = raw_resume_file,
    team_sheet_function = "cbbdata::cbd_torvik_current_resume with cbd_torvik_resume_database fallback; hoopR::torvik_ratings",
    conference_function = "BartTorvik ratings con_rec and pro_con_w/pro_con_l; game-stat tournament champion check",
    model_trained_at = if (!is.null(model_meta$trained_at_utc))
      model_meta$trained_at_utc else NA_character_,
    field_size = nrow(field),
    automatic_qualifiers = sum(field$bid_type == "Automatic"),
    at_large = sum(field$bid_type == "At-Large"),
    opening_round_teams = sum(field$opening_round)
  ),
  file.path(base_dir, "bracketology_meta.json"),
  auto_unbox = TRUE, pretty = TRUE, na = "null"
)

message("Daily bracketology saved for ", season_label, ".")
message("Resume snapshot rows: ", nrow(ratings), " | date: ", date_tag)
message("Field: ", nrow(field), " | Automatic: ",
        sum(field$bid_type == "Automatic"), " | At-large: ",
        sum(field$bid_type == "At-Large"))
message("Opening Round teams: ", sum(field$opening_round))
