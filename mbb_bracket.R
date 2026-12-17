# Daily NCAA bracketology projection.
# Retrieves one CBBData current resume snapshot, archives it by date,
# then uses the latest valid snapshot to update the 76-team projection.
# The external scheduler controls when this script runs; no cron is configured here.

cran_packages <- c("dplyr", "readr", "stringr", "jsonlite", "purrr", "tibble", "remotes", "DBI", "duckdb")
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
    "saint marys california" = "saint marys",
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

# CBBData needs persistent credentials in the environment used by the
# external scheduler. Do not put credentials in this script or repository.
has_cbb_api_key <- nzchar(Sys.getenv("CBD_API_KEY"))
has_cbb_login <- nzchar(Sys.getenv("CBD_USER")) && nzchar(Sys.getenv("CBD_PW"))
if (!has_cbb_api_key && !has_cbb_login) {
  stop(
    "CBBData authentication is not configured. Provide either CBD_API_KEY, ",
    "or both CBD_USER and CBD_PW, in the .Renviron/environment used by ",
    "your external scheduler. An existing API key does not require the ",
    "username/password variables.",
    call. = FALSE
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
  message("Retrieving current Bart Torvik resume from CBBData...")
  raw_resume <- tryCatch(
    cbbdata::cbd_torvik_current_resume(),
    error = function(e) {
      stop("CBBData current resume request failed: ", conditionMessage(e), call. = FALSE)
    }
  )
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
required_resume_columns <- c(
  "team", "conf", "net", "barthag", "t_rank", "elo", "resume",
  "wab_rk", "wab", "quad1", "quad2", "quad3", "quad4",
  "adj_o", "adj_o_rk", "adj_d", "adj_d_rk", "adj_t", "adj_t_rk"
)
missing_resume_columns <- setdiff(required_resume_columns, names(resume))
if (length(missing_resume_columns)) {
  stop(
    "Cached CBBData current resume is missing expected columns: ",
    paste(missing_resume_columns, collapse = ", "),
    ". Raw response is preserved at ", raw_resume_file,
    "; fix the processing code and rerun without another CBBData request."
  )
}
resume$team <- trimws(as.character(resume$team))
resume$conf <- as.character(resume$conf)
resume <- resume |>
  filter(!is.na(team), nzchar(team)) |>
  distinct(team, .keep_all = TRUE)
if (nrow(resume) < 300L) {
  stop("CBBData returned only ", nrow(resume),
       " teams; expected a full Division I resume table. Snapshot not saved.")
}

# CBBData's current-resume helper currently joins some efficiency fields
# from a fixed 2024 season. Refresh those fields from current-season Bart Torvik
# data published by the independently maintained public mirror documented at
# https://github.com/llimllib/nba_data. Its daily pipeline fetches Torvik's
# season team-results CSV and publishes the parsed table in a DuckDB database.
# This preserves the current CBBData NET/quadrant resume while refreshing
# BARTHAG, adjusted efficiencies, WAB, and conference records from the current
# season's Torvik results.
ratings_cache_file <- file.path(
  daily_year_dir, paste0("raw_torvik_ratings_", date_tag, ".csv")
)

if (file.exists(ratings_cache_file)) {
  message("Using today's cached Torvik season ratings: ", ratings_cache_file)
  fresh_ratings <- readr::read_csv(
    ratings_cache_file,
    show_col_types = FALSE,
    progress = FALSE
  )
} else {
  message("Retrieving current-season Torvik ratings from the daily data mirror...")
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")

  tryCatch(
    {
      DBI::dbExecute(con, "INSTALL httpfs")
      DBI::dbExecute(con, "LOAD httpfs")
      DBI::dbExecute(
        con,
        paste0(
          "ATTACH 'https://basketball-data.billmill.org/ncaam/ncaam.duckdb' ",
          "AS ncaam (READ_ONLY)"
        )
      )
    },
    error = function(e) {
      stop(
        "Could not connect to the public Torvik data mirror: ",
        conditionMessage(e),
        ". No additional CBBData request is needed; the raw CBBData resume ",
        "for today is already cached."
      )
    }
  )

  fresh_ratings <- tryCatch(
    DBI::dbGetQuery(
      con,
      sprintf(
        paste(
          "SELECT team, conf, barthag, adj_oe AS adj_o, adj_de AS adj_d,",
          "adj_tempo AS adj_t, wab, wins, losses, conf_wins, conf_losses,",
          "proj_conf_wins, proj_conf_losses, as_of_date",
          "FROM ncaam.torvik_team_results WHERE season = %d"
        ),
        season_year
      )
    ),
    error = function(e) {
      DBI::dbDisconnect(con, shutdown = TRUE)
      stop(
        "Could not query current-season Torvik team results for ",
        season_year, ": ", conditionMessage(e),
        ". The raw CBBData resume is cached, so rerunning today will not ",
        "repeat that request."
      )
    }
  )
  DBI::dbDisconnect(con, shutdown = TRUE)

  if (!nrow(fresh_ratings) || !all(c(
    "team", "conf", "barthag", "adj_o", "adj_d", "adj_t", "wab",
    "wins", "losses", "conf_wins", "conf_losses",
    "proj_conf_wins", "proj_conf_losses", "as_of_date"
  ) %in% names(fresh_ratings))) {
    stop(
      "The Torvik mirror returned an empty or unexpected season table. ",
      "The raw CBBData resume is already cached."
    )
  }

  # Save the ratings response before team matching, freshness checks, or
  # conference-leader processing. A later failure will not re-query today.
  temp_ratings <- paste0(ratings_cache_file, ".tmp")
  readr::write_csv(fresh_ratings, temp_ratings)
  if (!file.rename(temp_ratings, ratings_cache_file)) {
    if (file.exists(temp_ratings)) unlink(temp_ratings)
    stop("Could not cache raw Torvik ratings response: ", ratings_cache_file)
  }
  message("Saved raw current-season Torvik ratings: ", ratings_cache_file)
}

fresh_ratings <- fresh_ratings |>
  mutate(
    team = trimws(as.character(team)),
    team_key = team_key(team),
    fresh_conf = as.character(conf),
    fresh_barthag = as.numeric(barthag),
    fresh_t_rank = dplyr::min_rank(desc(fresh_barthag)),
    fresh_wab = as.numeric(wab),
    fresh_adj_o = as.numeric(adj_o),
    fresh_adj_o_rk = dplyr::min_rank(desc(fresh_adj_o)),
    fresh_adj_d = as.numeric(adj_d),
    fresh_adj_d_rk = dplyr::min_rank(fresh_adj_d),
    fresh_adj_t = as.numeric(adj_t),
    fresh_adj_t_rk = dplyr::min_rank(desc(fresh_adj_t)),
    conf_wins = as.numeric(conf_wins),
    conf_losses = as.numeric(conf_losses),
    conf_win_pct = if_else(
      is.na(conf_wins) | is.na(conf_losses) | conf_wins + conf_losses == 0,
      NA_real_,
      conf_wins / (conf_wins + conf_losses)
    ),
    projected_conf_win_pct = if_else(
      is.na(proj_conf_wins) | is.na(proj_conf_losses) |
        proj_conf_wins + proj_conf_losses == 0,
      NA_real_,
      as.numeric(proj_conf_wins) /
        (as.numeric(proj_conf_wins) + as.numeric(proj_conf_losses))
    ),
    overall_win_pct = if_else(
      is.na(wins) | is.na(losses) | wins + losses == 0,
      NA_real_,
      as.numeric(wins) / (as.numeric(wins) + as.numeric(losses))
    ),
    leader_win_pct = coalesce(
      conf_win_pct, projected_conf_win_pct, overall_win_pct
    ),
    as_of_date = as.Date(as_of_date)
  ) |>
  filter(!is.na(team_key), nzchar(team_key)) |>
  distinct(team_key, .keep_all = TRUE)

ratings_as_of <- max(fresh_ratings$as_of_date, na.rm = TRUE)
if (!is.finite(as.numeric(ratings_as_of))) {
  stop("Torvik ratings table has no valid as_of_date.")
}
ratings_age <- as.integer(today_et - ratings_as_of)
if (is.na(ratings_age) || ratings_age < 0L || ratings_age > 4L) {
  stop(
    "Torvik ratings mirror is stale or future-dated. Latest as_of_date: ",
    ratings_as_of, " (", ratings_age, " days from today's date). ",
    "No bracket will be produced from stale ratings."
  )
}
if (nrow(fresh_ratings) < 300L || dplyr::n_distinct(fresh_ratings$conf) < 30L) {
  stop(
    "Torvik ratings mirror returned incomplete Division I coverage: ",
    nrow(fresh_ratings), " teams across ",
    dplyr::n_distinct(fresh_ratings$conf), " conferences."
  )
}

resume$team_key <- team_key(resume$team)
resume <- resume |>
  left_join(
    fresh_ratings |>
      select(
        team_key, fresh_conf, fresh_t_rank, fresh_barthag, fresh_wab,
        fresh_adj_o, fresh_adj_o_rk, fresh_adj_d, fresh_adj_d_rk,
        fresh_adj_t, fresh_adj_t_rk, conf_wins, conf_losses,
        conf_win_pct, as_of_date
      ),
    by = "team_key"
  )

rating_match_rate <- mean(!is.na(resume$fresh_t_rank))
if (!is.finite(rating_match_rate) || rating_match_rate < 0.98) {
  unmatched <- resume$team[is.na(resume$fresh_t_rank)]
  stop(
    "Only ", round(100 * rating_match_rate, 1),
    "% of current resume teams matched to current-season Torvik ratings. ",
    "Unmatched examples: ", paste(head(unmatched, 15), collapse = ", "),
    ". Fix aliases before producing a bracket."
  )
}

resume <- resume |>
  mutate(
    conf = fresh_conf,
    t_rank = fresh_t_rank,
    barthag = fresh_barthag,
    wab = fresh_wab,
    adj_o = fresh_adj_o,
    adj_o_rk = fresh_adj_o_rk,
    adj_d = fresh_adj_d,
    adj_d_rk = fresh_adj_d_rk,
    adj_t = fresh_adj_t,
    adj_t_rk = fresh_adj_t_rk
  ) |>
  select(-starts_with("fresh_"), -team_key)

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

# Convert the resume's quadrant records into the feature names used by the
# historical selection and seeding models.
parse_record <- function(x) {
  m <- stringr::str_match(as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}
for (q in c("quad1", "quad2", "quad3", "quad4")) {
  rec <- parse_record(ratings[[q]])
  ratings[[paste0("q", sub("quad", "", q), "_wins")]] <- rec$wins
  ratings[[paste0("q", sub("quad", "", q), "_losses")]] <- rec$losses
}
ratings <- ratings |>
  mutate(
    net_rank = suppressWarnings(as.numeric(net)),
    overall_wins = q1_wins + q2_wins + q3_wins + q4_wins,
    overall_losses = q1_losses + q2_losses + q3_losses + q4_losses,
    across(c(barthag, t_rank, net, elo, resume, wab_rk, wab,
             adj_o, adj_o_rk, adj_d, adj_d_rk, adj_t, adj_t_rk),
           ~ suppressWarnings(as.numeric(.x)))
  )

# Identify current conference leaders from the same current-season
# Torvik table. This avoids a second scraping endpoint and guarantees that
# conference records and efficiency ratings use the same season snapshot.
conference_leaders <- fresh_ratings |>
  filter(!is.na(conf), !is.na(leader_win_pct)) |>
  group_by(conf) |>
  arrange(desc(leader_win_pct), desc(fresh_barthag), .by_group = TRUE) |>
  slice_head(n = 1) |>
  ungroup() |>
  select(team, team_key, conf, leader_win_pct, fresh_barthag)

if (nrow(conference_leaders) != 32L) {
  stop(
    "Expected 32 current-season conference leaders but found ",
    nrow(conference_leaders),
    ". Check the Torvik conference labels and current alignment."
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
    net, t_rank, barthag, elo, resume, wab_rk, wab,
    quad1, quad2, quad3, quad4, adj_o, adj_d, adj_t,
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
            net, t_rank, barthag, resume, wab_rk, wab, conf)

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
    torvik_ratings_as_of = as.character(ratings_as_of),
    source = "CBBData cbd_torvik_current_resume plus Torvik conference standings",
    team_sheet_function = "cbbdata::cbd_torvik_current_resume",
    conference_function = "Torvik team-results conference records",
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
