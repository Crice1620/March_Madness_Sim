# Daily NCAA bracketology projection.
# Retrieves one CBBData current resume snapshot, archives it by date,
# then uses the latest valid snapshot to update the 76-team projection.
# The external scheduler controls when this script runs; no cron is configured here.

cran_packages <- c("dplyr", "readr", "stringr", "jsonlite", "purrr", "tibble", "remotes")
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

# CBBData's current-resume helper joins its efficiency fields to a fixed
# 2024 ratings table. Refresh those fields from CBBData's day-to-day ratings
# archive for the current season. The raw archive response is cached before
# schema validation or any transformation.
ratings_cache_file <- file.path(
  daily_year_dir, paste0("raw_torvik_ratings_archive_", date_tag, ".csv")
)

if (file.exists(ratings_cache_file)) {
  message("Using today's cached raw CBBData ratings archive: ", ratings_cache_file)
  raw_torvik_archive <- readr::read_csv(
    ratings_cache_file,
    show_col_types = FALSE,
    progress = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  )
} else {
  message("Retrieving current-season day-to-day Torvik ratings from CBBData...")
  raw_torvik_archive <- tryCatch(
    cbbdata::cbd_torvik_ratings_archive(year = season_year),
    error = function(e) {
      stop(
        "CBBData Torvik ratings archive request failed for ", season_year, ": ",
        conditionMessage(e),
        ". Today's current resume is already cached; fix the issue and rerun ",
        "without another resume request.",
        call. = FALSE
      )
    }
  )
  raw_torvik_archive <- as.data.frame(raw_torvik_archive, stringsAsFactors = FALSE)
  if (ncol(raw_torvik_archive) == 0L) {
    stop("CBBData ratings archive returned no columns; today's resume is cached.")
  }
  temp_archive <- paste0(ratings_cache_file, ".tmp")
  readr::write_csv(raw_torvik_archive, temp_archive)
  if (!file.rename(temp_archive, ratings_cache_file)) {
    if (file.exists(temp_archive)) unlink(temp_archive)
    stop("Could not save raw CBBData ratings archive immediately: ", ratings_cache_file)
  }
  message("Saved raw CBBData ratings archive immediately: ", ratings_cache_file)
}

names(raw_torvik_archive) <- tolower(names(raw_torvik_archive))
first_existing <- function(data, candidates, required = TRUE, label = candidates[[1]]) {
  hit <- candidates[candidates %in% names(data)]
  if (!length(hit)) {
    if (required) {
      stop(
        "Cached CBBData ratings archive is missing ", label, ". Expected one of: ",
        paste(candidates, collapse = ", "),
        ". Raw response is preserved at ", ratings_cache_file,
        "; fix the processing code and rerun without another API request.",
        call. = FALSE
      )
    }
    return(NULL)
  }
  hit[[1]]
}

date_col <- first_existing(
  raw_torvik_archive, c("date", "as_of_date", "snapshot_date"),
  label = "a daily snapshot date column"
)
# Fail explicitly if the cached archive lacks core documented ratings fields.
archive_required <- c("team", "conf", "barthag", "wab")
archive_missing <- setdiff(archive_required, names(raw_torvik_archive))
if (length(archive_missing)) {
  stop(
    "Cached CBBData ratings archive is missing required fields: ",
    paste(archive_missing, collapse = ", "),
    ". Raw response is preserved at ", ratings_cache_file, "."
  )
}
archive_date <- suppressWarnings(as.Date(
  as.character(raw_torvik_archive[[date_col]]),
  tryFormats = c("%Y-%m-%d", "%Y%m%d", "%m/%d/%Y")
))
if (all(is.na(archive_date))) {
  stop(
    "Could not parse the date column '", date_col,
    "' in the cached CBBData ratings archive. Raw response is preserved at ",
    ratings_cache_file, "."
  )
}
latest_archive_date <- max(archive_date, na.rm = TRUE)
archive_latest <- raw_torvik_archive[archive_date == latest_archive_date, , drop = FALSE]

team_col <- first_existing(archive_latest, c("team"))
conf_col <- first_existing(archive_latest, c("conf"))
rank_col <- first_existing(archive_latest, c("rk", "rank", "barthag_rk", "t_rank"), label = "the BARTHAG/T-Rank rank")
barthag_col <- first_existing(archive_latest, c("barthag"))
adj_o_col <- first_existing(archive_latest, c("adjoe", "adj_o"))
adj_o_rank_col <- first_existing(archive_latest, c("oe_rank", "adj_o_rk"), required = FALSE)
adj_d_col <- first_existing(archive_latest, c("adjde", "adj_d"))
adj_d_rank_col <- first_existing(archive_latest, c("de_rank", "adj_d_rk"), required = FALSE)
adj_t_col <- first_existing(archive_latest, c("adj_tempo", "adjt", "adj_t"))
adj_t_rank_col <- first_existing(archive_latest, c("adj_tempo_rk", "adjt_rk", "adj_t_rk"), required = FALSE)
wab_col <- first_existing(archive_latest, c("wab"))
# Conference records are derived from CBBData's season game stats rather
# than assuming the day-to-day ratings archive contains standings fields.
game_stats_cache_file <- file.path(
  daily_year_dir, paste0("raw_torvik_game_stats_", date_tag, ".csv")
)
if (file.exists(game_stats_cache_file)) {
  message("Using today's cached raw CBBData game stats: ", game_stats_cache_file)
  raw_game_stats <- readr::read_csv(
    game_stats_cache_file, show_col_types = FALSE, progress = FALSE,
    col_types = readr::cols(.default = readr::col_character())
  )
} else {
  message("Retrieving current-season CBBData game stats for conference standings...")
  raw_game_stats <- tryCatch(
    cbbdata::cbd_torvik_game_stats(year = season_year),
    error = function(e) {
      stop(
        "CBBData game-stats request failed for ", season_year, ": ",
        conditionMessage(e),
        ". Today's resume and ratings archive are already cached; rerun after ",
        "fixing the issue without repeating those requests.",
        call. = FALSE
      )
    }
  )
  raw_game_stats <- as.data.frame(raw_game_stats, stringsAsFactors = FALSE)
  if (ncol(raw_game_stats) == 0L) {
    stop("CBBData game stats returned no columns; prior raw responses are cached.")
  }
  temp_game_stats <- paste0(game_stats_cache_file, ".tmp")
  readr::write_csv(raw_game_stats, temp_game_stats)
  if (!file.rename(temp_game_stats, game_stats_cache_file)) {
    if (file.exists(temp_game_stats)) unlink(temp_game_stats)
    stop("Could not save raw CBBData game stats immediately: ", game_stats_cache_file)
  }
  message("Saved raw CBBData game stats immediately: ", game_stats_cache_file)
}
names(raw_game_stats) <- tolower(names(raw_game_stats))
required_game_stats <- c("game_id", "date", "type", "team", "conf", "opp_conf", "pts_scored", "pts_allowed")
missing_game_stats <- setdiff(required_game_stats, names(raw_game_stats))
if (length(missing_game_stats)) {
  stop(
    "Cached CBBData game stats are missing expected columns: ",
    paste(missing_game_stats, collapse = ", "),
    ". Raw response is preserved at ", game_stats_cache_file,
    "; fix processing and rerun without another API request."
  )
}
game_date <- suppressWarnings(as.Date(
  as.character(raw_game_stats$date),
  tryFormats = c("%Y-%m-%d", "%Y%m%d", "%m/%d/%Y")
))
game_rows <- tibble(
  game_id = as.character(raw_game_stats$game_id),
  date = game_date,
  type = tolower(trimws(as.character(raw_game_stats$type))),
  team = trimws(as.character(raw_game_stats$team)),
  conf = as.character(raw_game_stats$conf),
  opp_conf = as.character(raw_game_stats$opp_conf),
  points_for = suppressWarnings(as.numeric(raw_game_stats$pts_scored)),
  points_against = suppressWarnings(as.numeric(raw_game_stats$pts_allowed))
) |>
  filter(
    !is.na(date), date <= today_et,
    !is.na(team), nzchar(team),
    !is.na(conf), nzchar(conf),
    !is.na(opp_conf), conf == opp_conf,
    is.finite(points_for), is.finite(points_against),
    points_for != points_against
  )

# BartTorvik game-stat type is a source label, not a guaranteed enum in
# CBBData's dictionary. Normalize known regular-season and tournament forms,
# and retain the raw labels in the cached file for auditing.
game_rows <- game_rows |>
  mutate(
    game_type = str_replace_all(type, "[^a-z0-9]+", "_"),
    is_conf_tournament = str_detect(
      game_type, "conf.*(tourn|tourney|postseason|\u005ft$)"
    ) | game_type %in% c("conf_t", "conference_tournament"),
    is_regular_conf = (
      str_detect(game_type, "conf") &
        !is_conf_tournament
    )
  )

# Regular-season standings exclude conference tournament games.
conference_games <- game_rows |>
  filter(is_regular_conf) |>
  group_by(team, conf) |>
  summarise(
    conf_wins = sum(points_for > points_against),
    conf_losses = sum(points_for < points_against),
    .groups = "drop"
  ) |>
  mutate(team_key = team_key(team)) |>
  distinct(team_key, .keep_all = TRUE)

# Compare tournament games against the full conference membership from
# the current ratings table. Counting only teams that have already played
# would incorrectly mark an opening-round game as a completed tournament.
conference_sizes <- archive_latest |>
  transmute(conf = as.character(conf), team = as.character(team)) |>
  filter(!is.na(conf), nzchar(conf), !is.na(team), nzchar(team)) |>
  distinct(conf, team) |>
  count(conf, name = "conference_teams")

conference_tournament_games <- game_rows |>
  filter(is_conf_tournament, !is.na(game_id), nzchar(game_id))

conference_tournament <- conference_tournament_games |>
  group_by(conf, team) |>
  summarise(
    tournament_wins = sum(points_for > points_against),
    tournament_losses = sum(points_for < points_against),
    .groups = "drop"
  ) |>
  group_by(conf) |>
  mutate(
    tournament_games = n_distinct(
      conference_tournament_games$game_id[
        conference_tournament_games$conf == first(conf)
      ]
    )
  ) |>
  ungroup() |>
  left_join(conference_sizes, by = "conf") |>
  mutate(tournament_complete = tournament_games == conference_teams - 1L) |>
  filter(tournament_complete) |>
  arrange(conf, tournament_losses, desc(tournament_wins), team) |>
  group_by(conf) |>
  slice_head(n = 1) |>
  ungroup() |>
  transmute(
    conf,
    champion_team = team,
    champion_key = team_key(team)
  )

if (month_now >= 2L && !any(game_rows$is_regular_conf)) {
  stop(
    "CBBData game-stat type values did not identify regular-season ",
    "conference games. Available type values: ",
    paste(sort(unique(game_rows$type)), collapse = ", "),
    ". Raw game stats are cached; update the type mapping before running."
  )
}



# The archive provides projected conference record as a W-L string.
projected_conf_record_col <- first_existing(
  archive_latest, c("proj_conf_rec", "projected_conf_record"),
  required = FALSE
)
projected_conf_record <- if (!is.null(projected_conf_record_col)) {
  m <- stringr::str_match(
    as.character(archive_latest[[projected_conf_record_col]]),
    "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$"
  )
  tibble(
    proj_conf_wins = suppressWarnings(as.numeric(m[, 2])),
    proj_conf_losses = suppressWarnings(as.numeric(m[, 3]))
  )
} else {
  tibble(
    proj_conf_wins = rep(NA_real_, nrow(archive_latest)),
    proj_conf_losses = rep(NA_real_, nrow(archive_latest))
  )
}

fresh_ratings <- tibble(
  team = trimws(as.character(archive_latest[[team_col]])),
  conf = as.character(archive_latest[[conf_col]]),
  fresh_t_rank = suppressWarnings(as.numeric(archive_latest[[rank_col]])),
  fresh_barthag = suppressWarnings(as.numeric(archive_latest[[barthag_col]])),
  fresh_adj_o = suppressWarnings(as.numeric(archive_latest[[adj_o_col]])),
  fresh_adj_o_rk = if (!is.null(adj_o_rank_col)) suppressWarnings(as.numeric(archive_latest[[adj_o_rank_col]])) else NA_real_,
  fresh_adj_d = suppressWarnings(as.numeric(archive_latest[[adj_d_col]])),
  fresh_adj_d_rk = if (!is.null(adj_d_rank_col)) suppressWarnings(as.numeric(archive_latest[[adj_d_rank_col]])) else NA_real_,
  fresh_adj_t = suppressWarnings(as.numeric(archive_latest[[adj_t_col]])),
  fresh_adj_t_rk = if (!is.null(adj_t_rank_col)) suppressWarnings(as.numeric(archive_latest[[adj_t_rank_col]])) else NA_real_,
  fresh_wab = suppressWarnings(as.numeric(archive_latest[[wab_col]])),
  conf_wins = NA_real_,
  conf_losses = NA_real_,
  proj_conf_wins = projected_conf_record$proj_conf_wins,
  proj_conf_losses = projected_conf_record$proj_conf_losses,
  as_of_date = as.character(latest_archive_date)
) |>
  mutate(
    team_key = team_key(team),
    conf_games = conf_wins + conf_losses,
    conf_win_pct = if_else(
      !is.na(conf_games) & conf_games > 0,
      conf_wins / conf_games,
      NA_real_
    ),
    proj_conf_games = proj_conf_wins + proj_conf_losses,
    proj_conf_win_pct = if_else(
      !is.na(proj_conf_games) & proj_conf_games > 0,
      proj_conf_wins / proj_conf_games,
      NA_real_
    )
  ) |>
  filter(!is.na(team_key), nzchar(team_key)) |>
  distinct(team_key, .keep_all = TRUE)

fresh_ratings <- fresh_ratings |>
  select(-conf_wins, -conf_losses) |>
  left_join(
    conference_games |> select(team_key, conf_wins, conf_losses),
    by = "team_key"
  ) |>
  mutate(
    conf_games = conf_wins + conf_losses,
    conf_win_pct = if_else(
      !is.na(conf_games) & conf_games > 0,
      conf_wins / conf_games,
      NA_real_
    )
  )

if (nrow(fresh_ratings) < 300L || dplyr::n_distinct(fresh_ratings$conf) < 30L) {
  stop(
    "CBBData ratings archive returned incomplete Division I coverage: ",
    nrow(fresh_ratings), " teams across ", dplyr::n_distinct(fresh_ratings$conf),
    " conferences. Raw response is preserved."
  )
}

resume$team_key <- team_key(resume$team)
resume <- resume |>
  left_join(
    fresh_ratings |>
      select(
        team_key, fresh_conf = conf, fresh_t_rank, fresh_barthag,
        fresh_wab, fresh_adj_o, fresh_adj_o_rk, fresh_adj_d,
        fresh_adj_d_rk, fresh_adj_t, fresh_adj_t_rk,
        conf_wins, conf_losses, proj_conf_wins, proj_conf_losses
      ),
    by = "team_key"
  )

rating_match_rate <- mean(!is.na(resume$fresh_t_rank))
if (!is.finite(rating_match_rate) || rating_match_rate < 0.98) {
  unmatched <- resume$team[is.na(resume$fresh_t_rank)]
  stop(
    "Only ", round(100 * rating_match_rate, 1),
    "% of current resume teams matched to current-season CBBData ratings. ",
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
# Match the historical Selection Sunday model's feature schema.
# The daily resume contributes NET/quadrant results; the dated ratings archive
# and game stats contribute efficiencies, WAB, and conference records.
ratings$q3q4_losses <- ratings$q3_losses + ratings$q4_losses
ratings <- ratings |>
  mutate(
    net_rank = suppressWarnings(as.numeric(net)),
    overall_wins = q1_wins + q2_wins + q3_wins + q4_wins,
    overall_losses = q1_losses + q2_losses + q3_losses + q4_losses,
    across(c(barthag, t_rank, net, elo, resume, wab_rk, wab,
             adj_o, adj_o_rk, adj_d, adj_d_rk, adj_t, adj_t_rk),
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
    torvik_game_stats_file = game_stats_cache_file,
    torvik_ratings_as_of = as.character(latest_archive_date),
    source = "CBBData cbd_torvik_current_resume plus dated CBBData ratings archive and game stats",
    team_sheet_function = "cbbdata::cbd_torvik_current_resume",
    conference_function = "CBBData game stats: regular-season conference records; completed conf_t tournaments replace regular-season leaders with champions",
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
