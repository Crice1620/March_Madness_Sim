# Daily NCAA bracketology projection.
# Retrieves the CBBData current resume plus same-season resume metrics, caches both,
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

# Authenticate only when credentials are available. Without a key/login,
# skip the helper that requires authentication and use its public resume
# database fallback instead of opening an interactive login prompt.
has_cbb_api_key <- nzchar(Sys.getenv("CBD_API_KEY"))
has_cbb_login <- nzchar(Sys.getenv("CBD_USER")) && nzchar(Sys.getenv("CBD_PW"))
# cbd_torvik_current_resume() accepts either CBD_API_KEY or CBD_USER/CBD_PW.
# No interactive login prompt is used by this scheduled script.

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
  use_current_resume <- has_cbb_api_key || has_cbb_login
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

# CBBData's current-resume helper supplies NET and quadrant records. Its
# published implementation joins some efficiency metrics to a fixed 2024
# ratings table, so supplement it with the same-season CBBData resume database.
# That source provides current BARTHAG, efficiencies, WAB, conference record,
# and projected conference record. No game-result feed is required.
ratings_cache_file <- file.path(
  daily_year_dir, paste0("raw_resume_database_", date_tag, ".csv")
)
if (file.exists(ratings_cache_file)) {
  raw_torvik_ratings <- readr::read_csv(
    ratings_cache_file, col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE, progress = FALSE
  )
} else if (identical(resume_source_schema, "resume_database_fallback")) {
  raw_torvik_ratings <- raw_resume
  temp_ratings <- paste0(ratings_cache_file, ".tmp")
  readr::write_csv(raw_torvik_ratings, temp_ratings)
  if (!file.rename(temp_ratings, ratings_cache_file)) {
    if (file.exists(temp_ratings)) unlink(temp_ratings)
    stop("Could not cache CBBData resume database: ", ratings_cache_file)
  }
} else {
  raw_torvik_ratings <- tryCatch(
    cbbdata::cbd_torvik_resume_database(
      n = 500, min_year = season_year, max_year = season_year
    ),
    error = function(e) {
      stop(
        "CBBData same-season resume database request failed: ",
        conditionMessage(e),
        ". Today's current resume is cached; rerun without repeating it.",
        call. = FALSE
      )
    }
  )
  raw_torvik_ratings <- as.data.frame(raw_torvik_ratings, stringsAsFactors = FALSE)
  if (ncol(raw_torvik_ratings) == 0L) {
    stop("CBBData resume database returned no columns; current resume is cached.")
  }
  temp_ratings <- paste0(ratings_cache_file, ".tmp")
  readr::write_csv(raw_torvik_ratings, temp_ratings)
  if (!file.rename(temp_ratings, ratings_cache_file)) {
    if (file.exists(temp_ratings)) unlink(temp_ratings)
    stop("Could not save raw CBBData resume database immediately: ", ratings_cache_file)
  }
}
names(raw_torvik_ratings) <- tolower(names(raw_torvik_ratings))

first_existing <- function(data, candidates, required = TRUE, label = candidates[[1]]) {
  hit <- candidates[candidates %in% names(data)]
  if (!length(hit)) {
    if (required) {
      stop(
        "CBBData resume database is missing ", label, ". Expected one of: ",
        paste(candidates, collapse = ", "),
        ". Raw response is preserved at ", ratings_cache_file,
        "; fix processing and rerun without another API request.",
        call. = FALSE
      )
    }
    return(NULL)
  }
  hit[[1]]
}
rating_team_col <- first_existing(raw_torvik_ratings, c("team"))
rating_conf_col <- first_existing(raw_torvik_ratings, c("conf"))
rating_rank_col <- first_existing(raw_torvik_ratings, c("rank", "t_rank", "barthag_rk"), label = "T-Rank")
rating_barthag_col <- first_existing(raw_torvik_ratings, c("barthag"))
rating_adj_o_col <- first_existing(raw_torvik_ratings, c("adjoe", "adj_o"))
rating_adj_o_rank_col <- first_existing(raw_torvik_ratings, c("oe_rank", "adj_o_rk"), required = FALSE)
rating_adj_d_col <- first_existing(raw_torvik_ratings, c("adjde", "adj_d"))
rating_adj_d_rank_col <- first_existing(raw_torvik_ratings, c("de_rank", "adj_d_rk"), required = FALSE)
rating_adj_t_col <- first_existing(raw_torvik_ratings, c("adjt", "adj_t", "adj_tempo"))
rating_wab_col <- first_existing(raw_torvik_ratings, c("wab"))
rating_conf_record_col <- first_existing(raw_torvik_ratings, c("con_rec", "conf_rec", "conference_record"))
rating_proj_conf_w_col <- first_existing(raw_torvik_ratings, c("pro_con_w", "proj_conf_wins", "projected_conf_wins"))
rating_proj_conf_l_col <- first_existing(raw_torvik_ratings, c("pro_con_l", "proj_conf_losses", "projected_conf_losses"))

parse_wl_pair <- function(x) {
  m <- stringr::str_match(as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(
    wins = suppressWarnings(as.numeric(m[, 2])),
    losses = suppressWarnings(as.numeric(m[, 3]))
  )
}
current_conf_record <- parse_wl_pair(raw_torvik_ratings[[rating_conf_record_col]])
fresh_ratings <- tibble(
  team = trimws(as.character(raw_torvik_ratings[[rating_team_col]])),
  team_key = team_key(raw_torvik_ratings[[rating_team_col]]),
  conf = as.character(raw_torvik_ratings[[rating_conf_col]]),
  fresh_t_rank = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_rank_col]])),
  fresh_barthag = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_barthag_col]])),
  fresh_adj_o = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_adj_o_col]])),
  fresh_adj_o_rk = if (!is.null(rating_adj_o_rank_col)) suppressWarnings(as.numeric(raw_torvik_ratings[[rating_adj_o_rank_col]])) else NA_real_,
  fresh_adj_d = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_adj_d_col]])),
  fresh_adj_d_rk = if (!is.null(rating_adj_d_rank_col)) suppressWarnings(as.numeric(raw_torvik_ratings[[rating_adj_d_rank_col]])) else NA_real_,
  fresh_adj_t = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_adj_t_col]])),
  fresh_wab = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_wab_col]])),
  conf_wins = current_conf_record$wins,
  conf_losses = current_conf_record$losses,
  proj_conf_wins = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_proj_conf_w_col]])),
  proj_conf_losses = suppressWarnings(as.numeric(raw_torvik_ratings[[rating_proj_conf_l_col]]))
) |>
  mutate(
    conf_games = conf_wins + conf_losses,
    conf_win_pct = if_else(conf_games > 0, conf_wins / conf_games, NA_real_),
    proj_conf_games = proj_conf_wins + proj_conf_losses,
    proj_conf_win_pct = if_else(proj_conf_games > 0, proj_conf_wins / proj_conf_games, NA_real_)
  ) |>
  filter(!is.na(team_key), nzchar(team_key)) |>
  distinct(team_key, .keep_all = TRUE)

if (nrow(fresh_ratings) < 300L || dplyr::n_distinct(fresh_ratings$conf) < 30L) {
  stop(
    "CBBData resume database returned incomplete Division I coverage: ",
    nrow(fresh_ratings), " teams across ", dplyr::n_distinct(fresh_ratings$conf),
    " conferences. Raw response is cached; fix processing and rerun."
  )
}
ratings_match <- mean(team_key(resume$team) %in% fresh_ratings$team_key)
if (!is.finite(ratings_match) || ratings_match < 0.98) {
  stop("Only ", round(100 * ratings_match, 1),
       "% of current-resume teams matched the same-season CBBData resume database. Fix aliases.")
}
resume <- resume |>
  select(-any_of(c("conf_wins", "conf_losses", "proj_conf_wins", "proj_conf_losses"))) |>
  mutate(team_key = team_key(team)) |>
  left_join(
    fresh_ratings |>
      select(team_key, fresh_conf = conf, fresh_t_rank, fresh_barthag,
             fresh_adj_o, fresh_adj_o_rk, fresh_adj_d, fresh_adj_d_rk,
             fresh_adj_t, fresh_wab, conf_wins, conf_losses,
             proj_conf_wins, proj_conf_losses),
    by = "team_key"
  ) |>
  mutate(
    conf = fresh_conf, t_rank = fresh_t_rank, barthag = fresh_barthag,
    wab = fresh_wab, adj_o = fresh_adj_o, adj_o_rk = fresh_adj_o_rk,
    adj_d = fresh_adj_d, adj_d_rk = fresh_adj_d_rk, adj_t = fresh_adj_t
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

# Convert either supported resume schema into the shared historical
# feature columns.
if (all(c("quad1", "quad2", "quad3", "quad4") %in% names(ratings))) {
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
  q1_col <- c("q1_w", "q1w")[c("q1_w", "q1w") %in% names(ratings)][[1]]
  q2_col <- c("q2_w", "q2w")[c("q2_w", "q2w") %in% names(ratings)][[1]]
  q34_col <- c("q3q4_l", "q3q4l", "q3_q4_l")[c("q3q4_l", "q3q4l", "q3_q4_l") %in% names(ratings)][[1]]
  ratings$q1_wins <- suppressWarnings(readr::parse_number(as.character(ratings[[q1_col]])))
  ratings$q2_wins <- suppressWarnings(readr::parse_number(as.character(ratings[[q2_col]])))
  ratings$q3q4_losses <- suppressWarnings(readr::parse_number(as.character(ratings[[q34_col]])))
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
conference_leaders <- fresh_ratings |>
  filter(!is.na(conf), nzchar(conf)) |>
  group_by(conf) |>
  arrange(
    desc(conf_win_pct),
    desc(proj_conf_win_pct),
    desc(proj_conf_wins),
    desc(fresh_barthag),
    team,
    .by_group = TRUE
  ) |>
  slice_head(n = 1) |>
  ungroup()

# Optional manual overrides let an actual conference tournament champion
# replace the regular-season leader without scraping or reconstructing games.
# Leave this file empty during the regular season; add conf/team/reason rows
# as tournaments finish.
current_aq_override_file <- file.path(
  base_dir, "processed", "current_aq_overrides.csv"
)
dir.create(dirname(current_aq_override_file), recursive = TRUE, showWarnings = FALSE)
if (!file.exists(current_aq_override_file)) {
  readr::write_csv(
    tibble(conf = character(), team = character(), reason = character()),
    current_aq_override_file
  )
}
current_aq_overrides <- readr::read_csv(
  current_aq_override_file,
  col_types = readr::cols(.default = readr::col_character()),
  show_col_types = FALSE
)
if (nrow(current_aq_overrides)) {
  required_override_columns <- c("conf", "team", "reason")
  missing_override_columns <- setdiff(required_override_columns, names(current_aq_overrides))
  if (length(missing_override_columns)) {
    stop(
      "Current AQ override file is missing columns: ",
      paste(missing_override_columns, collapse = ", "),
      ". Expected conf, team, reason."
    )
  }
  current_aq_overrides <- current_aq_overrides |>
    mutate(
      conf = trimws(conf),
      team = trimws(team),
      team_key = team_key(team)
    )
  if (anyDuplicated(current_aq_overrides$conf)) {
    stop("Current AQ override file has more than one champion for a conference.")
  }
  override_matches <- current_aq_overrides |>
    left_join(fresh_ratings |> select(team_key, actual_conf = conf), by = "team_key")
  if (any(is.na(override_matches$actual_conf)) ||
      any(override_matches$actual_conf != override_matches$conf)) {
    bad <- override_matches |>
      filter(is.na(actual_conf) | actual_conf != conf)
    stop(
      "Current AQ override team/conference mismatch: ",
      paste(paste0(bad$conf, "=", bad$team), collapse = "; "),
      ". Check spelling and conference abbreviations."
    )
  }
  overridden_leaders <- current_aq_overrides |>
    select(conf, team_key) |>
    left_join(fresh_ratings, by = c("team_key", "conf"))
  conference_leaders <- conference_leaders |>
    filter(!conf %in% current_aq_overrides$conf) |>
    bind_rows(overridden_leaders)
}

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
    
    torvik_ratings_as_of = date_tag,
    source = "CBBData current resume plus same-season CBBData resume database",
    resume_source_schema = resume_source_schema,
    raw_resume_file = raw_resume_file,
    team_sheet_function = "cbbdata::cbd_torvik_current_resume + cbbdata::cbd_torvik_resume_database",
    conference_function = "CBBData con_rec, pro_con_w, and pro_con_l; provisional leader by record/projection/BARTHAG, optional current_aq_overrides.csv for tournament winners",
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
