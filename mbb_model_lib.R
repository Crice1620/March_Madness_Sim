# mbb_model_lib.R
# Shared by mbb_train.R, any daily prediction script, and the Shiny app.
# Keeping feature construction in ONE place guarantees training and prediction match.

# Per-team, as-of-game features produced by mbb_backfill.R (games_*.csv.gz has them as home_*/away_*;
# team_current_*.csv.gz has them unprefixed)
feat_cols <- c("gp", "adj_off_pre", "adj_def_pre", "adj_net_pre", "off_eff_pre", "def_eff_pre",
               "rec_off_pre", "rec_def_pre", "rec_margin_pre",
               "fg3a_rate_pre", "tov_rate_pre", "orb_rate_pre", "ftr_pre", "drb_rate_pre", "pace_pre",
               "road_margin_pre", "road_wp_pre", "sos_pre", "rest_days", "prior_net",
               "roster_bpm")

# h, a: data frames (same number of rows) with the feat_cols for the home / away team.
# neutral: 0/1 scalar or vector. Returns the model's feature data frame.
matchup_features <- function(h, a, neutral) {
  cols <- setdiff(feat_cols, "gp")
  out <- lapply(cols, function(cn) h[[cn]] - a[[cn]])
  names(out) <- paste0(cols, "_diff")
  out <- as.data.frame(out)
  out$min_gp     <- pmin(h$gp, a$gp)            # how much to trust the in-season numbers
  out$pace_avg   <- (h$pace_pre + a$pace_pre) / 2
  out$is_neutral <- as.numeric(neutral)
  out
}

# Predicted home margin. For neutral games "home" is arbitrary, so average both orientations.
predict_margin <- function(model, feature_names, h, a, neutral = FALSE) {
  f <- function(x, y) {
    m <- as.matrix(matchup_features(x, y, as.numeric(neutral))[, feature_names, drop = FALSE])
    predict(model, xgboost::xgb.DMatrix(m))
  }
  if (isTRUE(as.logical(neutral))) (f(h, a) - f(a, h)) / 2 else f(h, a)
}

# Model-based team rating: expected margin vs. an average D1 team on a neutral floor.
# team_current: rows from team_current_<season>.csv.gz
model_ratings <- function(model, feature_names, team_current) {
  tc  <- as.data.frame(team_current)
  avg <- as.data.frame(lapply(tc[feat_cols], function(x) mean(x, na.rm = TRUE)))
  avg <- avg[rep(1, nrow(tc)), , drop = FALSE]
  tc$rating <- predict_margin(model, feature_names, tc[feat_cols], avg, neutral = TRUE)
  tc[order(-tc$rating), c("team_id", "team_abbrev", "team_name", "rating")]
}

# ---- Team valuation (minute-weighted player value) --------------------------------------------
# Team Value = sum_i( Player Value_i x M_i ),  M_i = minutes_i / 200   (40-minute game, 5 x 40 = 200)
#   value   : player BPM
#   minutes : the player's minutes per TEAM game (an injured/out player is simply given 0 via `out`)
#   out     : logical, TRUE = injured / out of the rotation -> M_i = 0, so the team value drops by that
#             player's share and is NOT re-normalised (the missing minutes count as an average, 0-BPM player).
# The result is a minutes-weighted average BPM. Multiply by 5 to read it as points per 100 possessions
# better than an average D1 team (five players on the floor).
team_value <- function(value, minutes, out = FALSE, game_minutes = 200) {
  m <- dplyr::coalesce(as.numeric(minutes), 0) / game_minutes
  m <- m * (!as.logical(out))
  sum(dplyr::coalesce(as.numeric(value), 0) * m)
}

# Shift a team's roster_bpm feature (from team_current) when some players are out:
# removes exactly their value x minute-share, leaving everyone else's share where it was.
roster_bpm_after_outs <- function(base_roster_bpm, value, minutes, out) {
  base_roster_bpm - (team_value(value, minutes) - team_value(value, minutes, out = out))
}


# Resolve external school names through hoopR's ESPN team directory.
# School-only, short, and mascot-inclusive names all map to one display-name key.
resolve_espn_team_keys <- function(team_names, team_directory) {
  d <- as.data.frame(team_directory, stringsAsFactors = FALSE)
  if (!all(c("team_id", "display_name") %in% names(d))) {
    stop("ESPN team directory must contain team_id and display_name.")
  }
  canonical <- team_key(d$display_name)
  fields <- intersect(c("team", "short_name", "display_name", "location", "name"), names(d))
  alias_rows <- lapply(fields, function(field) {
    data.frame(alias = team_key(d[[field]]), canonical = canonical,
               stringsAsFactors = FALSE)
  })
  if ("mascot" %in% names(d)) {
    # Register every directory school-name field paired with its mascot.
    # This creates an unambiguous full-name alias even when the school-only
    # alias (for example, "Appalachian State") collides with another ESPN
    # abbreviation. Include display_name: it is the canonical field and was
    # previously omitted from the mascot-qualified aliases.
    for (field in fields) {
      alias_rows[[length(alias_rows) + 1L]] <- data.frame(
        alias = team_key(paste(d[[field]], d$mascot)), canonical = canonical,
        stringsAsFactors = FALSE
      )
    }
  }
  aliases <- dplyr::bind_rows(alias_rows) |>
    dplyr::filter(!is.na(alias), nzchar(alias), !is.na(canonical), nzchar(canonical)) |>
    dplyr::distinct(alias, canonical)
  # Ambiguous short aliases (for example, an unqualified "Miami") are not
  # allowed to select an arbitrary school.
  counts <- aliases |> dplyr::count(alias, name = "n")
  aliases <- aliases |> dplyr::inner_join(counts |> dplyr::filter(n == 1L), by = "alias")
  alias_map <- stats::setNames(aliases$canonical, aliases$alias)

  # ESPN's historical directory has several abbreviated school names that
  # collide under prefix matching. Resolve these using the directory mascot
  # plus a school-specific discriminator, then register the source spellings.
  add_directory_alias <- function(source_names, mascot_name, school_pattern = NULL) {
    if (!"mascot" %in% names(d)) return(invisible(NULL))
    mascot_key <- team_key(mascot_name)
    rows <- which(team_key(d$mascot) == mascot_key)
    if (!is.null(school_pattern)) {
      rows <- rows[grepl(school_pattern, canonical[rows], fixed = TRUE)]
    }
    targets <- unique(canonical[rows])
    if (length(targets) == 1L) {
      alias_map[team_key(source_names)] <<- targets
    }
    invisible(NULL)
  }
  add_directory_alias(c("Seattle Redhawks", "Seattle U Redhawks"), "Redhawks", "seattle")

  # These two schools remain unresolved in the historical runs because the
  # mascot field in some ESPN directory seasons is abbreviated/inconsistent.
  # Resolve against the canonical school display name instead of mascot text.
  add_school_alias <- function(source_names, school_pattern) {
    # Search the normalized canonical ESPN display names directly. This avoids
    # NA values and inconsistent abbreviations in the auxiliary directory fields.
    hit <- !is.na(canonical) &
      grepl(school_pattern, canonical, fixed = TRUE)
    targets <- unique(canonical[hit & nzchar(canonical)])
    if (length(targets) == 1L) {
      source_keys <- team_key(source_names)
      alias_map[source_keys] <<- rep(targets, length(source_keys))
    } else {
      warning(
        "Could not uniquely resolve ESPN directory school alias for ",
        paste(source_names, collapse = ", "),
        "; matching canonical targets: ",
        paste(targets, collapse = " | ")
      )
    }
    invisible(NULL)
  }

  add_directory_alias(c("Louisiana Ragin Cajuns", "Louisiana-Lafayette Ragin Cajuns", "Louisiana Lafayette"), "Ragin Cajuns")
  add_directory_alias(c("Louisiana-Monroe Warhawks", "Louisiana Monroe Warhawks", "UL Monroe", "ULM"), "Warhawks", "monroe")

  # Resolve school-name collisions/abbreviations through the ESPN directory.
  # Build explicit full-name aliases from the canonical display names. Do not
  # rely on the optional mascot/short_name fields: their contents vary by year.
  # ESPN uses "App State Mountaineers", not "Appalachian State".
  add_school_alias(
    c("Appalachian State Mountaineers", "Appalachian St."),
    "app state"
  )
  add_school_alias("San Jose State Spartans", "san jose")
  add_school_alias(c("Ohio State Buckeyes", "Ohio St."), "ohio state")
  add_school_alias(c("Kent State Golden Flashes", "Kent St."), "kent state")

  # Last-resort source-name matching: some ESPN year directories expose these
  # schools under a shortened display_name. Match the distinctive school
  # phrase against every directory text field and resolve to its display_name.
  # This is deliberately done after the unique-alias map is built, so it can
  # repair aliases discarded as ambiguous without changing other schools.
  force_school_alias <- function(source_names, pattern) {
    searchable <- do.call(paste, c(
      lapply(d[intersect(c("display_name", "team", "short_name", "location", "name", "mascot"),
                         names(d))], function(x) ifelse(is.na(x), "", as.character(x))),
      sep = " "
    ))
    rows <- grepl(pattern, tolower(searchable), fixed = TRUE)
    targets <- unique(canonical[rows & !is.na(canonical) & nzchar(canonical)])
    if (length(targets) == 1L) {
      alias_map[team_key(source_names)] <<- rep(targets, length(source_names))
    }
  }
  force_school_alias(
    c("Appalachian State Mountaineers", "Appalachian St."),
    "appalachian"
  )
  force_school_alias("San Jose State Spartans", "san jose")

  # ESPN directory rows can abbreviate the school in display_name while
  # retaining the identifying mascot or location in another field. Resolve
  # Appalachian State by its unique Mountaineers mascot and San Jose State by
  # its location plus Spartan mascot; then register the exact source labels.
  force_alias_from_fields <- function(source_names, field_patterns) {
    available <- intersect(names(field_patterns), names(d))
    if (!length(available)) return(invisible(NULL))
    hit <- rep(TRUE, nrow(d))
    for (field in available) {
      value <- tolower(ifelse(is.na(d[[field]]), "", as.character(d[[field]])))
      hit <- hit & grepl(field_patterns[[field]], value)
    }
    targets <- unique(canonical[hit & !is.na(canonical) & nzchar(canonical)])
    if (length(targets) == 1L) {
      alias_map[team_key(source_names)] <<- rep(targets, length(source_names))
    }
    invisible(NULL)
  }
  force_alias_from_fields(
    c("Appalachian State Mountaineers", "Appalachian St."),
    c(mascot = "mountaineer")
  )
  force_alias_from_fields(
    "San Jose State Spartans",
    c(location = "san jose", mascot = "spartan")
  )
  force_alias_from_fields(
    "San Jose State Spartans",
    c(display_name = "san jose", mascot = "spartan")
  )

  # Current NCAA NET labels for four schools are not represented by the
  # ESPN directory's canonical display_name spelling. Resolve them using
  # multiple identifying fields from the same directory row (school text
  # plus mascot), then store the exact NCAA source spelling as an alias.
  force_alias_by_row_text <- function(source_names, required_terms) {
    searchable_fields <- intersect(
      c("display_name", "team", "short_name", "location", "name", "mascot"),
      names(d)
    )
    searchable <- tolower(do.call(paste, c(
      lapply(d[searchable_fields], function(x) {
        ifelse(is.na(x), "", as.character(x))
      }),
      sep = " "
    )))
    hit <- rep(TRUE, nrow(d))
    for (term in required_terms) {
      hit <- hit & grepl(term, searchable, fixed = TRUE)
    }
    targets <- unique(canonical[hit & !is.na(canonical) & nzchar(canonical)])
    if (length(targets) == 1L) {
      alias_map[team_key(source_names)] <<- rep(targets, length(source_names))
    } else {
      warning(
        "Could not uniquely resolve ESPN directory alias for ",
        paste(source_names, collapse = ", "),
        "; matching canonical targets: ",
        paste(targets, collapse = " | ")
      )
    }
    invisible(NULL)
  }

  force_alias_by_row_text("Col. of Charleston", c("charleston", "cougar"))
  force_alias_by_row_text("N.C. A&T", c("aggie", "north carolina"))
  force_alias_by_row_text("Southeastern La.", c("louisiana", "lion"))
  force_alias_by_row_text("Ark.-Pine Bluff", c("pine bluff", "lion"))
  force_alias_by_row_text("Middle Tenn.", c("middle tennessee", "blue raider"))
  force_alias_by_row_text("Southeast Mo. St.", c("southeast missouri", "redhawk"))
  force_alias_by_row_text("Alcorn", c("alcorn", "brave"))
  # NCAA NET lists Louisiana and Louisiana-Monroe as separate schools. Resolve
  # these exact source labels using each school's identifying mascot so the
  # shared "Louisiana" prefix cannot map both programs to the same ESPN key.
  force_alias_by_row_text("Louisiana", c("louisiana", "ragin cajun"))
  force_alias_by_row_text("Louisiana Monroe", c("louisiana", "warhawk"))

  # NCAA NET uses compact school abbreviations that differ from ESPN's
  # directory labels. Resolve these against the full directory text, requiring
  # exactly one matching ESPN school. Also explicitly disambiguate schools
  # whose shared prefixes/aliases can otherwise collide.
  ncaa_directory_aliases <- list(
    c("NIU", "northern illinois"),
    c("Western Mich.", "western michigan"),
    c("Eastern Mich.", "eastern michigan"),
    c("Northern Ariz.", "northern arizona"),
    c("Col. of Charleston", "college of charleston"),
    c("A&M-Corpus Christi", "corpus christi"),
    c("Western Caro.", "western carolina"),
    c("N.C. A&T", "north carolina a and t"),
    c("Central Mich.", "central michigan"),
    c("UNI", "northern iowa"),
    c("Southeastern La.", "southeastern louisiana"),
    c("West Ga.", "west georgia"),
    c("Central Conn. St.", "central connecticut"),
    c("UIW", "incarnate word"),
    c("Western Ill.", "western illinois"),
    c("N.C. Central", "north carolina central"),
    c("Eastern Ill.", "eastern illinois"),
    c("UMES", "maryland eastern shore"),
    c("Ark.-Pine Bluff", "arkansas pine bluff"),
    c("Ole Miss", "ole miss"),
    c("Southern Ill.", "southern illinois"),
    c("Southern Ind.", "southern indiana"),
    c("Southern U.", "southern university"),
    c("Mississippi Val.", "mississippi valley")
  )
  for (entry in ncaa_directory_aliases) {
    force_school_alias(entry[[1]], entry[[2]])
  }

  vapply(as.character(team_names), function(nm) {
    if (is.na(nm) || !nzchar(trimws(nm))) return(NA_character_)
    cleaned <- tolower(trimws(as.character(nm)))
    cleaned <- iconv(cleaned, from = "", to = "ASCII//TRANSLIT", sub = "")
    cleaned <- gsub("&", " and ", cleaned, fixed = TRUE)
    cleaned <- gsub("[’']", "", cleaned)
    tokens <- strsplit(trimws(gsub("[^a-z0-9]+", " ", cleaned)), " ", fixed = TRUE)[[1]]
    candidates <- vapply(seq_along(tokens), function(n) {
      team_key(paste(tokens[seq_len(n)], collapse = " "))
    }, character(1))
    matched <- which(candidates %in% names(alias_map))
    if (!length(matched)) return(NA_character_)
    longest <- max(matched)
    mapped <- unique(unname(alias_map[candidates[matched[matched == longest]]]))
    if (length(mapped) == 1L) mapped else NA_character_
  }, character(1))
}


# Read and standardize a full Bart Torvik Team Sheets CSV. Historical exports
# have a grouped first header row and repeated table headers; the live export
# has a single header row. Both are normalized to the same 17-column schema.
read_torvik_teamsheets <- function(path, tournament_year, snapshot_date = NA) {
  if (!file.exists(path)) {
    stop("Torvik Team Sheets file not found: ", path, call. = FALSE)
  }

  read_source <- function(skip_rows) {
    tryCatch(
      readr::read_csv(
        path,
        skip = skip_rows,
        show_col_types = FALSE,
        progress = FALSE,
        name_repair = "minimal",
        locale = readr::locale(encoding = "Latin1")
      ),
      error = function(e) NULL
    )
  }

  raw <- read_source(0L)
  if (is.null(raw) || tolower(trimws(names(raw)[[1]])) != "rk") {
    raw <- read_source(1L)
  }
  if (is.null(raw)) {
    stop("Could not read Torvik Team Sheets CSV: ", path)
  }

  # Historical exports changed schema over time:
  # 2019-2023: 16 columns (no WAB; legacy Sag column)
  # 2024:      15 columns (no WAB or legacy Sag)
  # 2025+:     17 columns (WAB and TRK)
  source_n <- ncol(raw)
  if (!source_n %in% c(15L, 16L, 17L)) {
    stop("Unsupported Torvik Team Sheets column count (", source_n, "): ", path)
  }

  source <- as.data.frame(raw, stringsAsFactors = FALSE)
  if (source_n == 17L) {
    names(source) <- c(
      "Rk", "Team_raw", "NET", "KPI", "SOR", "WAB", "Resume_Avg",
      "BPI", "KP", "TRK", "Quality_Avg",
      "Q1A_Record", "Q1_Record", "Q2_Record", "Q1Q2_Record",
      "Q3_Record", "Q4_Record"
    )
  } else if (source_n == 16L) {
    names(source) <- c(
      "Rk", "Team_raw", "NET", "KPI", "SOR", "Resume_Avg",
      "BPI", "KP", "Legacy_Sag", "Quality_Avg",
      "Q1A_Record", "Q1_Record", "Q2_Record", "Q1Q2_Record",
      "Q3_Record", "Q4_Record"
    )
    source$WAB <- NA_real_
    source$TRK <- NA_real_
  } else {
    names(source) <- c(
      "Rk", "Team_raw", "NET", "KPI", "SOR", "Resume_Avg",
      "BPI", "KP", "Quality_Avg",
      "Q1A_Record", "Q1_Record", "Q2_Record", "Q1Q2_Record",
      "Q3_Record", "Q4_Record"
    )
    source$WAB <- NA_real_
    source$TRK <- NA_real_
  }
  raw <- source[, c(
    "Rk", "Team_raw", "NET", "KPI", "SOR", "WAB", "Resume_Avg",
    "BPI", "KP", "TRK", "Quality_Avg",
    "Q1A_Record", "Q1_Record", "Q2_Record", "Q1Q2_Record",
    "Q3_Record", "Q4_Record"
  ), drop = FALSE]

  # Old exports repeat the header row between sections. Keep only ranked teams.
  raw$Rk <- suppressWarnings(as.numeric(raw$Rk))
  raw <- raw[is.finite(raw$Rk), , drop = FALSE]
  raw$Team_raw <- trimws(as.character(raw$Team_raw))
  # Torvik appends a projected seed / First Four marker to some team labels.
  raw$Team <- sub("\\s+(?:[0-9]{1,2}|F4[OI])$", "", raw$Team_raw,
                  ignore.case = TRUE, perl = TRUE)

  numeric_columns <- c(
    "NET", "KPI", "SOR", "WAB", "Resume_Avg",
    "BPI", "KP", "TRK", "Quality_Avg"
  )
  for (nm in numeric_columns) {
    raw[[nm]] <- suppressWarnings(as.numeric(raw[[nm]]))
  }

  parse_record <- function(x) {
    m <- stringr::str_match(
      as.character(x),
      "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$"
    )
    tibble::tibble(
      wins = suppressWarnings(as.numeric(m[, 2])),
      losses = suppressWarnings(as.numeric(m[, 3]))
    )
  }

  out <- tibble::tibble(
    tournament_year = as.integer(tournament_year),
    snapshot_date = as.Date(snapshot_date),
    Rk = raw$Rk,
    Team = raw$Team,
    NET = raw$NET,
    KPI = raw$KPI,
    SOR = raw$SOR,
    WAB = raw$WAB,
    Resume_Avg = raw$Resume_Avg,
    BPI = raw$BPI,
    KP = raw$KP,
    TRK = raw$TRK,
    Quality_Avg = raw$Quality_Avg
  )

  for (q in c("Q1A", "Q1", "Q2", "Q3", "Q4")) {
    record_col <- paste0(q, "_Record")
    rec <- parse_record(raw[[record_col]])
    out[[paste0(q, "_wins")]] <- rec$wins
    out[[paste0(q, "_losses")]] <- rec$losses
    total <- rec$wins + rec$losses
    out[[paste0(q, "_pct")]] <- ifelse(
      total > 0, rec$wins / total, 0
    )
  }
  rec_q12 <- parse_record(raw$Q1Q2_Record)
  out$Q1Q2_wins <- rec_q12$wins
  out$Q1Q2_losses <- rec_q12$losses

  required_numeric <- c(
    "NET", "KPI", "SOR", "Resume_Avg",
    "BPI", "KP", "Quality_Avg",
    unlist(lapply(c("Q1A", "Q1", "Q2", "Q3", "Q4"),
                  function(q) c(paste0(q, "_wins"), paste0(q, "_losses"))))
  )
  if (nrow(out) < 300L || nrow(out) > 400L ||
      anyNA(out$Team) || any(!nzchar(out$Team)) ||
      anyNA(out[, required_numeric, drop = FALSE]) ||
      anyDuplicated(out$Team) || anyDuplicated(out$NET)) {
    stop(
      "Torvik Team Sheets validation failed for ", tournament_year,
      ": rows=", nrow(out),
      ", duplicate teams=", anyDuplicated(out$Team),
      ", duplicate NET ranks=", anyDuplicated(out$NET),
      ". Check the raw file: ", path
    )
  }

  out
}

# ---------------------------------------------------------------------------
# Bracketology metrics from hoopR game-level team box scores
# ---------------------------------------------------------------------------
# These are transparent, game-derived résumé metrics. WAB follows the NCAA's
# NET-45 reference-team concept, with expected-win probabilities estimated
# from historical game outcomes, opponent NET ranks and game location.
bracketology_team_metrics <- function(team_box, team_directory, net_snapshot, as_of_date) {
  required <- c("game_id", "game_date", "team_id",
                "team_home_away", "team_score", "opponent_team_id",
                "opponent_team_score", "field_goals_attempted",
                "offensive_rebounds", "turnovers", "free_throws_attempted")
  missing <- setdiff(required, names(team_box))
  if (length(missing)) stop("hoopR team_box missing columns: ",
                            paste(missing, collapse = ", "))
  g <- as.data.frame(team_box)
  g$game_date <- as.Date(g$game_date)
  g <- g[!is.na(g$game_date) & g$game_date <= as.Date(as_of_date), , drop = FALSE]
  g$team_score <- as.numeric(g$team_score)
  g$opponent_team_score <- as.numeric(g$opponent_team_score)
  g$poss <- pmax(1, as.numeric(g$field_goals_attempted) -
    as.numeric(g$offensive_rebounds) + as.numeric(g$turnovers) +
    0.475 * as.numeric(g$free_throws_attempted))
  g$off_eff <- 100 * g$team_score / g$poss
  g$def_eff <- 100 * g$opponent_team_score / g$poss
  g$margin <- g$team_score - g$opponent_team_score
  g$win <- as.integer(g$margin > 0)
  g$close_game <- abs(g$margin) <= 5
  # Build the crosswalk from hoopR's ESPN team directory. Its team IDs
  # connect the game rows to display_name (school + mascot), avoiding
  # fragile matching of abbreviated school-only game labels.
  directory_required <- c("team_id", "display_name")
  directory_missing <- setdiff(directory_required, names(team_directory))
  if (length(directory_missing)) {
    stop("hoopR espn_mbb_teams lookup missing columns: ",
         paste(directory_missing, collapse = ", "))
  }
  directory <- as.data.frame(team_directory) |>
    dplyr::transmute(
      team_id = as.character(team_id),
      team_key = team_key(display_name)
    ) |>
    dplyr::filter(!is.na(team_key), nzchar(team_key)) |>
    dplyr::distinct(team_id, .keep_all = TRUE)
  g$team_key <- directory$team_key[match(as.character(g$team_id), directory$team_id)]
  g$opponent_key <- directory$team_key[
    match(as.character(g$opponent_team_id), directory$team_id)
  ]
  net_snapshot$team_key <- resolve_espn_team_keys(net_snapshot$Team, team_directory)

  # Preserve source-level diagnostics before dropping game rows that cannot
  # be crosswalked through the ESPN directory.
  raw_team_box <- as.data.frame(team_box)
  raw_team_box$team_id <- as.character(raw_team_box$team_id)
  raw_team_box$opponent_team_id <- as.character(raw_team_box$opponent_team_id)
  directory_ids <- as.character(directory$team_id)
  unmatched_game_team_ids <- setdiff(
    unique(c(raw_team_box$team_id, raw_team_box$opponent_team_id)),
    directory_ids
  )
  g <- g[!is.na(g$team_key) & !is.na(g$opponent_key), , drop = FALSE]
  if (!nrow(g)) {
    stop("No hoopR games matched the NET team list on or before ",
         as.Date(as_of_date), ". Check the 2019 team-name crosswalk.")
  }

  # Opponent-adjusted efficiency: iterative least-squares decomposition of
  # observed game efficiency into team offense, opponent defense and venue.
  teams <- sort(unique(c(g$team_key, g$opponent_key)))
  idx <- match(g$team_key, teams)
  opp_idx <- match(g$opponent_key, teams)
  home <- as.numeric(tolower(g$team_home_away) == "home")
  fit_eff <- function(y) {
    # Build the fixed-effect design matrix explicitly. Using lm(y ~ factor(...))
    # can fail when a historical snapshot contains only one observed level
    # after team-name matching; model.matrix then attempts to apply contrasts
    # to a one-level factor. Numeric indicator columns avoid that failure and
    # make the reference-team coding explicit.
    n_team <- length(teams)
    team_ind <- diag(n_team)[idx, , drop = FALSE]
    opp_ind <- diag(n_team)[opp_idx, , drop = FALSE]
    design <- cbind(
      intercept = 1,
      if (n_team > 1L) team_ind[, -1L, drop = FALSE],
      if (n_team > 1L) opp_ind[, -1L, drop = FALSE],
      home = home
    )
    fit <- stats::lm.fit(x = design, y = y)
    co <- fit$coefficients
    team_eff <- rep(0, n_team)
    names(team_eff) <- teams
    if (n_team > 1L) {
      team_cols <- seq.int(2L, n_team)
      team_eff[-1L] <- co[team_cols]
    }
    team_eff[!is.finite(team_eff)] <- 0
    team_eff
  }
  off <- fit_eff(g$off_eff)
  def_component <- fit_eff(g$def_eff)
  # For defensive efficiency lower is better, so invert its fitted team effect.
  net_eff <- off - def_component
  g$team_net <- net_snapshot$NET[match(g$team_key, net_snapshot$team_key)]
  g$opp_net <- net_snapshot$NET[match(g$opponent_key, net_snapshot$team_key)]

  # Fit an expected-win model from actual D-I results, using both teams' NET
  # ranks and the venue from each team's perspective. The hypothetical bubble
  # team is always NET No.45; this is independent of the selection model and
  # does not use scoring margin or efficiency.
  g$site <- tolower(trimws(as.character(g$team_home_away)))
  g$site[!g$site %in% c("home", "away", "neutral")] <- NA_character_
  wab_training <- g[
    is.finite(g$team_net) & is.finite(g$opp_net) &
      !is.na(g$win) & !is.na(g$site),
    c("win", "team_net", "opp_net", "site"),
    drop = FALSE
  ]
  if (nrow(wab_training) < 100L ||
      length(unique(wab_training$team_net)) < 5L ||
      length(unique(wab_training$opp_net)) < 5L) {
    stop("Not enough matched D-I games/NET variation to fit the WAB expected-win model.")
  }
  wab_training$site <- factor(wab_training$site, levels = c("home", "neutral", "away"))
  wab_fit <- stats::glm(
    win ~ splines::ns(team_net, df = 4) +
      splines::ns(opp_net, df = 4) + site,
    data = wab_training,
    family = stats::binomial()
  )
  if (!isTRUE(wab_fit$converged) || any(!is.finite(stats::coef(wab_fit)))) {
    stop("NET/location WAB expected-win regression failed to converge.")
  }

  # Q1A uses the men's NET thresholds: home 1-15, neutral 1-25, away 1-40.
  # Non-D-I opponents have no NET rank and are excluded from Q1A and WAB.
  q1a_cutoff <- ifelse(g$site == "home", 15,
                       ifelse(g$site == "neutral", 25,
                              ifelse(g$site == "away", 40, NA_real_)))
  g$is_q1a <- is.finite(g$opp_net) & !is.na(q1a_cutoff) &
    g$opp_net >= 1 & g$opp_net <= q1a_cutoff

  team_rows <- lapply(teams, function(k) {
    z <- g[g$team_key == k, , drop = FALSE]
    z <- z[order(z$game_date), , drop = FALSE]
    n <- nrow(z)
    if (!n) return(NULL)
    z_wab <- z[is.finite(z$opp_net) & !is.na(z$site), , drop = FALSE]
    expected_bubble <- if (nrow(z_wab)) {
      stats::predict(
        wab_fit,
        newdata = data.frame(
          team_net = rep(45, nrow(z_wab)),
          opp_net = z_wab$opp_net,
          site = factor(z_wab$site, levels = c("home", "neutral", "away"))
        ),
        type = "response"
      )
    } else numeric(0)
    q1a_games <- z[z$is_q1a %in% TRUE, , drop = FALSE]
    q1a_wins <- sum(q1a_games$win == 1L, na.rm = TRUE)
    q1a_losses <- sum(q1a_games$win == 0L, na.rm = TRUE)
    tibble::tibble(
      team_key = k,
      game_count = n,
      net_efficiency = unname(net_eff[k]),
      sos_proxy = mean(z$opp_net, na.rm = TRUE),
      WAB = sum(z_wab$win - expected_bubble, na.rm = TRUE),
      Q1A_wins = q1a_wins,
      Q1A_losses = q1a_losses,
      Q1A_pct = if (q1a_wins + q1a_losses > 0) {
        q1a_wins / (q1a_wins + q1a_losses)
      } else 0,
      last10_net_eff = mean((z$off_eff - z$def_eff)[tail(seq_len(n), 10)], na.rm = TRUE),
      last10_win_pct = mean(z$win[tail(seq_len(n), 10)], na.rm = TRUE),
      close_win_pct = if (any(z$close_game)) mean(z$win[z$close_game]) else 0.5,
      margin_sd = if (n > 1) stats::sd(z$margin) else 0
    )
  })
  result <- dplyr::bind_rows(team_rows) |>
    # Game-level hoopR data also includes non-D-I opponents. Keep those games
    # in the efficiency calculations above, but only emit teams present in
    # this season's D-I NET snapshot for the historical predictor join.
    dplyr::filter(team_key %in% net_snapshot$team_key)

  unresolved_net <- net_snapshot[is.na(net_snapshot$team_key) |
    !nzchar(net_snapshot$team_key), , drop = FALSE]
  missing_metric_keys <- setdiff(
    net_snapshot$team_key[!is.na(net_snapshot$team_key) &
      nzchar(net_snapshot$team_key)],
    result$team_key
  )
  if (nrow(unresolved_net)) {
    stop(
      "Could not resolve these NCAA NET schools to the ESPN directory: ",
      paste(unresolved_net$Team, collapse = "; "),
      ". Add a verified directory alias before calculating metrics."
    )
  }
  if (length(missing_metric_keys)) {
    directory_names <- directory |>
      dplyr::left_join(
        as.data.frame(team_directory) |>
          dplyr::transmute(
            team_id = as.character(team_id),
            display_name = as.character(display_name)
          ),
        by = "team_id"
      )
    missing_schools <- net_snapshot |>
      dplyr::filter(team_key %in% missing_metric_keys) |>
      dplyr::transmute(school = Team, team_key) |>
      dplyr::left_join(
        directory_names |>
          dplyr::select(team_key, directory_display_name = display_name),
        by = "team_key"
      )
    missing_ids <- directory |>
      dplyr::filter(team_key %in% missing_metric_keys) |>
      dplyr::left_join(directory_names |>
        dplyr::select(team_id, display_name), by = "team_id")
    raw_counts <- raw_team_box |>
      dplyr::count(team_id, name = "team_box_rows")
    missing_ids <- missing_ids |>
      dplyr::left_join(raw_counts, by = c("team_id" = "team_id"))
    stop(
      "hoopR game data did not produce metrics for ", length(missing_metric_keys),
      " NET teams. Missing schools: ",
      paste(paste0(missing_schools$school, " [", missing_schools$team_key, "]"),
            collapse = "; "),
      ". Matching ESPN directory IDs: ",
      paste(paste0(missing_ids$display_name, " (ID ", missing_ids$team_id,
                   ", team-box rows ", dplyr::coalesce(missing_ids$team_box_rows, 0L), ")"),
            collapse = "; "),
      ". Game IDs absent from ESPN directory (sample): ",
      paste(head(unmatched_game_team_ids, 20), collapse = ", "),
      ". This is a source coverage/ID issue, not a NET-name alias issue."
    )
  }
  attr(result, "espn_team_directory") <- team_directory
  result
}


# Read PEARatings' live D-I Team Sheets page and normalize it to the same
# feature schema used by the historical Torvik snapshots.
# PEARatings reports ordinal ranks (1 = best), so WAB is negated here to
# preserve the model's existing convention that larger WAB values are better.
read_pearatings_teamsheets <- function(path, tournament_year, snapshot_date = NA) {
  if (!file.exists(path)) {
    stop("PEARatings Team Sheets HTML not found: ", path, call. = FALSE)
  }

  doc <- rvest::read_html(path)
  rows <- rvest::html_elements(doc, "tr")
  row_cells <- lapply(rows, function(row) rvest::html_elements(row, "th, td"))
  row_text <- lapply(row_cells, function(cells) {
    vapply(cells, function(cell) trimws(rvest::html_text2(cell)), character(1))
  })

  normalize_header <- function(x) {
    gsub("[^a-z0-9]+", "", tolower(trimws(x)))
  }
  header_idx <- which(vapply(row_text, function(x) {
    h <- normalize_header(x)
    # PEARatings currently labels both averages simply "AVG"; identify the
    # actual header by its stable metric names and Q1-Q4 labels.
    required <- c("team", "record", "net", "wab", "sor", "kpi", "pcr",
                  "bt", "kp", "bpi", "tsr", "q1", "q2", "q3", "q4")
    all(required %in% h)
  }, logical(1)))
  if (!length(header_idx)) {
    stop("Could not locate the PEARatings Team Sheets table header in: ", path)
  }
  header_idx <- header_idx[[1]]
  header_cells <- row_text[[header_idx]]
  current_layout <- all(c("q1", "q2", "q3", "q4") %in% normalize_header(header_cells))

  parse_record <- function(x) {
    m <- stringr::str_match(
      as.character(x), "^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$"
    )
    c(wins = suppressWarnings(as.numeric(m[, 2])),
      losses = suppressWarnings(as.numeric(m[, 3])))
  }

  parse_quads <- function(x) {
    x <- gsub("\\u00a0", " ", as.character(x))
    x <- gsub("[[:space:]]+", " ", x)
    matches <- stringr::str_match_all(
      x, "(?i)Q([1-4])\\s*[:：]?\\s*(\\d+)\\s*[-–]\\s*(\\d+)"
    )[[1]]
    result <- matrix(NA_real_, nrow = 4L, ncol = 2L,
                     dimnames = list(paste0("Q", 1:4), c("wins", "losses")))
    if (nrow(matches)) {
      for (j in seq_len(nrow(matches))) {
        q <- suppressWarnings(as.integer(matches[j, 2]))
        if (q %in% 1:4) result[q, ] <- as.numeric(matches[j, 3:4])
      }
    } else {
      pairs <- stringr::str_match_all(
        x, "(?<![A-Za-z0-9])(\\d+)\\s*[-–]\\s*(\\d+)(?![A-Za-z0-9])"
      )[[1]]
      if (nrow(pairs) >= 4L) {
        result[,] <- matrix(as.numeric(pairs[1:4, 2:3]), nrow = 4L, byrow = TRUE)
      }
    }
    if (anyNA(result)) return(NULL)
    result
  }

  parsed_rows <- list()
  for (i in seq.int(header_idx + 1L, length(rows))) {
    values <- row_text[[i]]
    cells <- row_cells[[i]]

    if (current_layout) {
      # Current PEARatings table: logo, team, record, 11 rating fields,
      # then four separate Q1-Q4 W-L cells (18 cells total).
      if (length(cells) != 18L) next
      team_col <- 2L
      quad <- matrix(NA_real_, nrow = 4L, ncol = 2L,
                     dimnames = list(paste0("Q", 1:4), c("wins", "losses")))
      for (q in 1:4) {
        rec <- parse_record(values[[14L + q]])
        quad[q, ] <- rec
      }
      metric_cols <- c(NET=4L, WAB_rank=5L, SOR=6L, KPI=7L, PCR=8L,
                       Resume_Avg=9L, BT=10L, KP=11L, BPI=12L,
                       TSR=13L, Quality_Avg=14L)
      metric_values <- stats::setNames(
        suppressWarnings(as.numeric(values[unname(metric_cols)])),
        names(metric_cols)
      )
    } else {
      # Compatibility with the older compact 15-column export.
      if (length(cells) != 15L) next
      team_col <- 2L
      quad <- parse_quads(values[[15L]])
      if (is.null(quad)) next
      metric_cols <- c(NET=4L, WAB_rank=5L, SOR=6L, KPI=7L, PCR=8L,
                       Resume_Avg=9L, BT=10L, KP=11L, BPI=12L,
                       TSR=13L, Quality_Avg=14L)
      metric_values <- stats::setNames(
        suppressWarnings(as.numeric(values[unname(metric_cols)])),
        names(metric_cols)
      )
    }

    team_link <- rvest::html_element(cells[[team_col]], "a")
    team_name <- if (inherits(team_link, "xml_missing")) {
      trimws(values[[team_col]])
    } else {
      trimws(rvest::html_text2(team_link))
    }
    if (is.na(team_name) || !nzchar(team_name) || anyNA(metric_values) || anyNA(quad)) next

    parsed_rows[[length(parsed_rows) + 1L]] <- tibble::tibble(
      Team = team_name,
      Record = values[[3]],
      NET = metric_values[["NET"]],
      WAB_rank = metric_values[["WAB_rank"]],
      SOR = metric_values[["SOR"]],
      KPI = metric_values[["KPI"]],
      PCR = metric_values[["PCR"]],
      Resume_Avg = metric_values[["Resume_Avg"]],
      BT = metric_values[["BT"]],
      KP = metric_values[["KP"]],
      BPI = metric_values[["BPI"]],
      TSR = metric_values[["TSR"]],
      Quality_Avg = metric_values[["Quality_Avg"]],
      Q1_wins = quad["Q1", "wins"], Q1_losses = quad["Q1", "losses"],
      Q2_wins = quad["Q2", "wins"], Q2_losses = quad["Q2", "losses"],
      Q3_wins = quad["Q3", "wins"], Q3_losses = quad["Q3", "losses"],
      Q4_wins = quad["Q4", "wins"], Q4_losses = quad["Q4", "losses"]
    )
  }

  source <- dplyr::bind_rows(parsed_rows)
  if (nrow(source) < 300L || nrow(source) > 400L) {
    stop("PEARatings Team Sheets returned ", nrow(source),
         " parsed teams; expected 300-400. Check the table row layout and quad records.")
  }
  if (anyNA(source$Team) || any(!nzchar(source$Team)) ||
      anyDuplicated(source$Team)) {
    stop("PEARatings Team Sheets contains blank or duplicate team names.")
  }

  numeric_cols <- c(
    "NET", "WAB_rank", "SOR", "KPI", "PCR", "Resume_Avg",
    "BT", "KP", "BPI", "TSR", "Quality_Avg",
    "Q1_wins", "Q1_losses", "Q2_wins", "Q2_losses",
    "Q3_wins", "Q3_losses", "Q4_wins", "Q4_losses"
  )
  bad_rows <- !stats::complete.cases(source[, numeric_cols, drop = FALSE])
  if (any(bad_rows)) {
    stop("PEARatings metrics/Quads contain missing or non-numeric values for: ",
         paste(head(source$Team[bad_rows], 15), collapse = ", "))
  }
  if (anyDuplicated(source$NET)) {
    stop("PEARatings Team Sheets contains duplicate NET ranks.")
  }

  out <- tibble::tibble(
    tournament_year = as.integer(tournament_year),
    snapshot_date = as.Date(snapshot_date),
    Rk = source$NET,
    Team = source$Team,
    NET = source$NET,
    KPI = source$KPI,
    SOR = source$SOR,
    WAB = -source$WAB_rank,
    WAB_source_rank = source$WAB_rank,
    Resume_Avg = source$Resume_Avg,
    BPI = source$BPI,
    KP = source$KP,
    TRK = source$BT,
    Quality_Avg = source$Quality_Avg,
    Q1A_wins = NA_real_,
    Q1A_losses = NA_real_,
    Q1A_pct = NA_real_,
    Q1_wins = source$Q1_wins,
    Q1_losses = source$Q1_losses,
    Q1_pct = ifelse(source$Q1_wins + source$Q1_losses > 0,
                    source$Q1_wins / (source$Q1_wins + source$Q1_losses), 0),
    Q2_wins = source$Q2_wins,
    Q2_losses = source$Q2_losses,
    Q2_pct = ifelse(source$Q2_wins + source$Q2_losses > 0,
                    source$Q2_wins / (source$Q2_wins + source$Q2_losses), 0),
    Q3_wins = source$Q3_wins,
    Q3_losses = source$Q3_losses,
    Q3_pct = ifelse(source$Q3_wins + source$Q3_losses > 0,
                    source$Q3_wins / (source$Q3_wins + source$Q3_losses), 0),
    Q4_wins = source$Q4_wins,
    Q4_losses = source$Q4_losses,
    Q4_pct = ifelse(source$Q4_wins + source$Q4_losses > 0,
                    source$Q4_wins / (source$Q4_wins + source$Q4_losses), 0),
    Q1Q2_wins = source$Q1_wins + source$Q2_wins,
    Q1Q2_losses = source$Q1_losses + source$Q2_losses,
    source = "PEARatings"
  )

  if (anyNA(out[, c(
    "NET", "KPI", "SOR", "WAB", "Resume_Avg", "BPI", "KP", "TRK",
    "Quality_Avg", "Q1_wins", "Q1_losses", "Q2_wins", "Q2_losses",
    "Q3_wins", "Q3_losses", "Q4_wins", "Q4_losses"
  )])) {
    stop("PEARatings Team Sheets failed standardized feature validation.")
  }
  out
}
