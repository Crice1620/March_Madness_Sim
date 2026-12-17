# Historical NCAA bracketology training data.
# Uses Selection Sunday NCAA NET snapshots and the NCAA tournament bracket.
# 2020 is excluded. Historical field labels and seeds come from the actual bracket.
# Selection model: non-AQ teams only. Seed model: tournament teams only.
#
# Set REFRESH_HISTORICAL=TRUE to redownload source files.

pkgs <- c("httr2","rvest","xml2","chromote","dplyr","readr","stringr","jsonlite","purrr","tibble")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing)) install.packages(missing, repos="https://cloud.r-project.org")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing)) stop("Missing packages: ", paste(missing, collapse=", "))
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(stringr); library(purrr); library(tibble)
})

years <- c(2019L,2021L,2022L,2023L,2024L,2025L,2026L)
dates <- c("2019-03-17","2021-03-14","2022-03-13","2023-03-12",
           "2024-03-17","2025-03-16","2026-03-15")
aq_expected <- c(32L,31L,32L,32L,32L,31L,31L)
names(dates) <- names(aq_expected) <- as.character(years)
root <- "data/bracketology"
hist_dir <- file.path(root,"historical")
model_dir <- file.path(root,"model")
dir.create(hist_dir,recursive=TRUE,showWarnings=FALSE)
dir.create(model_dir,recursive=TRUE,showWarnings=FALSE)
refresh <- identical(toupper(Sys.getenv("REFRESH_HISTORICAL","FALSE")),"TRUE")
ua <- "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 Chrome/128.0 Safari/537.36"

render_html <- function(url) {
  if (!requireNamespace("chromote", quietly=TRUE))
    stop("NCAA page requires browser rendering, but package chromote is not installed.")
  browser <- chromote::ChromoteSession$new()
  on.exit(try(browser$close(),silent=TRUE),add=TRUE)
  browser$Page$navigate(url)
  Sys.sleep(4)
  result <- browser$Runtime$evaluate("document.documentElement.outerHTML")
  html <- result$result$value
  if (is.null(html) || !nzchar(html)) stop("Browser returned an empty page for ",url)
  html
}

get_page_html <- function(url, page_type=c("ranking","index")) {
  page_type <- match.arg(page_type)
  html <- tryCatch(get_text(url),error=function(e) "")
  valid <- FALSE
  if (nzchar(html)) {
    doc <- tryCatch(xml2::read_html(html),error=function(e) NULL)
    if (!is.null(doc)) {
      if (page_type=="index") {
        valid <- length(rvest::html_elements(doc,"a[href*='/selection_rankings/nitty_gritties/']"))>0L
      } else {
        tb <- rvest::html_elements(doc,"table#selection_rankings_nitty_gritty_data_table tbody tr")
        valid <- length(tb)>=300L
      }
    }
  }
  if (!valid) {
    message("Using headless browser rendering for NCAA page: ",url)
    html <- render_html(url)
  }
  html
}

get_text <- function(url) {
  z <- httr2::request(url) |>
    httr2::req_user_agent(ua) |>
    httr2::req_timeout(90) |>
    httr2::req_retry(max_tries=3) |>
    httr2::req_perform()
  httr2::resp_check_status(z)
  httr2::resp_body_string(z)
}

team_key <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- gsub("&"," and ",x,fixed=TRUE)
  x <- gsub("[’']","",x)
  x <- gsub("[^a-z0-9]+"," ",x)
  x <- trimws(gsub("\\s+"," ",x))
  a <- c("university of connecticut"="connecticut","uconn"="connecticut",
         "ole miss"="mississippi","mississippi rebels"="mississippi",
         "mcneese state"="mcneese st","mcneese"="mcneese st",
         "omaha"="nebraska omaha","utah state"="utah st",
         "san diego state"="san diego st","boise state"="boise st",
         "wichita state"="wichita st","north carolina state"="nc state",
         "st marys"="saint marys","miami florida"="miami fl",
         "cal state northridge"="csun","texas a and m"="texas am")
  j <- match(x,names(a))
  x[!is.na(j)] <- unname(a[j[!is.na(j)]])
  x
}

parse_record <- function(x) {
  m <- stringr::str_match(as.character(x),"^\\s*(\\d+)\\s*[-–]\\s*(\\d+)\\s*$")
  tibble(wins=as.numeric(m[,2]),losses=as.numeric(m[,3]))
}

find_rank_id <- function(index_html,target) {
  doc <- xml2::read_html(index_html)
  aa <- rvest::html_elements(doc,"a[href*='/selection_rankings/nitty_gritties/']")
  if (!length(aa)) stop("NCAA rankings index has no nitty-gritty links.")
  x <- purrr::map_dfr(aa,function(a) {
    href <- rvest::html_attr(a,"href")
    row <- rvest::html_element(a,xpath="ancestor::tr[1]")
    row_text <- if(inherits(row,"xml_missing")) "" else rvest::html_text2(row)
    context <- paste(rvest::html_text2(a),row_text)
    id <- stringr::str_match(href,"nitty_gritties/(\\d+)")[,2]
    tibble(id=id,context=context)
  }) |> filter(!is.na(id)) |> distinct(id,.keep_all=TRUE)
  d <- as.Date(target)
  patterns <- c(target,format(d,"%B %d, %Y"),format(d,"%b %d, %Y"),format(d,"%m/%d/%Y"))
  hit <- x |> filter(purrr::map_lgl(context,function(z)
    any(vapply(patterns,function(p) grepl(p,z,fixed=TRUE,ignore.case=TRUE),logical(1)))))
  if (nrow(hit)!=1L) stop("Expected one NCAA ranking ID for ",target,
    "; found ",nrow(hit),". No other date will be substituted.")
  hit$id[[1]]
}

parse_net_page <- function(html,yr,date) {
  doc <- xml2::read_html(html)
  tab <- rvest::html_element(doc,"table#selection_rankings_nitty_gritty_data_table")
  if (inherits(tab,"xml_missing")) {
    tabs <- rvest::html_elements(doc,"table")
    counts <- purrr::map_int(tabs,~length(rvest::html_elements(.x,"tbody tr")))
    if (!length(counts) || max(counts)<300L) stop("NCAA NET page lacks full D-I table for ",yr)
    tab <- tabs[[which.max(counts)]]
  }
  headers <- rvest::html_text2(rvest::html_elements(tab,"thead th"))
  rows <- rvest::html_elements(tab,"tbody tr")
  vals <- purrr::map(rows,function(r) {
    z <- rvest::html_text2(rvest::html_elements(r,"td"))
    if (length(z)<2L) NULL else z
  }) |> purrr::compact()
  if (length(vals)<300L) stop("Only ",length(vals)," NCAA ranking rows for ",yr)
  nc <- max(lengths(vals))
  if (length(headers)!=nc) headers <- c("team",paste0("metric_",seq_len(nc-1L)))
  headers <- make.unique(tolower(gsub("[^a-zA-Z0-9]+","_",headers)))
  m <- matrix(NA_character_,nrow=length(vals),ncol=nc)
  for(i in seq_along(vals)) m[i,seq_along(vals[[i]])] <- vals[[i]]
  z <- as.data.frame(m,stringsAsFactors=FALSE); names(z) <- headers
  tc <- which(names(z)=="team"); if(!length(tc)) tc <- 1L
  raw_team <- z[[tc[[1]]]]
  aq <- grepl("\\(AQ\\)",raw_team,ignore.case=TRUE)
  teams <- trimws(gsub("\\s*\\(AQ\\)","",raw_team,ignore.case=TRUE))
  colval <- function(rx) {
    j <- which(grepl(rx,names(z),ignore.case=TRUE))
    if(length(j)) as.character(z[[j[[1]]]]) else rep(NA_character_,nrow(z))
  }
  out <- tibble(tournament_year=as.integer(yr),selection_date=as.Date(date),
    team=teams,team_key=team_key(teams),net_rank=if(any(grepl("^(net_?rank|rank)$",names(z),ignore.case=TRUE)))
      suppressWarnings(as.numeric(z[[which(grepl("^(net_?rank|rank)$",names(z),ignore.case=TRUE))[1]]]))
      else seq_len(nrow(z)),is_aq=aq,
    record=colval("^(record|overall_record)$"),
    q1=colval("^(q1|quad_?1)$"),q2=colval("^(q2|quad_?2)$"),
    q3=colval("^(q3|quad_?3)$"),q4=colval("^(q4|quad_?4)$"))
  for(v in c("record","q1","q2","q3","q4")) {
    r <- parse_record(out[[v]])
    out[[paste0(v,"_wins")]] <- r$wins
    out[[paste0(v,"_losses")]] <- r$losses
  }
  out <- out |> mutate(overall_wins=record_wins,overall_losses=record_losses) |>
    select(tournament_year,selection_date,team,team_key,net_rank,is_aq,
      overall_wins,overall_losses,q1,q1_wins,q1_losses,q2,q2_wins,q2_losses,
      q3,q3_wins,q3_losses,q4,q4_wins,q4_losses) |>
    distinct(team_key,.keep_all=TRUE)
  n_aq <- sum(out$is_aq,na.rm=TRUE)
  if(n_aq!=aq_expected[[as.character(yr)]])
    stop("NCAA AQ markers for ",yr," = ",n_aq,"; expected ",aq_expected[[as.character(yr)]])
  out
}

parse_bracket <- function(b,yr) {
  if(is.null(b$championships[[1]]$games)) stop("Unexpected NCAA bracket JSON for ",yr)
  out <- purrr::map_dfr(b$championships[[1]]$games,function(g) {
    if(is.null(g$teams)) return(tibble())
    purrr::map_dfr(g$teams,function(t) {
      nm <- t$nameFull
      if(is.null(nm)||!nzchar(nm)) nm <- t$nameShort
      if(is.null(nm)||!nzchar(nm)) return(tibble())
      tibble(team_bracket=as.character(nm),
        team_short=if(is.null(t$nameShort)) NA_character_ else as.character(t$nameShort),
        team_key=team_key(nm),seed=suppressWarnings(as.integer(t$seed)))
    })
  }) |> filter(!is.na(seed),seed>=1L,seed<=16L) |>
    arrange(team_key,seed) |> distinct(team_key,.keep_all=TRUE)
  if(nrow(out)!=68L) stop("NCAA bracket returned ",nrow(out)," seeded teams in ",yr,"; expected 68.")
  out
}

index_file <- file.path(hist_dir,"ncaa_nitty_gritty_index.html")
if(refresh||!file.exists(index_file)) {
  message("Fetching NCAA historical ranking index...")
  writeLines(get_page_html("https://stats.ncaa.org/selection_rankings/nitty_gritties","index"),index_file,useBytes=TRUE)
}
index_html <- paste(readLines(index_file,warn=FALSE,encoding="UTF-8"),collapse="\n")
all_years <- list()

for(yr in years) {
  ys <- as.character(yr)
  net_html_file <- file.path(hist_dir,paste0("ncaa_net_",yr,".html"))
  bracket_file <- file.path(hist_dir,paste0("ncaa_bracket_",yr,".json"))
  if(refresh||!file.exists(net_html_file)) {
    id <- find_rank_id(index_html,dates[[ys]])
    message("Fetching ",yr," Selection Sunday NET snapshot (NCAA page ",id,")...")
    writeLines(get_page_html(paste0("https://stats.ncaa.org/selection_rankings/nitty_gritties/",id),"ranking"),
      net_html_file,useBytes=TRUE)
  }
  if(refresh||!file.exists(bracket_file)) {
    message("Fetching ",yr," official NCAA bracket...")
    writeLines(get_text(paste0("https://ncaa-api.henrygd.me/brackets/basketball-men/d1/",yr)),
      bracket_file,useBytes=TRUE)
  }
  net <- parse_net_page(paste(readLines(net_html_file,warn=FALSE,encoding="UTF-8"),collapse="\n"),
                        yr,dates[[ys]])
  b <- jsonlite::fromJSON(paste(readLines(bracket_file,warn=FALSE),collapse="\n"),
                          simplifyVector=FALSE)
  tourney <- parse_bracket(b,yr)
  miss <- anti_join(tourney,net,by="team_key")
  if(nrow(miss)) stop("Unmatched tournament teams in ",yr,": ",
                      paste(miss$team_bracket,collapse="; "),
                      ". Add explicit aliases; no fuzzy matching.")
  joined <- net |> left_join(tourney |> select(team_key,team_bracket,team_short,seed),by="team_key") |>
    mutate(selected=as.integer(!is.na(seed)),seed=as.integer(seed))
  if(sum(joined$selected)!=68L) stop("Tournament participant count failed for ",yr)
  if(sum(joined$is_aq)!=aq_expected[[ys]]) stop("AQ count failed for ",yr)
  if(sum(joined$selected==1L & joined$is_aq)!=aq_expected[[ys]])
    stop("AQ labels do not match actual tournament field in ",yr)
  write_csv(net,file.path(hist_dir,paste0("net_",yr,".csv")))
  write_csv(tourney,file.path(hist_dir,paste0("tournament_",yr,".csv")))
  all_years[[ys]] <- joined
  message("Validated ",yr,": ",nrow(net)," teams; 68 selected; ",
          sum(joined$is_aq)," AQs; ",sum(joined$selected==1L & !joined$is_aq)," at-large.")
}

hist <- bind_rows(all_years) |> arrange(tournament_year,net_rank)
features <- c("net_rank","overall_wins","overall_losses",
  "q1_wins","q1_losses","q2_wins","q2_losses",
  "q3_wins","q3_losses","q4_wins","q4_losses")
for(v in features) hist[[v]] <- suppressWarnings(as.numeric(hist[[v]]))
impute <- vapply(features,function(v) {
  m <- median(hist[[v]][!hist$is_aq],na.rm=TRUE)
  if(is.finite(m)) m else 0
},numeric(1))
for(v in features) hist[[v]][is.na(hist[[v]])] <- impute[[v]]

# AQs are excluded from at-large model fitting and at-large training labels.
sel_train <- hist |> filter(!is_aq)
if(nrow(sel_train)<1500L||length(unique(sel_train$selected))!=2L)
  stop("Insufficient non-AQ selection training data.")
selection_model <- glm(as.formula(paste("selected ~",paste(features,collapse=" + "))),
  data=sel_train,family=binomial(),control=glm.control(maxit=200))

seed_train <- hist |> filter(selected==1L,!is.na(seed))
if(nrow(seed_train)!=length(years)*68L) stop("Seed training row count is not 68 per season.")
seed_model <- lm(as.formula(paste("seed ~",paste(features,collapse=" + "))),data=seed_train)

write_csv(hist,file.path(hist_dir,"training_data.csv"))
models <- list(selection_model=selection_model,seed_model=seed_model,
  feature_columns=features,impute_values=impute,historical_years=years,
  selection_dates=dates,expected_aqs=aq_expected,
  selection_training_rows=nrow(sel_train),
  selection_training_at_large=sum(sel_train$selected==1L),
  selection_training_not_selected=sum(sel_train$selected==0L),
  seed_training_rows=nrow(seed_train))
saveRDS(models,file.path(model_dir,"bracketology_models.rds"))
meta <- list(trained_at_utc=format(Sys.time(),tz="UTC",usetz=TRUE),
  historical_years=years,excluded_year=2020,
  net_source="NCAA Stats Selection Rankings Nitty Gritty, Selection Sunday",
  bracket_source="NCAA bracket API via ncaa-api.henrygd.me",
  aq_source="(AQ) marker on NCAA Selection Sunday ranking page",
  selection_model="Logistic regression; non-AQs only",
  seed_model="Linear regression; selected tournament teams only",
  feature_columns=features,selection_training_rows=nrow(sel_train),
  selected_non_aq=sum(sel_train$selected==1L),seed_training_rows=nrow(seed_train),
  historical_format="68 teams; daily 2027 projection applies 44 at-large slots to 76-team format")
jsonlite::write_json(meta,file.path(model_dir,"model_meta.json"),auto_unbox=TRUE,pretty=TRUE)
message("Historical data and models completed. Rows=",nrow(hist),
  "; non-AQ training=",nrow(sel_train),"; seed training=",nrow(seed_train))
