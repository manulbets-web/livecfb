# cfbd_pull.R
# CollegeFootballData (CFBD) client: games, teams, play-by-play, betting lines.
# Auth: Bearer token from the CFBD_API_KEY environment variable.
# Every request is cached to disk (cache/cfbd/), because the free tier caps
# monthly calls. Completed games never change, so the cache is permanent;
# listings for the current season are refreshed after `max_age_hours`.

suppressPackageStartupMessages({
  library(httr2)
  library(dplyr)
  library(purrr)
})

CFBD_BASE <- "https://api.collegefootballdata.com"

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

cfbd_key <- function() {
  k <- Sys.getenv("CFBD_API_KEY")
  if (!nzchar(k)) {
    stop("No CFBD key found. Run Sys.setenv(CFBD_API_KEY = \"<your key>\") first, ",
         "or add the line CFBD_API_KEY=<your key> to ~/.Renviron and restart R.", call. = FALSE)
  }
  k
}

#' Raw HTTP GET (no cache). Returns parsed JSON.
cfbd_fetch <- function(path, query = list()) {
  req <- request(CFBD_BASE) |>
    req_url_path_append(path) |>
    req_url_query(!!!query) |>
    req_auth_bearer_token(cfbd_key()) |>
    req_user_agent("cfb-spread-ml/0.3") |>
    req_throttle(rate = 2) |>
    req_retry(max_tries = 4,
              is_transient = function(r) resp_status(r) %in% c(429, 500, 502, 503, 504)) |>
    req_error(is_error = function(r) FALSE)
  resp <- req_perform(req)
  st <- resp_status(resp)
  if (st == 401) stop("CFBD rejected the API key (HTTP 401). Check CFBD_API_KEY.", call. = FALSE)
  if (st == 429) stop("CFBD rate limit or monthly quota reached (HTTP 429).", call. = FALSE)
  if (st >= 400) {
    stop(sprintf("CFBD GET /%s -> HTTP %d: %s", path, st,
                 substr(resp_body_string(resp), 1, 300)), call. = FALSE)
  }
  resp_body_json(resp, simplifyVector = FALSE)
}

#' Cached GET.
cfbd_get <- function(path, query = list(), cache_dir = "cache/cfbd", max_age_hours = Inf) {
  query <- query[!vapply(query, is.null, logical(1))]
  qs  <- if (length(query)) paste(names(query), unlist(query), sep = "-", collapse = "_") else "all"
  key <- gsub("[^A-Za-z0-9_.-]+", "_", paste0(path, "__", qs))
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(cache_dir, paste0(key, ".rds"))
  if (file.exists(f)) {
    age <- as.numeric(difftime(Sys.time(), file.mtime(f), units = "hours"))
    if (age < max_age_hours) return(readRDS(f))
  }
  out <- cfbd_fetch(path, query)
  saveRDS(out, f)
  out
}

# ---------------------------------------------------------------------------
# Field helpers: CFBD v2 is camelCase, v1 was snake_case; accept either.
# ---------------------------------------------------------------------------
.f  <- function(x, ...) { for (n in c(...)) { v <- x[[n]]; if (!is.null(v)) return(v) }; NULL }
.fc <- function(x, ...) { v <- .f(x, ...); if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]]) }
.fn <- function(x, ...) { v <- .f(x, ...); if (is.null(v) || length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[[1]])) }

.schema_check <- function(rows, needed, what) {
  if (length(rows) == 0) return(invisible())
  have <- names(rows[[1]])
  miss <- needed[!vapply(needed, function(alts) any(strsplit(alts, "\\|")[[1]] %in% have), logical(1))]
  if (length(miss)) {
    warning(sprintf("CFBD %s response is missing expected fields (%s). Fields present: %s",
                    what, paste(miss, collapse = ", "), paste(have, collapse = ", ")), call. = FALSE)
  }
}

#' Parse ISO-8601 timestamps (with Z, a +hh:mm offset, or none) to unix seconds UTC.
parse_iso <- function(x) {
  x <- as.character(x)
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & nzchar(x)
  if (!any(ok)) return(out)
  y <- x[ok]
  rx_off <- "([+-])([0-9]{2}):?([0-9]{2})$"
  has_off <- grepl(paste0("T.*", rx_off), y)
  off <- rep(0, length(y))
  if (any(has_off)) {
    sgn <- ifelse(sub(paste0(".*", rx_off), "\\1", y[has_off]) == "-", -1, 1)
    hh  <- as.numeric(sub(paste0(".*", rx_off), "\\2", y[has_off]))
    mm  <- as.numeric(sub(paste0(".*", rx_off), "\\3", y[has_off]))
    off[has_off] <- sgn * (hh * 3600 + mm * 60)
    y[has_off] <- sub(rx_off, "", y[has_off])
  }
  y <- sub("Z$", "", y)
  t <- as.numeric(as.POSIXct(y, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"))
  t2 <- as.numeric(as.POSIXct(y, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
  t[is.na(t)] <- t2[is.na(t)]
  out[ok] <- t - off
  out
}

# ---------------------------------------------------------------------------
# Endpoints
# ---------------------------------------------------------------------------

#' Games for one season and season type ("regular" or "postseason").
cfbd_games <- function(season, season_type = "regular", max_age_hours = Inf, ...) {
  rows <- cfbd_get("games", list(year = season, seasonType = season_type),
                   max_age_hours = max_age_hours, ...)
  .schema_check(rows, c("id", "startDate|start_date", "homeTeam|home_team", "awayTeam|away_team"), "games")
  if (length(rows) == 0) return(tibble())
  tibble(
    cfbd_id     = map_dbl(rows, .fn, "id"),
    season      = map_dbl(rows, .fn, "season"),
    week        = map_dbl(rows, .fn, "week"),
    season_type = map_chr(rows, .fc, "seasonType", "season_type"),
    start_ts    = parse_iso(map_chr(rows, .fc, "startDate", "start_date")),
    start_tbd   = map_chr(rows, .fc, "startTimeTBD", "start_time_tbd") %in% c("TRUE", "true"),
    completed   = map_chr(rows, .fc, "completed"),
    home_team   = map_chr(rows, .fc, "homeTeam", "home_team"),
    away_team   = map_chr(rows, .fc, "awayTeam", "away_team"),
    home_points = map_dbl(rows, .fn, "homePoints", "home_points"),
    away_points = map_dbl(rows, .fn, "awayPoints", "away_points"),
    home_class  = map_chr(rows, .fc, "homeClassification", "home_classification", "homeDivision", "home_division"),
    away_class  = map_chr(rows, .fc, "awayClassification", "away_classification", "awayDivision", "away_division")
  ) |>
    mutate(season_type = coalesce(season_type, !!season_type))
}

#' Teams (school, abbreviation, alternate names).
cfbd_teams <- function(...) {
  rows <- cfbd_get("teams", list(), ...)
  .schema_check(rows, c("school", "abbreviation"), "teams")
  if (length(rows) == 0) return(tibble(school = character(), abbreviation = character(), alt_names = list()))
  tibble(
    school       = map_chr(rows, .fc, "school"),
    abbreviation = map_chr(rows, .fc, "abbreviation"),
    alt_names    = map(rows, function(r) {
      a <- unlist(r$alternateNames %||% list(r$alt_name_1, r$alt_name_2, r$alt_name_3,
                                             r$alt_name1, r$alt_name2, r$alt_name3))
      as.character(a[!is.na(a) & nzchar(a)])
    })
  )
}

#' Plays for one game. CFBD /plays needs year + week; team narrows it to one game.
cfbd_plays <- function(season, week, season_type, team, cfbd_id, ...) {
  rows <- cfbd_get("plays", list(year = season, week = week, seasonType = season_type, team = team), ...)
  .parse_plays(rows) |> filter(game_id == cfbd_id)
}

#' Every play in one week for one division ("fbs" also returns FBS-vs-FCS games;
#' FCS-vs-FCS games need "fcs"): one call instead of one per game.
cfbd_plays_week <- function(season, week, season_type, classification = "fbs", ...) {
  rows <- tryCatch(
    cfbd_get("plays", list(year = season, week = week, seasonType = season_type, classification = classification), ...),
    error = function(e) {
      if (!grepl("HTTP 400", conditionMessage(e))) stop(e)
      cfbd_get("plays", list(year = season, week = week, seasonType = season_type), ...)
    })
  .parse_plays(rows)
}

.parse_plays <- function(rows) {
  .schema_check(rows, c("gameId|game_id", "period", "clock", "offense", "home",
                        "offenseScore|offense_score", "wallclock"), "plays")
  if (length(rows) == 0) {
    return(tibble(play_id = numeric(), game_id = numeric(), drive_number = numeric(),
                  play_number = numeric(), period = numeric(), clock_min = numeric(),
                  clock_sec = numeric(), offense = character(), defense = character(),
                  home = character(), away = character(), offense_score = numeric(),
                  defense_score = numeric(), play_type = character(), wallclock = character()))
  }
  tibble(
    play_id       = map_dbl(rows, .fn, "id"),
    game_id       = map_dbl(rows, .fn, "gameId", "game_id"),
    drive_number  = map_dbl(rows, .fn, "driveNumber", "drive_number"),
    play_number   = map_dbl(rows, .fn, "playNumber", "play_number"),
    period        = map_dbl(rows, .fn, "period"),
    clock_min     = map_dbl(rows, function(r) .fn(r$clock %||% list(), "minutes")),
    clock_sec     = map_dbl(rows, function(r) .fn(r$clock %||% list(), "seconds")),
    offense       = map_chr(rows, .fc, "offense"),
    defense       = map_chr(rows, .fc, "defense"),
    home          = map_chr(rows, .fc, "home"),
    away          = map_chr(rows, .fc, "away"),
    offense_score = map_dbl(rows, .fn, "offenseScore", "offense_score"),
    defense_score = map_dbl(rows, .fn, "defenseScore", "defense_score"),
    play_type     = map_chr(rows, .fc, "playType", "play_type"),
    wallclock     = map_chr(rows, .fc, "wallclock")
  )
}

#' Closing spreads + final scores for one season and season type.
#' `spread` is the HOME spread (negative = home favored). One provider is
#' chosen per game by `providers` priority, falling back to the median.
cfbd_lines <- function(season, season_type = "regular",
                       providers = c("consensus", "DraftKings", "ESPN Bet", "Bovada",
                                     "William Hill (New Jersey)", "teamrankings", "numberfire"),
                       ...) {
  rows <- cfbd_get("lines", list(year = season, seasonType = season_type), ...)
  .schema_check(rows, c("homeScore|home_score", "awayScore|away_score", "lines"), "lines")
  if (length(rows) == 0) return(tibble())
  # one provider per game: its spread and (if quoted) its moneylines
  pick <- function(ls) {
    none <- c(spread = NA_real_, home_ml = NA_real_, away_ml = NA_real_)
    if (length(ls) == 0) return(none)
    pv <- tolower(map_chr(ls, .fc, "provider"))
    sp <- map_dbl(ls, .fn, "spread")
    hm <- map_dbl(ls, .fn, "homeMoneyline", "home_moneyline")
    am <- map_dbl(ls, .fn, "awayMoneyline", "away_moneyline")
    for (p in tolower(providers)) {
      i <- which(pv == p & is.finite(sp))
      if (length(i)) return(c(spread = sp[i[1]], home_ml = hm[i[1]], away_ml = am[i[1]]))
    }
    i <- which(is.finite(sp))
    if (length(i)) c(spread = median(sp[i]), home_ml = NA_real_, away_ml = NA_real_) else none
  }
  pk <- map(rows, function(r) pick(r$lines %||% list()))
  tibble(
    cfbd_id    = map_dbl(rows, .fn, "id"),
    season     = map_dbl(rows, .fn, "season"),
    home_team  = map_chr(rows, .fc, "homeTeam", "home_team"),
    away_team  = map_chr(rows, .fc, "awayTeam", "away_team"),
    home_score = map_dbl(rows, .fn, "homeScore", "home_score"),
    away_score = map_dbl(rows, .fn, "awayScore", "away_score"),
    spread     = map_dbl(pk, ~ .x[["spread"]]),
    home_ml    = map_dbl(pk, ~ .x[["home_ml"]]),
    away_ml    = map_dbl(pk, ~ .x[["away_ml"]])
  )
}

#' Drives for one season and season type (all FBS games). One call per season.
cfbd_drives <- function(season, season_type = "regular", ...) {
  rows <- tryCatch(
    cfbd_get("drives", list(year = season, seasonType = season_type, classification = "fbs"), ...),
    error = function(e) {
      if (!grepl("HTTP 400", conditionMessage(e))) stop(e)
      cfbd_get("drives", list(year = season, seasonType = season_type), ...)
    })
  .schema_check(rows, c("gameId|game_id", "startPeriod|start_period", "startTime|start_time",
                        "isHomeOffense|is_home_offense", "startOffenseScore|start_offense_score"), "drives")
  if (length(rows) == 0) return(tibble())
  tm <- function(r, ...) .f(r, ...) %||% list()
  tibble(
    game_id         = map_dbl(rows, .fn, "gameId", "game_id"),
    drive_number    = map_dbl(rows, .fn, "driveNumber", "drive_number"),
    is_home_offense = map_chr(rows, .fc, "isHomeOffense", "is_home_offense") %in% c("TRUE", "true"),
    start_period    = map_dbl(rows, .fn, "startPeriod", "start_period"),
    start_min       = map_dbl(rows, function(r) .fn(tm(r, "startTime", "start_time"), "minutes")),
    start_sec       = map_dbl(rows, function(r) .fn(tm(r, "startTime", "start_time"), "seconds")),
    start_off       = map_dbl(rows, .fn, "startOffenseScore", "start_offense_score"),
    start_def       = map_dbl(rows, .fn, "startDefenseScore", "start_defense_score"),
    result          = map_chr(rows, .fc, "driveResult", "drive_result")
  )
}
