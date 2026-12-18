# kalshi_pull.R
# Pull CFB spread ladders + winner markets from Kalshi's public market-data API
# and assemble a per-minute snapshot table for the stage-1 probit fit.
#
# Endpoints used (all public, no auth):
#   GET /markets                                   (live tier, paginated)
#   GET /historical/markets                        (settled before cutoff, paginated)
#   GET /series/{series}/markets/{ticker}/candlesticks   (live tier)
#   GET /historical/markets/{ticker}/candlesticks        (historical tier)
# Candlestick prices are dollar strings ("0.5600") in yes_bid / yes_ask
# sub-objects (open/high/low/close_dollars).

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(purrr)
  library(tidyr)
})

KALSHI_BASE   <- "https://api.elections.kalshi.com/trade-api/v2"
SERIES_SPREAD <- "KXNCAAFSPREAD"
SERIES_GAME   <- "KXNCAAFGAME"

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# ---------------------------------------------------------------------------
# HTTP
# ---------------------------------------------------------------------------

#' GET a Kalshi endpoint. Returns parsed JSON (list), or NULL on 404.
kalshi_get <- function(path, query = list(), rate_per_sec = getOption("cfbml.kalshi_rate", 8)) {
  query <- query[!vapply(query, is.null, logical(1))]
  req <- request(KALSHI_BASE) |>
    req_url_path_append(path) |>
    req_url_query(!!!query) |>
    req_user_agent("cfb-spread-ml/0.1") |>
    req_throttle(rate = rate_per_sec) |>          # basic tier allows 20 reads/s
    req_retry(
      max_tries = 5,
      is_transient = function(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504)
    ) |>
    req_error(is_error = function(resp) FALSE)
  resp <- req_perform(req)
  status <- resp_status(resp)
  if (status == 404) return(NULL)
  if (status >= 400) {
    stop(sprintf("Kalshi GET %s -> HTTP %d: %s", path, status,
                 substr(resp_body_string(resp), 1, 300)), call. = FALSE)
  }
  resp_body_json(resp, simplifyVector = FALSE)
}

#' Follow Kalshi's cursor pagination; `key` is the array field ("markets", ...).
kalshi_paginate <- function(path, key, query = list(), max_pages = 500) {
  out <- list()
  cursor <- NULL
  for (i in seq_len(max_pages)) {
    res <- kalshi_get(path, c(query, list(cursor = cursor)))
    if (is.null(res)) break
    out <- c(out, res[[key]] %||% list())
    cursor <- res$cursor
    if (is.null(cursor) || !nzchar(cursor)) break
  }
  out
}

# ---------------------------------------------------------------------------
# Markets
# ---------------------------------------------------------------------------

.chr <- function(m, f) { v <- m[[f]]; if (is.null(v)) NA_character_ else as.character(v) }

#' Flatten a list of Market objects to a tibble (defensive about field names).
markets_to_df <- function(mkts) {
  if (length(mkts) == 0) {
    return(tibble(ticker = character(), event_ticker = character(),
                  yes_sub_title = character(), title = character(),
                  floor_strike = numeric(), strike_type = character(),
                  status = character(), result = character(),
                  open_time = character(), close_time = character(),
                  settlement_ts = character(), volume = numeric()))
  }
  tibble(
    ticker        = map_chr(mkts, .chr, "ticker"),
    event_ticker  = map_chr(mkts, .chr, "event_ticker"),
    yes_sub_title = map_chr(mkts, .chr, "yes_sub_title"),
    title         = map_chr(mkts, .chr, "title"),
    floor_strike  = suppressWarnings(as.numeric(map_chr(mkts, .chr, "floor_strike"))),
    strike_type   = map_chr(mkts, .chr, "strike_type"),
    status        = map_chr(mkts, .chr, "status"),
    result        = map_chr(mkts, .chr, "result"),
    open_time     = map_chr(mkts, .chr, "open_time"),
    close_time    = map_chr(mkts, .chr, "close_time"),
    settlement_ts = map_chr(mkts, .chr, "settlement_ts"),
    volume        = suppressWarnings(as.numeric(
      coalesce(map_chr(mkts, .chr, "volume_fp"), map_chr(mkts, .chr, "volume"))))
  )
}

#' All settled markets in a series, from both the live and historical tiers.
list_series_markets <- function(series_ticker) {
  live <- kalshi_paginate("markets", "markets",
                          list(series_ticker = series_ticker, status = "settled", limit = 1000))
  hist <- kalshi_paginate("historical/markets", "markets",
                          list(series_ticker = series_ticker, limit = 1000))
  bind_rows(markets_to_df(live)  |> mutate(tier = "live"),
            markets_to_df(hist)  |> mutate(tier = "historical")) |>
    distinct(ticker, .keep_all = TRUE)
}

#' Game key shared by spread and winner events: "KXNCAAFSPREAD-26OCT31RICHHC" -> "26OCT31RICHHC"
game_key_of <- function(event_ticker) sub("^[^-]+-", "", event_ticker)

#' Team code from a market ticker suffix: "...-KSU7" -> "KSU", "...-KSU" -> "KSU"
team_code_of <- function(ticker) sub("[0-9.]+$", "", sub("^.*-", "", ticker))

#' Parse spread markets: team name + strike from "Kansas St. wins by over 7.5 points".
parse_spread_markets <- function(df) {
  rx <- "^(.*?)\\s+wins by over\\s+([0-9]+(?:\\.[0-9]+)?)\\s+points?\\b.*$"
  txt <- coalesce(df$yes_sub_title, df$title)
  ok  <- grepl(rx, txt, perl = TRUE)
  if (any(!ok)) {
    warning(sprintf("%d spread markets had unparseable titles and were dropped (e.g. '%s')",
                    sum(!ok), txt[which(!ok)[1]]), call. = FALSE)
  }
  df[ok, ] |>
    mutate(team_name = sub(rx, "\\1", txt[ok], perl = TRUE),
           strike    = as.numeric(sub(rx, "\\2", txt[ok], perl = TRUE)),
           team_code = team_code_of(ticker),
           game_key  = game_key_of(event_ticker),
           kind      = "spread")
}

#' Parse winner markets: one market per team, YES = that team wins.
parse_winner_markets <- function(df) {
  df |>
    mutate(team_name = yes_sub_title,
           strike    = NA_real_,
           team_code = team_code_of(ticker),
           game_key  = game_key_of(event_ticker),
           kind      = "winner")
}

#' Build the game index: one row per game with its markets, reference team,
#' and a candle window. The reference team (A) is the team with the most
#' spread strikes; D = A's final margin throughout.
build_game_index <- function(spread_df, winner_df,
                             min_strikes = 6, min_spread_volume = 0,
                             window_hours = 7) {
  ladders <- spread_df |>
    group_by(game_key) |>
    summarise(n_strikes = n(),
              spread_volume = sum(volume, na.rm = TRUE),
              ref_team = names(sort(-table(team_code)))[1],
              teams = paste(sort(unique(team_code)), collapse = "/"),
              .groups = "drop")
  ends <- bind_rows(spread_df, winner_df) |>
    mutate(end_time = coalesce(settlement_ts, close_time)) |>
    group_by(game_key) |>
    summarise(end_ts = min(as.numeric(as.POSIXct(end_time, format = "%Y-%m-%dT%H:%M:%OSZ",
                                                  tz = "UTC")), na.rm = TRUE),
              .groups = "drop")
  ladders |>
    inner_join(ends, by = "game_key") |>
    filter(is.finite(end_ts),
           n_strikes >= min_strikes,
           spread_volume >= min_spread_volume) |>
    mutate(start_ts = end_ts - window_hours * 3600) |>
    semi_join(winner_df, by = "game_key")
}

# ---------------------------------------------------------------------------
# Candlesticks
# ---------------------------------------------------------------------------

#' Parse a price. `*_dollars` fields are always dollars. A legacy `close`
#' field is integer cents when it is a whole number (JSON int: 1 means 1c),
#' and dollars when it is fractional or a string with a decimal point.
.to_price <- function(v, unit = c("auto", "dollars")) {
  unit <- match.arg(unit)
  if (is.null(v) || length(v) == 0) return(NA_real_)
  x <- suppressWarnings(as.numeric(v))
  if (!is.finite(x)) return(NA_real_)
  if (unit == "dollars") return(x)
  if (is.character(v) && grepl(".", v, fixed = TRUE)) return(x)
  if (x == round(x) && x >= 1) x / 100 else x
}

.num_price <- function(obj) {
  if (is.null(obj)) return(NA_real_)
  if (!is.list(obj)) return(.to_price(obj, "dollars"))      # flattened *_dollars scalar
  if (!is.null(obj$close_dollars)) return(.to_price(obj$close_dollars, "dollars"))
  .to_price(obj$close)
}

#' Low/high of a candle field: `low_dollars` (dollars) or legacy `low` (cents).
.num_field <- function(obj, f) {
  if (is.null(obj) || !is.list(obj)) return(NA_real_)
  v <- obj[[paste0(f, "_dollars")]]
  if (!is.null(v)) return(.to_price(v, "dollars"))
  .to_price(obj[[f]])
}

#' Minute candles -> closes (bid, ask), volume, and the intra-minute range of the
#' best bid/ask and of traded prices (NA when the API doesn't send them; traded
#' prices are NA in minutes without trades).
candles_to_df <- function(cs) {
  if (length(cs) == 0) {
    return(tibble(ts = numeric(), bid = numeric(), ask = numeric(), vol = numeric(),
                  bid_hi = numeric(), ask_lo = numeric(), px_lo = numeric(), px_hi = numeric()))
  }
  out <- tibble(
    ts  = map_dbl(cs, ~ as.numeric(.x$end_period_ts %||% NA)),
    bid = map_dbl(cs, ~ .num_price(.x$yes_bid %||% .x$yes_bid_dollars)),
    ask = map_dbl(cs, ~ .num_price(.x$yes_ask %||% .x$yes_ask_dollars)),
    vol = map_dbl(cs, ~ suppressWarnings(as.numeric(.x$volume_fp %||% .x$volume %||% NA))),
    bid_hi = map_dbl(cs, ~ .num_field(.x$yes_bid, "high")),
    ask_lo = map_dbl(cs, ~ .num_field(.x$yes_ask, "low")),
    px_lo  = map_dbl(cs, ~ .num_field(.x$price, "low")),
    px_hi  = map_dbl(cs, ~ .num_field(.x$price, "high"))
  )
  if (all(is.na(out$bid)) && all(is.na(out$ask))) {
    warning("Candles returned but no bid/ask parsed. Candle fields: ",
            paste(names(cs[[1]]), collapse = ", "),
            " | yes_bid fields: ", paste(names(cs[[1]]$yes_bid), collapse = ", "),
            call. = FALSE)
  }
  out
}

#' Candles for one market. Markets known to be in the historical tier go
#' straight to the historical endpoint (one call instead of two); otherwise the
#' live tier is tried first, then historical.
get_candles <- function(series_ticker, ticker, start_ts, end_ts, period_interval = 1, tier = NA) {
  q <- list(start_ts = as.integer(start_ts), end_ts = as.integer(end_ts),
            period_interval = period_interval)
  live <- function() kalshi_get(sprintf("series/%s/markets/%s/candlesticks", series_ticker, ticker), q)
  hist <- function() kalshi_get(sprintf("historical/markets/%s/candlesticks", ticker), q)
  first <- if (identical(tier, "historical")) hist else live
  other <- if (identical(tier, "historical")) live else hist
  cs <- first()$candlesticks %||% list()
  if (length(cs) == 0) cs <- other()$candlesticks %||% list()
  candles_to_df(cs)
}

#' Count quotes that can enter the fit (two-sided, inside (0, 1)).
usable_quotes <- function(raw) {
  if (is.null(raw) || nrow(raw) == 0) return(0L)
  sum(is.finite(raw$bid) & is.finite(raw$ask) & raw$bid > 0 & raw$ask < 1 & raw$ask >= raw$bid)
}

#' Locate the game from trading activity instead of market metadata:
#' pull HOURLY candles for one winner market over a wide range and return the
#' end of the highest-volume hour (in-game trading dominates Kalshi volume).
find_volume_anchor <- function(ticker, around_ts, days_before = 45, days_after = 3) {
  hc <- get_candles(SERIES_GAME, ticker,
                    around_ts - days_before * 86400, around_ts + days_after * 86400,
                    period_interval = 60)
  hc <- filter(hc, is.finite(vol), vol > 0)
  if (nrow(hc) == 0) return(NA_real_)
  hc$ts[which.max(hc$vol)]
}

.pull_markets <- function(mk, start_ts, end_ts, game_key) {
  if (!"tier" %in% names(mk)) mk$tier <- NA_character_
  mk |>
    select(series, ticker, kind, team_code, strike, tier) |>
    mutate(candles = pmap(list(series, ticker, tier),
                          function(s, t, tr) get_candles(s, t, start_ts, end_ts, tier = tr))) |>
    select(-tier) |>
    unnest(candles) |>
    mutate(game_key = game_key)
}

#' Pull every market for one game (spread ladder + both winner markets).
#'
#' Window: first the metadata window (settlement/close time minus window_hours).
#' If that yields fewer than `min_usable` usable quotes (e.g. close_time is the
#' scheduled expiry weeks after the game), the game is relocated from hourly
#' winner-market volume and re-pulled over anchor +/- `anchor_hours`.
#'
#' Caches to cache_dir/<game_key>.rds; a cached game with too few usable
#' quotes is re-pulled, so fixes apply on rerun without clearing the cache.
pull_game <- function(game, spread_df, winner_df, cache_dir = "cache",
                      min_usable = 500, anchor_hours = 5) {
  dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
  f <- file.path(cache_dir, paste0(game$game_key, ".rds"))
  if (file.exists(f)) {
    cached <- readRDS(f)
    already_relocated <- isTRUE(attr(cached, "reloc_tried")) ||
      ("window_source" %in% names(cached) && any(cached$window_source == "volume-anchor"))
    if (usable_quotes(cached) >= min_usable || already_relocated) return(cached)
  }

  mk <- bind_rows(
    spread_df |> filter(game_key == game$game_key) |> mutate(series = SERIES_SPREAD),
    winner_df |> filter(game_key == game$game_key) |> mutate(series = SERIES_GAME)
  )
  raw <- .pull_markets(mk, game$start_ts, game$end_ts, game$game_key)
  n_meta <- usable_quotes(raw)
  source <- "metadata"

  if (n_meta < min_usable) {
    wt <- mk$ticker[mk$kind == "winner"][1]
    anchor <- find_volume_anchor(wt, game$end_ts)
    if (is.finite(anchor)) {
      raw2 <- .pull_markets(mk, anchor - anchor_hours * 3600, anchor + anchor_hours * 3600,
                            game$game_key)
      if (usable_quotes(raw2) > n_meta) { raw <- raw2; source <- "volume-anchor" }
    }
  }
  n_use <- usable_quotes(raw)
  rng <- if (nrow(raw)) format(as.POSIXct(range(raw$ts), origin = "1970-01-01", tz = "UTC"),
                               "%Y-%m-%d %H:%M") else c("-", "-")
  if (!isTRUE(getOption("cfbml.quiet_pull", FALSE))) {
    message(sprintf("      %d markets, %d candles, %d usable quotes, %s to %s UTC (window: %s)",
                    n_distinct(mk$ticker), nrow(raw), n_use, rng[1], rng[2], source))
  }
  raw$window_source <- rep(source, nrow(raw))
  attr(raw, "reloc_tried") <- n_meta < min_usable     # thin games aren't retried on every run
  saveRDS(raw, f)
  raw
}

#' Put one game's raw candles on a common 1-minute grid. Kalshi may skip
#' candles for quiet minutes, so quotes are carried forward for at most
#' `max_stale_min` minutes, then treated as missing.
to_minute_grid <- function(raw, max_stale_min = 2) {
  raw <- raw |> filter(is.finite(ts)) |> arrange(game_key, ticker, ts)
  if (nrow(raw) == 0) return(raw)
  meta <- raw |> distinct(game_key, ticker, kind, team_code, strike)
  pieces <- lapply(split(raw, raw$game_key), function(g) {
    grid <- seq(min(g$ts), max(g$ts), by = 60)           # per-game grid
    lapply(split(g, g$ticker), function(d) {
      idx  <- findInterval(grid, d$ts)
      keep <- idx > 0
      age  <- grid[keep] - d$ts[idx[keep]]
      fresh <- age <= max_stale_min * 60
      tibble(game_key = d$game_key[1], ticker = d$ticker[1],
             ts  = grid[keep][fresh],
             bid = d$bid[idx[keep]][fresh],
             ask = d$ask[idx[keep]][fresh])
    })
  })
  bind_rows(unlist(pieces, recursive = FALSE)) |>
    left_join(meta, by = c("game_key", "ticker")) |>
    select(game_key, ticker, kind, team_code, strike, ts, bid, ask)
}
