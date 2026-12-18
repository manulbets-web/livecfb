# tests/test_pipeline_mock.R
# Runs run_pipeline() end to end against a mock of kalshi_get() that serves
# simulated games in Kalshi's documented response shapes (markets list +
# candlesticks with *_dollars strings). Exercises listing, parsing, game
# index, candle pulls, caching, minute grid, fit, and every plot.
#   Rscript tests/test_pipeline_mock.R

suppressPackageStartupMessages({ library(dplyr); library(purrr) })
source("R/kalshi_pull.R")
source("R/stage1_probit.R")
source("R/plots_stage1.R")
source("R/pipeline.R")
source("R/simulate_ladders.R")

check <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE)
  cat("PASS:", msg, "\n")
}

set.seed(11)
# Games 1-9: live tier, normal metadata, dollar-string prices.
# Games 10-12: HISTORICAL tier (listed only under /historical, candles only on
# the historical path), no settlement_ts and close_time two weeks after the
# game, so the metadata window misses the game and the volume anchor must find
# it. Game 12 also returns legacy integer-cent prices.
kick_live <- as.numeric(as.POSIXct("2026-09-05 16:00:00", tz = "UTC"))
kick_hist <- as.numeric(as.POSIXct("2025-12-06 17:00:00", tz = "UTC"))
sims <- map(1:12, function(i) {
  hist <- i >= 10
  key  <- if (hist) sprintf("25DEC%02dH%02dV%02d", i, i, i) else sprintf("26SEP%02dT%02dU%02d", i, i, i)
  kick <- if (hist) kick_hist + (i - 10) * 7 * 86400 else kick_live + (i - 1) * 7 * 86400
  simulate_game(key, kickoff_ts = kick)
})
kicks <- bind_rows(map(sims, "kickoff"))
hist_keys <- kicks$game_key[10:12]
cents_key <- kicks$game_key[12]

raw_sim <- bind_rows(map(sims, "raw")) |>
  mutate(ticker = sub("^SIM-", "", ticker),
         series = if_else(kind == "spread", SERIES_SPREAD, SERIES_GAME),
         ticker = paste0(series, "-", ticker)) |>
  left_join(kicks, by = "game_key") |>
  mutate(vol = if_else(ts >= kickoff_ts, 5, 1))       # in-game volume dominates
iso <- function(ts) format(as.POSIXct(ts, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ")

mk_tbl <- raw_sim |>
  distinct(series, ticker, game_key, kind, team_code, strike, kickoff_ts) |>
  mutate(hist = game_key %in% hist_keys,
         event_ticker = paste0(series, "-", game_key),
         yes_sub_title = if_else(kind == "spread",
                                 sprintf("%s wins by over %.1f points", team_code, strike),
                                 team_code),
         settlement_ts = if_else(hist, NA_character_, iso(kickoff_ts + 215 * 60)),
         close_time = if_else(hist, iso(kickoff_ts + 14 * 86400), iso(kickoff_ts + 86400)))

market_list <- function(rows) {
  list(cursor = "", markets = pmap(rows, function(...) {
    r <- list(...)
    m <- list(ticker = r$ticker, event_ticker = r$event_ticker, yes_sub_title = r$yes_sub_title,
              status = "finalized", result = "no", close_time = r$close_time,
              volume_fp = "1000.00")
    if (!is.na(r$settlement_ts)) m$settlement_ts <- r$settlement_ts
    m
  }))
}

candle_list <- function(tk, q) {
  d <- filter(raw_sim, ticker == tk, ts >= q$start_ts, ts <= q$end_ts)
  if (q$period_interval == 60) {
    d <- d |> mutate(ts = ceiling(ts / 3600) * 3600) |>
      group_by(ts) |> summarise(bid = last(bid), ask = last(ask), vol = sum(vol), .groups = "drop")
  }
  cents <- grepl(cents_key, tk, fixed = TRUE)
  pmap(d, function(...) {
    r <- list(...)
    if (cents) {
      list(end_period_ts = r$ts, yes_bid = list(close = round(r$bid * 100)),
           yes_ask = list(close = round(r$ask * 100)), volume = r$vol)
    } else {
      list(end_period_ts = r$ts,
           yes_bid = list(close_dollars = sprintf("%.4f", r$bid)),
           yes_ask = list(close_dollars = sprintf("%.4f", r$ask)),
           volume_fp = sprintf("%.2f", r$vol))
    }
  })
}

mock_calls <- 0L
kalshi_get <- function(path, query = list(), rate_per_sec = 8) {
  mock_calls <<- mock_calls + 1L
  if (path == "markets") {
    return(market_list(filter(mk_tbl, series == query$series_ticker, !hist)))
  }
  if (path == "historical/markets") {
    return(market_list(filter(mk_tbl, series == query$series_ticker, hist)))
  }
  if (grepl("^series/.+/candlesticks$", path)) {
    tk <- sub("^series/[^/]+/markets/([^/]+)/candlesticks$", "\\1", path)
    if (any(vapply(hist_keys, grepl, logical(1), tk, fixed = TRUE))) return(NULL)  # 404
    return(list(ticker = tk, candlesticks = candle_list(tk, query)))
  }
  if (grepl("^historical/markets/.+/candlesticks$", path)) {
    tk <- sub("^historical/markets/([^/]+)/candlesticks$", "\\1", path)
    if (!any(vapply(hist_keys, grepl, logical(1), tk, fixed = TRUE))) return(NULL)
    return(list(ticker = tk, candlesticks = candle_list(tk, query)))
  }
  stop("unmocked path: ", path)
}

tmp <- Sys.getenv("MOCK_OUT", file.path(tempdir(), "mockrun"))
unlink(tmp, recursive = TRUE)
cfg <- default_cfg()
cfg$since <- "2025-08-01"; cfg$max_games <- 12
cfg$cache_dir <- file.path(tmp, "cache"); cfg$out_dir <- file.path(tmp, "out")

res <- run_pipeline(cfg)
calls_first <- mock_calls

check(nrow(res$games) == 12, "all 12 mock games indexed")
check(all(res$games$ref_team %in% c("AAA", "BBB")), "reference team chosen from ladder")
check(res$summary$games == 12, "every game produced fitted snapshots")
check(res$summary$W_check_mae < 0.02, "held-out winner check passes end to end")
check(file.exists(file.path(cfg$out_dir, "stage1_diagnostics.pdf")), "diagnostics PDF written")
check(file.exists(file.path(cfg$out_dir, "stage1_snapshots.csv")), "snapshot CSV written")

# reference-team sign: compare mu_hat with the simulated mu (AAA margin)
truth <- bind_rows(map(sims, "truth"))
ev <- res$s1 |> filter(ok) |>
  inner_join(res$games |> select(game_key, ref_team), by = "game_key") |>
  inner_join(truth |> select(game_key, ts, mu_true = mu, sigma_true = sigma), by = c("game_key", "ts")) |>
  mutate(mu_true_ref = if_else(ref_team == "AAA", mu_true, -mu_true))
check(median(abs(ev$mu - ev$mu_true_ref)) < 0.5, "mu_hat has the correct sign for the reference team")
check(median(abs(ev$sigma / ev$sigma_true - 1)) < 0.05, "sigma_hat within 5% end to end")

# historical-tier games: found via the volume anchor, cents parsed, fitted
gr <- res$game_report
check(all(gr$window_source[gr$game_key %in% hist_keys] == "volume-anchor"),
      "historical games with a bad metadata window were relocated by volume")
check(all(gr$ok[gr$game_key %in% hist_keys] > 100), "historical games produce fits (incl. legacy cents prices)")
ev_h <- filter(ev, game_key %in% hist_keys)
check(median(abs(ev_h$sigma / ev_h$sigma_true - 1)) < 0.05, "historical-game sigma_hat within 5%")

# a stale cache with no usable quotes is re-pulled, not trusted
bad <- readRDS(file.path(cfg$cache_dir, paste0(kicks$game_key[1], ".rds")))
bad$bid <- NA_real_; bad$window_source <- "metadata"
saveRDS(bad, file.path(cfg$cache_dir, paste0(kicks$game_key[1], ".rds")))

# rerun: listings (2 series x 2 tiers) + one re-pulled game; everything else cached
n_mk_game1 <- n_distinct(raw_sim$ticker[raw_sim$game_key == kicks$game_key[1]])
mock_calls <- 0L
invisible(capture.output(res2 <- run_pipeline(cfg), type = "message"))
check(mock_calls == 4 + n_mk_game1,
      sprintf("rerun used cache and re-pulled only the corrupted game (%d API calls)", mock_calls))
check(filter(res2$game_report, game_key == kicks$game_key[1])$ok > 100, "re-pulled game fits again")
cat(sprintf("\nFirst run made %d mock API calls. All pipeline checks passed.\n", calls_first))
