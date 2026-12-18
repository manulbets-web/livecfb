# tests/test_universe_mock.R
# Full-sample pipeline on 40 simulated games served through mocked Kalshi and
# CFBD APIs. Two games per Saturday over 20 weeks; weeks 1-8 are in Kalshi's
# historical tier; the spread ladder lags the winner market (it closes 40% of
# the gap each minute), so the efficiency tests should find the moneyline leads.
# Traps: a 4-hour wallclock error, a 2-hour weather delay, a ladder too thin to
# align the clock to (game 9: only the strikes either side of zero), and two
# FCS-vs-FCS games that CFBD returns only for classification = "fcs" (39, 40).
#   Rscript tests/test_universe_mock.R

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr) })
for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "simulate_ladders", "cfbd_pull",
            "game_clock", "stage2", "plots_stage2", "pipeline2", "efficiency", "universe")) {
  source(file.path("R", paste0(f, ".R")))
}
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("PASS:", msg, "\n") }
iso <- function(t) format(as.POSIXct(t, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%S.000Z")
MON <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")

set.seed(31)
N <- 40
G <- map(seq_len(N), function(i) {
  week <- (i + 1) %/% 2
  d <- as.Date("2025-08-30") + 7 * (week - 1)
  kick <- as.numeric(as.POSIXct(paste(d, if (i %% 2) "17:00:00" else "23:30:00"), tz = "UTC"))
  tag <- paste0(LETTERS[(i - 1) %/% 26 + 1], LETTERS[(i - 1) %% 26 + 1])
  hc <- paste0("H", tag); ac <- paste0("V", tag)
  key <- sprintf("%s%s%02d%s%s", format(d, "%y"), MON[as.integer(format(d, "%m"))],
                 as.integer(format(d, "%d")), ac, hc)
  g <- simulate_clock_game(key, kick, hc, ac, home = sprintf("Hometown %s State", tag),
                           away = sprintf("Visitor %s Tech", tag), week = week, ladder_alpha = 0.4, spacing = 2,
                           anticipation = FALSE)
  g$i <- i; g$tier <- if (week <= 8) "historical" else "live"
  g$wall_err <- if (i == 3) -4 * 3600 else round(runif(1, -60, 60))     # CFBD wall = true + err
  g$sched <- if (i == 6) kick - 7200 else kick                          # game 6: 2-hour weather delay
  g$vol_spread <- round(exp(rnorm(1, 13, 0.7))); g$vol_winner <- round(exp(rnorm(1, 13, 0.7)))
  g
})
keys <- map_chr(G, "key")

FCS <- c(39, 40); THIN <- 9; DSHIFT <- 14; REKEY <- 12   # game 12: winner event keyed with the teams the other way round
raw_sim <- bind_rows(map(G, "raw")) |>
  mutate(series = if_else(kind == "spread", SERIES_SPREAD, SERIES_GAME),
         ticker = paste0(series, "-", sub("^SIM-", "", ticker)))
tier_of <- setNames(map_chr(G, "tier"), keys)
# game 9: the full ladder is listed, but only the nearest strike either side of
# zero ever trades (no 3-strike fits, so the clock can't be aligned to the market)
thin <- raw_sim |> filter(game_key == keys[THIN], kind == "spread") |>
  mutate(x = if_else(team_code == G[[THIN]]$hc, strike, -strike))
dead <- unique(thin$ticker[thin$x != max(thin$x[thin$x < 0]) & thin$x != min(thin$x[thin$x > 0])])
by_ticker <- split(raw_sim, raw_sim$ticker)
for (tk in dead) by_ticker[[tk]] <- by_ticker[[tk]][0, ]
gname <- function(g, code) if (code == g$hc) sprintf("Hometown %s St.", substring(code, 2)) else g$away

markets_for <- function(series, tier) {
  gs <- keep(G, ~ .x$tier == tier)
  unlist(map(gs, function(g) {
    mk <- raw_sim |> filter(game_key == g$key, series == !!series) |> distinct(ticker, team_code, strike)
    hw <- g$final_h > g$final_a
    pmap(mk, function(ticker, team_code, strike) {
      ev_key <- if (series == SERIES_GAME && g$i == REKEY) sub(paste0(g$ac, g$hc, "$"), paste0(g$hc, g$ac), g$key) else
        if (series == SERIES_GAME && g$i == DSHIFT) {   # winner event dated a day before the spread event
          d1 <- key_date(g$key) - 1
          paste0(format(d1, "%y"), toupper(format(d1, "%b")), format(d1, "%d"), substring(g$key, 8))
        } else g$key
      list(ticker = ticker, event_ticker = paste0(series, "-", ev_key),
           yes_sub_title = if (series == SERIES_SPREAD) sprintf("%s wins by over %.1f points", gname(g, team_code), strike)
                           else gname(g, team_code),
           result = if (series == SERIES_GAME) (if ((team_code == g$hc) == hw) "yes" else "no") else {
             mg <- if (team_code == g$hc) g$final_h - g$final_a else g$final_a - g$final_h
             if (mg > strike) "yes" else "no" },
           status = "finalized", settlement_ts = iso(g$kick + 230 * 60), close_time = iso(g$kick + 86400),
           volume_fp = sprintf("%.2f", if (series == SERIES_SPREAD) g$vol_spread / nrow(mk) else g$vol_winner / 2))
    })
  }), recursive = FALSE)
}
candles_for <- function(tk, q) {
  d <- by_ticker[[tk]]; d <- d[d$ts >= q$start_ts & d$ts <= q$end_ts, ]
  map(seq_len(nrow(d)), function(j) list(end_period_ts = d$ts[j],
                                         yes_bid = list(close_dollars = sprintf("%.4f", d$bid[j]),
                                                        high_dollars = sprintf("%.4f", d$bid[j])),
                                         yes_ask = list(close_dollars = sprintf("%.4f", d$ask[j]),
                                                        low_dollars = sprintf("%.4f", d$ask[j])),
                                         volume_fp = "1.00"))
}
calls <- list(listing = 0, live_candles = 0, hist_candles = 0, wasted = 0)
kalshi_get <- function(path, query = list(), rate_per_sec = 8) {
  if (path %in% c("markets", "historical/markets")) {
    calls$listing <<- calls$listing + 1
    return(list(cursor = "", markets = markets_for(query$series_ticker, if (path == "markets") "live" else "historical")))
  }
  m <- regmatches(path, regexec("^series/[^/]+/markets/([^/]+)/candlesticks$", path))[[1]]
  h <- regmatches(path, regexec("^historical/markets/([^/]+)/candlesticks$", path))[[1]]
  tk <- if (length(m)) m[2] else h[2]
  gk <- sub("^[^-]+-([^-]+)-.*$", "\\1", tk)
  if (tk %in% dead) return(list(ticker = tk, candlesticks = list()))   # never traded: both tiers empty
  if (length(m)) {
    calls$live_candles <<- calls$live_candles + 1
    if (tier_of[[gk]] == "historical") { calls$wasted <<- calls$wasted + 1; return(NULL) }
  } else {
    calls$hist_candles <<- calls$hist_candles + 1
    if (tier_of[[gk]] == "live") { calls$wasted <<- calls$wasted + 1; return(NULL) }
  }
  list(ticker = tk, candlesticks = candles_for(tk, query))
}

cfbd_n <- 0
cfbd_fetch <- function(path, query = list()) {
  cfbd_n <<- cfbd_n + 1
  if (path == "games") {
    if (query$year != 2025 || query$seasonType != "regular") return(list())
    return(map(G, function(g) list(id = 5000 + g$i, season = 2025, week = g$week, seasonType = "regular",
                                   startDate = iso(g$sched), completed = TRUE, homeTeam = g$home, awayTeam = g$away,
                                   homePoints = g$final_h, awayPoints = g$final_a,
                                   homeClassification = if (g$i %in% FCS) "fcs" else "fbs",
                                   awayClassification = if (g$i %in% FCS) "fcs" else "fbs")))
  }
  if (path == "teams") {
    return(unlist(map(G, function(g) list(list(school = g$home, abbreviation = g$hc, alternateNames = list()),
                                          list(school = g$away, abbreviation = g$ac, alternateNames = list()))),
                  recursive = FALSE))
  }
  if (path == "plays") {
    stopifnot(is.null(query$team))                      # bulk: one call per week
    cls <- query$classification %||% "all"
    gs <- keep(G, ~ .x$week == query$week &&
                 (cls == "all" || (cls == "fcs") == (.x$i %in% FCS)))
    return(unlist(map(gs, function(g) pmap(g$plays, function(play_id, period, minutes, seconds, offense, defense,
                                                            offenseScore, defenseScore, wall_true) {
      list(id = play_id, gameId = 5000 + g$i, period = period, clock = list(minutes = minutes, seconds = seconds),
           offense = offense, defense = defense, home = g$home, away = g$away,
           offenseScore = offenseScore, defenseScore = defenseScore, playType = "Rush",
           wallclock = iso(wall_true + g$wall_err))
    })), recursive = FALSE))
  }
  stop("unmocked CFBD path: ", path)
}
Sys.setenv(CFBD_API_KEY = "test")

tmp <- Sys.getenv("MOCK_OUTU", file.path(tempdir(), "mocku"))
unlink(tmp, recursive = TRUE)
cfg <- default_cfg_u(); cfg$cache_dir <- file.path(tmp, "cache"); cfg$out_dir <- file.path(tmp, "out")
res <- run_universe(cfg)

# ---------------------------------------------------------------------------
games <- read_csv(file.path(cfg$out_dir, "universe_games.csv"), show_col_types = FALSE)
check(nrow(games) == N, sprintf("all %d games indexed (incl. winner events keyed with the teams reversed and dated a day early)", N))
cov <- read_csv(file.path(cfg$out_dir, "universe_coverage.csv"), show_col_types = FALSE)
check(sum(cov$analysed) == N && sum(cov$spread_only) == 0 && sum(cov$clock_ok) == N,
      sprintf("coverage report: %d weeks, every listed game analysed", nrow(cov)))
check(calls$wasted == 0, sprintf("candle calls went straight to the right tier (%d live, %d historical, 0 wasted)",
                                 calls$live_candles, calls$hist_candles))
check(cfbd_n <= 2 + 1 + 20 + 1, sprintf("CFBD play-by-play pulled by week, FCS only where needed (%d CFBD calls for %d games)",
                                        cfbd_n, N))

rep <- read_csv(file.path(cfg$out_dir, "universe_clock_report.csv"), show_col_types = FALSE)
r3 <- filter(rep, game_key == keys[3]); r6 <- filter(rep, game_key == keys[6])
check(mean(rep$clock_ok) >= 0.9, sprintf("clock joined for %d of %d games", sum(rep$clock_ok), nrow(rep)))
check(abs(r3$offset_sec - 4 * 3600) <= 180, "4-hour wallclock error corrected")
check(r6$tz_shift_sec == 0 && abs(r6$offset_sec) <= 180, "weather delay not mistaken for a timezone error")
r9 <- filter(rep, game_key == keys[THIN])
check(r9$clock_ok && r9$clock_src == "fallback",
      sprintf("thin ladder: clock taken from wallclock (%s)", r9$status))
rf <- filter(rep, game_key %in% keys[FCS])
check(all(rf$n_plays > 0) && all(rf$clock_ok) && all(rf$division == "FCS vs FCS"),
      "FCS-vs-FCS games get play-by-play from the FCS call and a clock")
check(all(rep$division[!rep$game_key %in% keys[FCS]] == "FBS vs FBS"), "divisions read from CFBD")

snap <- readRDS(file.path(cfg$out_dir, "universe_snapshots.rds"))
check(all(c("W_local", "W_ladder", "tau", "clock_ok") %in% names(snap)), "snapshots carry both spread prices and the clock")

# outcomes from Kalshi results match the simulated finals
oc <- kalshi_outcomes(.kalshi_listing(cfg$cache_dir, Inf)$winner, games) |>
  inner_join(select(games, game_key, ref_team), by = "game_key")
truth_win <- map_dfr(G, function(g) tibble(game_key = g$key, home_won = g$final_h > g$final_a, hc = g$hc))
oc <- inner_join(oc, truth_win, by = "game_key") |> mutate(expect = as.numeric((ref_team == hc) == home_won))
check(nrow(oc) == N && all(oc$win == oc$expect), "outcomes from settled Kalshi winner markets are right")

# the efficiency tests find the leader the simulation built in
L <- res$efficiency$local
pd <- L$price_discovery |> filter(gap_measured_min_before == 2, horizon_min == 5, windows == "no score")   # noise-robust row
check(pd$sp_moves > 2 * pd$sp_se && pd$spread_share < 0.3,
      sprintf("price discovery: the spread does the adjusting (spread share %.2f, spread %.2f, moneyline %.2f)",
              pd$spread_share, pd$sp_moves, pd$ml_moves))
check(L$lead_lag$games_spread_follows >= 0.8 * L$lead_lag$games,
      sprintf("lead-lag: spread follows in %d of %d games", L$lead_lag$games_spread_follows, L$lead_lag$games))
check(all(is.finite(L$pooled$diff)) && all(c("moneyline", "spread") %in% L$encompassing$term),
      "pooled accuracy and encompassing tables computed")
check(keys[THIN] %in% L$data$game_key && keys[FCS[1]] %in% L$data$game_key,
      "thin-ladder and FCS games reach the efficiency tests")
check(!is.null(L$by_sample) && all(c("all games", "2025 season", "FBS vs FBS") %in% L$by_sample$sample),
      sprintf("subsample table: %s", paste(L$by_sample$sample, collapse = "; ")))

# resume: a second run makes no candle calls
before <- calls$live_candles + calls$hist_candles
invisible(capture.output(run_universe(cfg, steps = "pull"), type = "message"))
check(calls$live_candles + calls$hist_candles == before, "rerun resumes from the per-game cache (no new candle calls)")

# rerun after an upgrade: clock + efficiency only, on a listing older than the
# refresh age; must make no Kalshi calls and give the same answer
Sys.setFileTime(file.path(cfg$cache_dir, "kalshi_listing.rds"), Sys.time() - 3 * 86400)
k_before <- calls$listing + calls$live_candles + calls$hist_candles
invisible(capture.output(res2 <- run_universe(cfg, steps = c("clock", "efficiency")), type = "message"))
pd2 <- res2$efficiency$local$price_discovery |> filter(gap_measured_min_before == 2, horizon_min == 5, windows == "no score")
check(calls$listing + calls$live_candles + calls$hist_candles == k_before && isTRUE(all.equal(pd2$spread_share, pd$spread_share)),
      "clock + efficiency rerun makes no Kalshi calls and reproduces the result")

for (f in c("efficiency_accuracy_local.csv", "efficiency_accuracy_fit.csv", "efficiency_encompassing_local.csv",
            "efficiency_calibration_local.csv", "efficiency_accuracy_pooled_local.csv", "efficiency_diagnostics.pdf")) {
  check(file.exists(file.path(cfg$out_dir, f)), paste(f, "written"))
}

# W_local recovers the true win probability on a ladder that doesn't lag
set.seed(2)
g1 <- simulate_clock_game("26SEP05ZZAYYB", 1.79e9, "YYB", "ZZA", "Y State", "Z Tech", 1, ladder_alpha = 1, spacing = 1)
pr <- prep_ladder(to_minute_grid(g1$raw, 2), tibble(game_key = g1$key, ref_team = "YYB"))
fl <- stage1_raw_fits(pr) |> inner_join(select(g1$truth, ts, W_true), by = "ts") |>
  filter(is.finite(w_local), W_true > 0.05, W_true < 0.95)
check(median(abs(fl$w_local - fl$W_true)) < 0.01,
      sprintf("W_local within 1 pt of the true win probability (median error %.4f)", median(abs(fl$w_local - fl$W_true))))
# Market-making backtest on the same files: intra-minute ranges pulled through the
# mocked API for the strikes that matter, then the backtest (no history model here)
source(file.path("R", "empirical_transfer.R")); source(file.path("R", "market_making.R"))
cm <- default_cfg_mm(); cm$out_dir <- cfg$out_dir; cm$cache_dir <- cfg$cache_dir
cm$ohlc_dir <- file.path(cfg$cache_dir, "ohlc_v1"); cm$transfer_model <- file.path(tmp, "none.rds")
k0 <- calls$live_candles + calls$hist_candles
invisible(capture.output(capture.output(mm <- run_market_making(cm), type = "message")))
k1 <- calls$live_candles + calls$hist_candles
n_tk <- n_distinct(raw_sim$ticker[raw_sim$kind == "spread"])
check(k1 > k0 && k1 - k0 < n_tk && calls$wasted == 0 && length(list.files(cm$ohlc_dir)) == N,
      sprintf("intra-minute ranges re-pulled only for strikes priced 3-97c (%d of %d strike markets), right tier",
              k1 - k0, n_tk))
inf <- mm$information |> filter(model == "shift", target == "mid +5 min")
check(file.exists(file.path(cfg$out_dir, "mm_pnl.csv")) && "touch" %in% mm$rules && inf$slope > 0.2,
      sprintf("market-making backtest runs from disk; the lagging ladder moves toward the fair value (5-min slope %.2f)", inf$slope))
invisible(capture.output(capture.output(mm2 <- run_market_making(cm), type = "message")))
check(calls$live_candles + calls$hist_candles == k1, "the range pull is resumable (no new calls on a rerun)")
# Leadership tests on the same files (the simulated ladder lags the moneyline)
source(file.path("R", "leadership.R"))
invisible(capture.output(ld <- run_leadership(cfg$out_dir)))
cs <- ld$local$cross_lag_summary; s0 <- filter(ld$local$score, minute == 0)
check(cs$spread_follows_1to5 > cs$moneyline_follows_1to5 + 0.1 && s0$moneyline_done > s0$spread_done &&
        file.exists(file.path(cfg$out_dir, "leadership_summary.png")) && file.exists(file.path(cfg$out_dir, "leadership_message.txt")),
      sprintf("leadership tests run from disk and name the moneyline (lagged corr %.2f vs %.2f; score minute %.0f%% vs %.0f%%)",
              cs$spread_follows_1to5, cs$moneyline_follows_1to5, 100 * s0$moneyline_done, 100 * s0$spread_done))
cat("All universe checks passed.\n")
