# tests/test_market_making.R
# Ladder fair values from the moneyline and the taker/maker backtest.
#   A. unit checks: fees, position caps, the shift fair value, fill rules
#   B. the empirical (history) fair value round-trips with transfer()
#   C. simulated markets: a ladder that lags the moneyline (closes 40% of the gap
#      a minute) should show information, taker profit before fees and a maker
#      edge over quoting around the ladder's own mid; a ladder that doesn't lag
#      (the null) should show no taker profit before fees with one minute of latency.
#   Rscript tests/test_market_making.R

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(tidyr) })
for (f in c("kalshi_pull", "stage1_probit", "simulate_ladders", "empirical_transfer", "efficiency", "market_making")) {
  source(file.path("R", paste0(f, ".R")))
}
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("PASS:", msg, "\n") }
cfg <- default_cfg_mm()

# --- A. unit checks ---------------------------------------------------------
check(abs(.fee(0.5, 0.07) - 0.0175) < 1e-12 && abs(.fee(0.9, 0.0175) - 0.001575) < 1e-12, "Kalshi fee formula")
k <- .cap(rep("A", 8), 1:8, c(rep(1, 7), -1), 5)
check(identical(k, c(rep(TRUE, 5), FALSE, FALSE, TRUE)), "position cap: 5 buys kept, then sells allowed")

mu0 <- 3; sg <- 10; x <- c(-6.5, -1.5, 1.5, 4.5, 9.5); mu1 <- 5.2
p0 <- 1 - pnorm((x - mu0) / sg)
fs <- fair_shift(p0, pnorm(mu1 / sg), pnorm(mu0 / sg))
check(max(abs(fs - (1 - pnorm((x - mu1) / sg)))) < 1e-6, "shift fair value is exact for a normal ladder that is stale in level")

toy <- tibble(
  ticker = c("A", "B", "C"), ts = c(0, 0, 0), phase = "Q2", y = c(1, 0, 0),
  bid = c(0.50, 0.50, 0.35), ask = c(0.60, 0.51, 0.45), F_shift = c(0.55, 0.505, 0.40),
  bid1 = c(0.50, 0.49, 0.38), ask1 = c(0.58, 0.51, 0.44),
  ask_lo1 = c(0.54, 0.49, 0.44), bid_hi1 = c(0.50, 0.49, 0.41),
  px_lo1 = c(NA, NA, 0.40), px_hi1 = c(NA, NA, 0.42), vol1 = c(0, 0, 5)) |>
  mutate(ok_q = TRUE, ok_q1 = TRUE, mid = (bid + ask) / 2, tradable = TRUE, mid_5 = mid)
fills <- function(rule) {
  f <- mm_maker(toy, "shift", 0.01, rule, cfg)
  if (is.null(f)) "" else paste(sort(paste0(f$ticker, ifelse(f$side > 0, "+", "-"))), collapse = " ")
}
# A: our bid 0.54 improves on 0.50 -> touched by the minute's low ask 0.54
# B: our bid 0.49 sits behind the 0.50 bid -> a touch at 0.49 isn't enough
# C: our ask 0.41 improves on 0.45 -> touched by the high bid 0.41, traded through at 0.42
check(fills("touch") == "A+ C-", sprintf("touch fills (%s)", fills("touch")))
check(fills("through") == "C-", sprintf("through fills (%s)", fills("through")))
check(fills("close") == "", sprintf("close fills (%s)", fills("close")))
tk <- mm_taker(mutate(toy, F_shift = c(0.63, 0.505, 0.30)), "shift", 0.01, "now", cfg)
check(nrow(tk) == 2 && all(tk$side == c(1, -1)) && abs(tk$gross[1] - 0.40) < 1e-9 && abs(tk$gross[2] - 0.35) < 1e-9,
      "taker buys at the ask / sells at the bid when the fair value clears fee + threshold")

# --- B. history fair value --------------------------------------------------
set.seed(5)
NG <- 6000; TAUS <- c(1, seq(0.9, 0.1, by = -0.1))
S <- rnorm(NG, 0, 9)
W1 <- matrix(rnorm(NG * 10, 0, 1), NG, 10)                     # Brownian increments over 10 steps
paths <- t(apply(W1, 1, cumsum)) * sqrt(0.1)                    # W(0.1), ..., W(1)
final <- round(S + 13.5 * paths[, 10])
states <- map_dfr(TAUS, function(tu) {
  el <- 1 - tu; cnow <- if (el == 0) rep(0, NG) else round(S * el + 13.5 * paths[, round(el * 10)])
  tibble(tau = tu, S = S, R = final - cnow, pregame = tu == 1)
})
gms <- tibble(S = S, ot = final == 0, ot_margin = ifelse(runif(NG) < plogis(0.05 * S), 1, -1) * sample(c(3, 6, 7), NG, TRUE))
tab <- build_transfer_table(states, gms, tau_grid = seq(0, 1, by = 0.05), n_min = 100)
hc <- .hist_cache(tab)
cases <- tibble(W = c(0.30, 0.55, 0.72, 0.85), tau = c(1, 0.6, 0.35, 0.2), c = c(0, 3, -4, 7))
w0 <- fair_history(hc, cases$W, cases$tau, cases$c, 0.5, rep(0, 4))
check(max(abs(w0 - cases$W)) < 1e-9, "history fair value at x = 0 returns the moneyline's win probability")
s35 <- fair_history(hc, cases$W, cases$tau, cases$c, 0.5, rep(3.5, 4))
back <- transfer(tab, L = 3.5, q = s35, tau = cases$tau, c = cases$c)$W
check(max(abs(back - cases$W)) < 0.01, sprintf("round trip through transfer(): max error %.4f", max(abs(back - cases$W))))
sv <- fair_history(hc, rep(0.6, 6), rep(0.5, 6), rep(0, 6), 0.5, c(-10.5, -3.5, -0.5, 2.5, 6.5, 13.5))
check(all(diff(sv) <= 1e-12), "history survival curve falls with the strike")

# --- C. simulated markets -----------------------------------------------------
MON <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")
sim_games <- function(n, alpha, seed) {
  set.seed(seed)
  map(seq_len(n), function(i) {
    d <- as.Date("2025-09-06") + 7 * ((i - 1) %/% 4)
    kick <- as.numeric(as.POSIXct(paste(d, "18:00:00"), tz = "UTC")) + 3600 * ((i - 1) %% 4)
    tag <- sprintf("%02d", i); hc_ <- paste0(if (alpha < 1) "H" else "J", tag); ac_ <- paste0(if (alpha < 1) "V" else "W", tag)
    key <- sprintf("%s%s%02d%s%s", format(d, "%y"), MON[as.integer(format(d, "%m"))], as.integer(format(d, "%d")), ac_, hc_)
    g <- simulate_clock_game(key, kick, hc_, ac_, "H", "V", 1, ladder_alpha = alpha, spacing = 2, anticipation = FALSE)
    raw <- g$raw
    # stage-1 snapshot: W_mkt, W_ba, W_local, mu, ok
    grid <- to_minute_grid(raw, 2)
    prep <- prep_ladder(grid, tibble(game_key = key, ref_team = hc_), max_ba = 0.06)
    s1 <- stage1_finalize(stage1_raw_fits(prep))
    tr <- g$truth |> select(ts, tau, margin)
    end_ts <- max(tr$ts[tr$tau > 0]) + 60
    snap <- s1 |> inner_join(tr, by = "ts") |>
      mutate(phase = case_when(ts < kick ~ "pregame", ts > end_ts ~ "post", tau > 0.75 ~ "Q1", tau > 0.5 ~ "Q2",
                               tau == 0.5 ~ "half", tau > 0.25 ~ "Q3", TRUE ~ "Q4"),
             tau = if_else(ts < kick, 1, tau), ref_margin_now = margin, clock_ok = TRUE)
    # intra-minute ranges and trades for the spread candles
    sp <- raw |> filter(kind == "spread") |> arrange(ticker, ts) |> group_by(ticker) |>
      mutate(ask_lo = pmax(0.01, pmin(ask, coalesce(lag(ask), ask)) - 0.01 * (runif(n()) < 0.2)),
             bid_hi = pmin(0.99, pmax(bid, coalesce(lag(bid), bid)) + 0.01 * (runif(n()) < 0.2)),
             vol = rpois(n(), 0.7), px_lo = if_else(vol > 0, bid, NA_real_), px_hi = if_else(vol > 0, ask, NA_real_)) |>
      ungroup()
    fm <- c(g$final_h - g$final_a)
    res <- sp |> distinct(ticker, team_code, strike) |>
      transmute(ticker, y = as.numeric(if_else(team_code == hc_, fm, -fm) > strike))
    list(game_key = key, ref_team = hc_, spread = sp, snap = snap, results = res)
  })
}
t0 <- Sys.time()
lag_games <- sim_games(48, 0.4, 11)
null_games <- sim_games(48, 1, 12)
cat(sprintf("  simulated 96 games in %.1f min\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
vol <- tibble(game_key = map_chr(c(lag_games, null_games), "game_key"), spread_volume = runif(96, 1e4, 1e6))
B <- mm_backtest(lag_games, cfg, hc, vol = vol, has_ohlc = TRUE, progress = FALSE)
N0 <- mm_backtest(null_games, cfg, hc, vol = vol, has_ohlc = TRUE, progress = FALSE)

# Settlement P&L on 48 games is too noisy to test against (every strike in a game
# settles off one final score), so the simulated checks use the mid 5-15 minutes
# later, which carries the same edge without the noise of the final score.
inf <- B$information |> filter(model == "shift"); inf0 <- N0$information |> filter(model == "shift")
s5 <- inf$slope[inf$target == "mid +5 min"]; s50 <- inf0$slope[inf0$target == "mid +5 min"]
check(s5 > 0.3 && s5 - s50 > 0.2,
      sprintf("the ladder moves toward the moneyline-based fair value when it lags (5-min slope %.2f; null %.2f)", s5, s50))
tk <- function(R, ex) R$pnl |> filter(strategy == "taker", model == "shift", exec == ex, abs(param - 0.01) < 1e-9)
tkB <- tk(B, "now"); tkN <- tk(N0, "now")
check(tkB$markout15_c > 2 * tkB$markout15_se_c && tkB$markout15_c > tkN$markout15_c + 2,
      sprintf("taker at the same minute's quotes picks off the stale ladder (markout %.2f c +/- %.2f; null %.2f c)",
              tkB$markout15_c, tkB$markout15_se_c, tkN$markout15_c))
mk <- function(R) R$pnl |> filter(strategy == "maker", rule == "touch", abs(param - 0.01) < 1e-9)
adv  <- with(mk(B),  markout15_c[model == "shift"] - markout15_c[model == "ladder"])
adv0 <- with(mk(N0), markout15_c[model == "shift"] - markout15_c[model == "ladder"])
check(adv > 0.2 && adv - adv0 > 0.2,
      sprintf("quoting around the moneyline-based fair value beats quoting around the mid when the ladder lags (+%.2f c; null %+.2f c)",
              adv, adv0))
check(all(c("close", "touch", "through") %in% B$pnl$rule) && nrow(B$pnl_by_liquidity) > 0 &&
        "history" %in% B$fair_value$model && all(is.finite(B$fair_value$diff_vs_ladder)),
      "all fill rules, the history model, fair-value scores and the liquidity split are reported")
mr <- B$pnl |> filter(strategy == "maker", model == "shift", abs(param - 0.01) < 1e-9)
check(mr$contracts[mr$rule == "through"] <= mr$contracts[mr$rule == "touch"],
      "fewer fills when the market must trade through the quote")

# No look-ahead: changing everything after minute t* leaves every fair value up to t* unchanged
g <- lag_games[[3]]; tstar <- sort(unique(g$snap$ts))[150]
g2 <- g
g2$snap <- g2$snap |> mutate(W_mkt = if_else(ts > tstar, 1 - W_mkt, W_mkt), W_local = if_else(ts > tstar, 0.5, W_local),
                             ref_margin_now = if_else(ts > tstar, ref_margin_now + 14, ref_margin_now))
g2$spread <- g2$spread |> mutate(bid = if_else(ts > tstar, pmax(0.01, bid - 0.2), bid), ask = if_else(ts > tstar, pmax(0.02, ask - 0.2), ask))
d1 <- mm_game_table(g, cfg, hc) |> filter(ts <= tstar); d2 <- mm_game_table(g2, cfg, hc) |> filter(ts <= tstar)
same <- function(a, b) isTRUE(all.equal(a, b))
check(nrow(d1) > 100 && same(d1$F_shift, d2$F_shift) && same(d1$F_history, d2$F_history) && same(d1$mid, d2$mid),
      "no look-ahead: fair values up to a minute ignore everything after it")
cat("All market-making checks passed.\n")
