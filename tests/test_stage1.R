# tests/test_stage1.R
# 1) Parsing: fixtures shaped like Kalshi's documented responses.
# 2) Recovery: simulated ladders with known sigma(tau) through the real pipeline.
# Run from the project root:  Rscript tests/test_stage1.R

suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })
source("R/kalshi_pull.R")
source("R/stage1_probit.R")
source("R/simulate_ladders.R")

check <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE)
  cat("PASS:", msg, "\n")
}

# ---------------------------------------------------------------------------
# 1. Parsing fixtures
# ---------------------------------------------------------------------------
mk_json <- '{"markets":[
 {"ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO-KSU7","event_ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO",
  "yes_sub_title":"Kansas St. wins by over 7.5 points","floor_strike":7.5,"strike_type":"greater",
  "status":"finalized","result":"no","close_time":"2026-10-31T23:00:00Z",
  "settlement_ts":"2026-10-31T21:40:00Z","volume_fp":"1520.00"},
 {"ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO-COLO3","event_ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO",
  "yes_sub_title":"Colorado wins by over 3.5 points","floor_strike":3.5,"strike_type":"greater",
  "status":"finalized","result":"no","close_time":"2026-10-31T23:00:00Z",
  "settlement_ts":"2026-10-31T21:40:00Z","volume_fp":"800.00"},
 {"ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO-KSU13","event_ticker":"KXNCAAFSPREAD-26OCT30KSUCOLO",
  "yes_sub_title":"Kansas St. wins by over 13.5 points","strike_type":"greater",
  "status":"finalized","result":"no","close_time":"2026-10-31T23:00:00Z","volume_fp":"300.00"}
 ],"cursor":""}'
mk <- markets_to_df(jsonlite::fromJSON(mk_json, simplifyVector = FALSE)$markets)
sp <- parse_spread_markets(mk)
check(nrow(sp) == 3, "three spread markets parsed")
check(all(sp$strike == c(7.5, 3.5, 13.5)), "strikes parsed from titles")
check(all(sp$team_code == c("KSU", "COLO", "KSU")), "team codes parsed from tickers")
check(all(sp$game_key == "26OCT30KSUCOLO"), "game key strips series prefix")
check(sp$volume[1] == 1520, "volume_fp parsed")

cs_json <- '{"ticker":"X","candlesticks":[
 {"end_period_ts":1761944460,"yes_bid":{"open_dollars":"0.5100","low_dollars":"0.5000",
  "high_dollars":"0.5200","close_dollars":"0.5100"},"yes_ask":{"open_dollars":"0.5300",
  "low_dollars":"0.5200","high_dollars":"0.5400","close_dollars":"0.5300"},
  "price":{"close_dollars":null},"volume_fp":"10.00","open_interest_fp":"500.00"},
 {"end_period_ts":1761944520,"yes_bid":{"close":49},"yes_ask":{"close":52},"volume":3}
]}'
cs <- candles_to_df(jsonlite::fromJSON(cs_json, simplifyVector = FALSE)$candlesticks)
check(isTRUE(all.equal(cs$bid, c(0.51, 0.49))), "bid parsed (dollar strings and legacy cents)")
check(isTRUE(all.equal(cs$ask, c(0.53, 0.52))), "ask parsed (dollar strings and legacy cents)")

# minute grid: carry forward at most 3 minutes
raw_gap <- tibble(game_key = "g", ticker = "t", kind = "spread", team_code = "A", strike = 3.5,
                  ts = c(0, 60, 360), bid = c(.4, .41, .45), ask = c(.42, .43, .47))
gr <- to_minute_grid(raw_gap, max_stale_min = 3)
check(identical(gr$ts, c(0, 60, 120, 180, 240, 360)), "LOCF fills 3 minutes then drops stale quotes")
two <- bind_rows(raw_gap, raw_gap |> mutate(game_key = "h", ts = ts + 86400 * 30))
check(nrow(to_minute_grid(two, max_stale_min = 3)) == 12, "minute grid is built per game, not across the season")

# monotonicity check
check(.mono_violations(c(1.5, 4.5, 7.5), c(.6, .5, .3), c(.62, .52, .32)) == 0, "no inversion detected on clean ladder")
check(.mono_violations(c(1.5, 4.5, 7.5), c(.6, .65, .3), c(.62, .67, .32)) == 1, "inversion detected")

# ---------------------------------------------------------------------------
# 2. Recovery on simulated ladders
# ---------------------------------------------------------------------------
sim  <- simulate_games(n_games = 40, seed = 7)
grid <- to_minute_grid(sim$raw)
prep <- prep_ladder(grid, sim$ref_teams)
s1   <- run_stage1(prep) |> add_time(sim$kickoffs)

ev <- s1 |>
  inner_join(sim$truth |> select(game_key, ts, mu_true = mu, sigma_true = sigma, tau),
             by = c("game_key", "ts")) |>
  filter(ok)

summ <- summarise_stage1(s1)
print(summ)

by_tau <- ev |>
  mutate(tau_bin = cut(tau, c(-0.01, 0.05, 0.15, 0.3, 0.5, 0.75, 0.99, 1))) |>
  group_by(tau_bin) |>
  summarise(n = n(),
            med_sigma_true = median(sigma_true),
            med_sigma_hat  = median(sigma),
            med_rel_err = median((sigma - sigma_true) / sigma_true),
            mad_rel_err = median(abs(sigma - sigma_true) / sigma_true),
            sigma_cover = mean(abs(sigma - sigma_true) / sigma_se < 1.96),
            mu_cover = mean(abs(mu - mu_true) / mu_se < 1.96),
            .groups = "drop")
print(by_tau, width = Inf)

check(summ$snapshots_ok / summ$snapshots_total > 0.6, "most snapshots fit")
check(all(abs(by_tau$med_rel_err[by_tau$n > 100]) < 0.05), "sigma_hat median bias < 5% in every tau bin with data")
check(median(abs(ev$mu - ev$mu_true)) < 0.5, "mu_hat median abs error < 0.5 pts")
check(summ$W_check_mae < 0.02, "held-out W check: ladder-implied win prob within 2 pts of winner market")
check(median(ev$chi2_red, na.rm = TRUE) < 2, "probit line fits within quote noise under normal truth")
check(mean(abs(ev$sigma - ev$sigma_true) / ev$sigma_se < 1.96) > 0.85, "sigma SE coverage > 85% (nominal 95%)")
check(mean(abs(ev$mu - ev$mu_true) / ev$mu_se < 1.96) > 0.85, "mu SE coverage > 85% (nominal 95%)")

# quality flags on hand-made bad snapshots, appended to the simulated ones
mk_pts <- function(key, x, p, h = 0.01) {
  tibble(game_key = key, ts = 0, x = x, p = p, h = h, p_bid = p - h, p_ask = p + h)
}
step_x <- seq(-10.5, 10.5, by = 1)
bad <- bind_rows(
  # end-game collapse: margin almost surely 3, ladder is a step at x = 3
  mk_pts("STEP", step_x, ifelse(step_x < 2, 0.94, ifelse(step_x < 3, 0.90, ifelse(step_x < 4, 0.10, 0.06)))),
  # three strikes all priced ~93c: slope (sigma) not identified
  mk_pts("FLAT", c(-10.5, -9.5, -5.5), c(0.94, 0.93, 0.925))
)
prep_bad <- prep; prep_bad$points <- bind_rows(prep$points, bad)
s1_bad <- run_stage1(prep_bad)
check(filter(s1_bad, game_key == "STEP")$flag == "step", "collapsed end-game ladder flagged 'step'")
check(filter(s1_bad, game_key == "FLAT")$flag == "flat", "narrow ladder flagged 'flat'")
check(mean(s1_bad$flag[s1_bad$game_key %in% sim$ref_teams$game_key] == "ok") > 0.85,
      "normal snapshots still pass the quality filters")

# ---------------------------------------------------------------------------
# Diagnostic figure
# ---------------------------------------------------------------------------
tc <- tibble(tau = seq(0, 1, by = 0.01), sigma = sigma_true(tau))
p1 <- ggplot(ev, aes(tau, sigma)) +
  geom_point(alpha = 0.06, size = 0.6, colour = "#2b6cb0") +
  geom_line(data = tc, aes(tau, sigma), colour = "#c53030", linewidth = 1) +
  labs(title = "Stage 1 recovery on simulated ladders",
       subtitle = "Blue: per-minute sigma_hat (probit fit)\nRed: true sigma(tau) = sqrt(16^2 * tau + 1.5^2)",
       x = "tau (fraction of game remaining)", y = "sigma (points)") +
  theme_minimal(base_size = 12)
ggsave("tests/sim_recovery.png", p1, width = 7, height = 4.5, dpi = 150)
cat("\nAll checks passed. Figure: tests/sim_recovery.png\n")
