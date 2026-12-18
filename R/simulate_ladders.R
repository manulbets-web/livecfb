# simulate_ladders.R
# Synthetic Kalshi-style ladders with a KNOWN sigma(tau), for testing.
# Output has the same columns as to_minute_grid(): game_key, ticker, kind,
# team_code, strike, ts, bid, ask.

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
})

sigma_true <- function(tau, sigma0 = 16, beta = 1, sigma_min = 1.5) {
  sqrt(sigma0^2 * tau^beta + sigma_min^2)
}

#' Turn a path of (ts, mu, sigma) into noisy spread-ladder and winner quotes.
#' Strikes x > 0 belong to codes[1] (D = codes[1] margin), x < 0 to codes[2].
quotes_from_path <- function(game_key, snaps, mu0, codes = c("AAA", "BBB"), spacing = 3,
                             quote_sd = 0.008, h_range = c(0.005, 0.025), p_missing = 0.10,
                             ladder_alpha = 1) {
  x_grid <- floor(mu0) + 0.5 + seq(-24, 24, by = spacing)
  x_grid <- x_grid[abs(x_grid) >= 1.5]
  mk <- tibble(x = x_grid,
               team_code = if_else(x > 0, codes[1], codes[2]),
               strike = abs(x),
               ticker = paste0("SIM-", game_key, "-", team_code, strike),
               kind = "spread")
  snaps <- select(snaps, ts, mu, sigma) |> arrange(ts)
  # ladder_alpha < 1: the ladder catches up with the true mu only gradually
  # (closes that share of the gap each minute), i.e. the winner market leads
  mu_l <- snaps$mu
  if (ladder_alpha < 1) for (t in seq_along(mu_l)[-1]) mu_l[t] <- mu_l[t - 1] + ladder_alpha * (snaps$mu[t] - mu_l[t - 1])
  spread <- tidyr::crossing(mutate(snaps, mu = mu_l), mk) |>
    mutate(p_ref = 1 - pnorm((x - mu) / sigma),
           p_mkt = if_else(team_code == codes[1], p_ref, 1 - p_ref),
           mid   = p_mkt + rnorm(n(), 0, quote_sd),
           h     = runif(n(), h_range[1], h_range[2]),
           bid   = pmax(0.01, floor((mid - h) * 100) / 100),
           ask   = pmin(0.99, ceiling((mid + h) * 100) / 100))
  W <- pnorm(snaps$mu / snaps$sigma)
  winner <- bind_rows(
    snaps |> mutate(team_code = codes[1], p = W),
    snaps |> mutate(team_code = codes[2], p = 1 - W)
  ) |>
    mutate(kind = "winner", strike = NA_real_,
           ticker = paste0("SIM-", game_key, "-", team_code),
           mid = p + rnorm(n(), 0, quote_sd / 2),
           h = runif(n(), 0.005, 0.01),
           bid = pmax(0.01, floor((mid - h) * 100) / 100),
           ask = pmin(0.99, ceiling((mid + h) * 100) / 100))
  bind_rows(spread, winner) |>
    mutate(game_key = game_key) |>
    filter(runif(n()) > p_missing) |>
    select(game_key, ticker, kind, team_code, strike, ts, bid, ask)
}

simulate_game <- function(game_key, kickoff_ts = 1.7e9,
                          pre_min = 30, game_min = 200, post_min = 10,
                          sigma0 = 16, beta = 1, sigma_min = 1.5, ...) {
  mins <- seq(-pre_min, game_min + post_min)
  tau  <- pmin(1, pmax(0, 1 - mins / game_min))
  sig  <- sigma_true(tau, sigma0, beta, sigma_min)
  # mu is a martingale: each step's variance equals the drop in remaining variance
  mu0 <- rnorm(1, 0, 10)
  dv  <- pmax(0, head(sig, -1)^2 - tail(sig, -1)^2)
  mu  <- mu0 + c(0, cumsum(rnorm(length(dv), 0, sqrt(dv))))
  snaps <- tibble(ts = kickoff_ts + mins * 60, mu = mu, sigma = sig, tau = tau)
  list(
    raw   = quotes_from_path(game_key, snaps, mu0, ...),
    truth = snaps |> mutate(game_key = game_key),
    kickoff = tibble(game_key = game_key, kickoff_ts = kickoff_ts)
  )
}

simulate_games <- function(n_games = 40, seed = 1, ...) {
  set.seed(seed)
  sims <- map(sprintf("G%03d", seq_len(n_games)), simulate_game, ...)
  list(raw      = bind_rows(map(sims, "raw")),
       truth    = bind_rows(map(sims, "truth")),
       kickoffs = bind_rows(map(sims, "kickoff")),
       ref_teams = tibble(game_key = sprintf("G%03d", seq_len(n_games)), ref_team = "AAA"))
}

#' One game with a real clock (quarters, halftime, scoring plays) for the
#' clock-join and universe tests. Returns Kalshi-style quotes (SIM- tickers),
#' truth, and CFBD-style plays (wall_true = true wall time of each play).
simulate_clock_game <- function(key, kick, hc, ac, home, away, week,
                                sigma_a = 13.5, sigma_b = 0.07, sigma_c = 1, ladder_alpha = 1,
                                spacing = 1, anticipation = TRUE) {
  f <- runif(1, 0.9, 1.1); qlen <- 49 * f; half <- 20
  bounds <- c(0, qlen, 2 * qlen, 2 * qlen + half, 3 * qlen + half, 4 * qlen + half)
  elapsed_at <- function(wm) approx(bounds, c(0, 900, 1800, 1800, 2700, 3600), xout = wm, rule = 2)$y
  delta <- runif(1, -0.4, 0.4)
  rate <- c(TD_h = 1.6 * (1 + delta), TD_a = 1.6 * (1 - delta), FG_h = 1, FG_a = 1)
  ev <- purrr::map_dfr(names(rate), function(n) {
    k <- rpois(1, rate[[n]])
    tibble(e = runif(k, 30, 3570), team = if (grepl("_h$", n)) "home" else "away",
           pts = if (grepl("^TD", n)) 7 else 3)
  })
  while (nrow(ev) < 5) ev <- bind_rows(ev, tibble(e = runif(1, 30, 3570), team = sample(c("home", "away"), 1), pts = 7))
  ev <- arrange(ev, e)
  margin_at <- function(e) vapply(e, function(x) sum(ev$pts[ev$e <= x & ev$team == "home"]) -
                                     sum(ev$pts[ev$e <= x & ev$team == "away"]), numeric(1))
  if (margin_at(3600) == 0) ev <- bind_rows(ev, tibble(e = 3590, team = "home", pts = 3))
  s0 <- 7 * (rate[["TD_h"]] - rate[["TD_a"]]); sig0 <- sigma_a + sigma_b * abs(s0)
  signed <- ifelse(ev$team == "home", ev$pts, -ev$pts)
  # anticipation: 70% of a score priced in during the drive (as real markets do,
  # which matters for the clock join). It makes the simulated price predictable,
  # so efficiency tests switch it off.
  antic <- function(e) if (!anticipation) 0 * e else vapply(e, function(x) { w <- ev$e > x & ev$e - x < 120
    sum(0.7 * signed[w] * (1 - (ev$e[w] - x) / 120)) }, numeric(1))
  wmin <- seq(-90, ceiling(4 * qlen + half) + 15)
  e_w <- elapsed_at(wmin); tau <- 1 - e_w / 3600
  mg <- margin_at(e_w)
  snaps <- tibble(ts = kick + wmin * 60, tau = tau, margin = mg, mu = mg + s0 * tau + antic(e_w),
                  sigma = sqrt(sig0^2 * tau + sigma_c^2))
  raw <- quotes_from_path(key, snaps, mu0 = s0, codes = c(hc, ac), spacing = spacing, ladder_alpha = ladder_alpha)
  pw <- sort(c(seq(0, 2 * qlen, by = 0.75), seq(2 * qlen + half, 4 * qlen + half, by = 0.75)))
  pe <- elapsed_at(pw)
  pts_h <- vapply(pe, function(x) sum(ev$pts[ev$e <= x & ev$team == "home"]), numeric(1))
  pts_a <- vapply(pe, function(x) sum(ev$pts[ev$e <= x & ev$team == "away"]), numeric(1))
  per <- pmin(4, floor(pe / 900) + 1); rem_q <- pmax(0, 900 * per - pe)
  off_home <- seq_along(pw) %% 2 == 0
  plays <- tibble(play_id = seq_along(pw), period = per, minutes = floor(rem_q / 60), seconds = round(rem_q %% 60),
                  offense = if_else(off_home, home, away), defense = if_else(off_home, away, home),
                  offenseScore = if_else(off_home, pts_h, pts_a), defenseScore = if_else(off_home, pts_a, pts_h),
                  wall_true = kick + pw * 60)
  list(key = key, kick = kick, hc = hc, ac = ac, home = home, away = away, week = week,
       raw = raw, truth = mutate(snaps, game_key = key, W_true = pnorm(mu / sigma)), plays = plays,
       final_h = sum(ev$pts[ev$team == "home"]), final_a = sum(ev$pts[ev$team == "away"]))
}
