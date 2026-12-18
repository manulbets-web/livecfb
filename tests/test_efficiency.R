# tests/test_efficiency.R
# Two simulated price series for the same win probability; the follower closes
# 40% of the gap each minute (what the real Kalshi data looks like). The tests must name the leader correctly, both ways round.
#   Rscript tests/test_efficiency.R
suppressPackageStartupMessages({ library(dplyr); library(purrr) })
source("R/efficiency.R")
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("PASS:", msg, "\n") }

sim <- function(leader = c("moneyline", "spread"), n_games = 40, n_min = 300, seed = 1) {
  leader <- match.arg(leader); set.seed(seed)
  map_dfr(seq_len(n_games), function(g) {
    x <- cumsum(c(qlogis(runif(1, 0.3, 0.7)), rnorm(n_min - 1, 0, 0.05)))   # true log-odds path
    p <- plogis(x)
    lagged <- numeric(n_min); lagged[1] <- p[1]                                # catches up 40% per minute
    for (t in 2:n_min) lagged[t] <- lagged[t - 1] + 0.4 * (p[t] - lagged[t - 1])
    fast <- p + rnorm(n_min, 0, 0.003); slow <- lagged + rnorm(n_min, 0, 0.003)
    tibble(game_key = sprintf("G%02d", g), ts = 1e9 + 60 * seq_len(n_min),
           phase = c(rep("pregame", 30), rep("Q1", n_min - 30)), tau = 1 - pmax(0, seq_len(n_min) - 30) / (n_min - 30),
           near_score = FALSE,
           W_ml = if (leader == "moneyline") fast else slow,
           W_sp = if (leader == "moneyline") slow else fast,
           win = as.numeric(runif(1) < tail(p, 1)))
  }) |> mutate(W_ml = pmin(pmax(W_ml, 0.03), 0.97), W_sp = pmin(pmax(W_sp, 0.03), 0.97))
}

for (lead in c("moneyline", "spread")) {
  d <- sim(lead)
  pd <- price_discovery(d, horizons = 5, skips = 2, windows = "all")
  ll <- lead_lag(d)
  seg <- filter(ll$by_segment, segment == "in-game, no score")
  if (lead == "moneyline") {
    check(pd$sp_moves > 2 * pd$sp_se && abs(pd$ml_moves) < 2 * pd$ml_se + 0.02,
          "moneyline leads: the spread closes the gap, the moneyline doesn't")
    check(seg$spread_follows > seg$moneyline_follows + 0.1 && ll$games_spread_follows >= 35,
          "moneyline leads: lead-lag says the spread follows")
  } else {
    check(pd$ml_moves < -2 * pd$ml_se && abs(pd$sp_moves) < 2 * pd$sp_se + 0.02,
          "spread leads: the moneyline closes the gap, the spread doesn't")
    check(seg$moneyline_follows > seg$spread_follows + 0.1 && ll$games_spread_follows <= 5,
          "spread leads: lead-lag says the moneyline follows")
  }
}
# A thin game whose in-game minutes come in isolated pairs: consecutive changes
# exist but never two in a row (the real-data crash in v0.8, game 25DEC23TOLLOU)
d <- sim("moneyline")
thin <- d |> filter(game_key == "G01") |> mutate(game_key = "THIN") |>
  filter(phase == "pregame" | row_number() %% 3 != 0)
ll <- lead_lag(bind_rows(d, thin))
check(is.na(filter(ll$per_game, game_key == "THIN")$spread_follows) && ll$games == 40,
      "a game with no consecutive in-game changes gets NA, not an error")
check(is.na(.cor2(c(1, NA), c(2, 3))) && is.na(.cor2(rep(1, 5), 1:5)), "safe correlation on degenerate input")

acc <- accuracy_at_checkpoints(sim("moneyline"))
check(nrow(acc) >= 4 && all(is.finite(acc$diff)), "accuracy table computed at checkpoints")
cat("All efficiency checks passed.\n")
