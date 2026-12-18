# tests/test_leadership.R
# Simulated games with scores. One market shows the true win probability at once;
# the other closes 40% of its gap each minute. Every test must name the leader,
# both ways round, and must name nobody when neither market lags, including when
# the spread is simply the noisier of the two (as it is on Kalshi).
#   Rscript tests/test_leadership.R
suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(tidyr) })
source("R/efficiency.R"); source("R/leadership.R")
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("PASS:", msg, "\n") }

sim <- function(leader = c("moneyline", "spread", "none"), n_games = 60, n_min = 260, seed = 1,
                noise_ml = 0.003, noise_sp = 0.003) {
  leader <- match.arg(leader); set.seed(seed)
  map_dfr(seq_len(n_games), function(g) {
    sc <- sort(sample(45:(n_min - 12), 7)); sgn <- sample(c(-1, 1), 7, TRUE)
    jump <- numeric(n_min); jump[sc] <- sgn * runif(7, 0.3, 0.7)
    margin <- cumsum(replace(numeric(n_min), sc, sgn * 7))
    x <- qlogis(runif(1, 0.35, 0.65)) + cumsum(c(0, rnorm(n_min - 1, 0, 0.03)) + jump)
    p <- plogis(x)
    lagged <- numeric(n_min); lagged[1] <- p[1]
    for (t in 2:n_min) lagged[t] <- lagged[t - 1] + 0.4 * (p[t] - lagged[t - 1])
    ml <- if (leader == "spread") lagged else p
    sp <- if (leader == "moneyline") lagged else p
    tibble(game_key = sprintf("G%02d", g), ts = 1e9 + 60 * seq_len(n_min),
           phase = c(rep("pregame", 30), rep(c("Q1", "Q2", "Q3", "Q4"), length.out = n_min - 30) |> sort()),
           tau = 1 - pmax(0, seq_len(n_min) - 30) / (n_min - 30), near_score = FALSE, margin = margin,
           W_ml = ml + rnorm(n_min, 0, noise_ml), W_sp = sp + rnorm(n_min, 0, noise_sp))
  }) |> mutate(W_ml = pmin(pmax(W_ml, 0.02), 0.98), W_sp = pmin(pmax(W_sp, 0.02), 0.98))
}
verdict <- function(L) {
  cs <- L$cross_lag_summary
  so <- function(mv) filter(L$solo, mover == mv, windows == "all", minutes_after == 5)
  s1 <- filter(L$score, minute == 0)
  list(ccf = cs$spread_follows_1to5 - cs$moneyline_follows_1to5, ccf_se = cs$se_1to5,
       sp_follows = so("moneyline")$other_followed, ml_follows = so("spread")$other_followed,
       n_ml_solo = so("moneyline")$events, n_sp_solo = so("spread")$events,
       score_gap = s1$moneyline_done - s1$spread_done, ahead = s1$ml_ahead_mean_by_game, ahead_se = s1$ahead_se,
       g_ml = L$granger$moneyline_predicts_spread, g_sp = L$granger$spread_predicts_moneyline)
}

v <- verdict(L1 <- leadership(sim("moneyline", noise_sp = 0.01)))   # moneyline leads; spread also noisier
check(v$ccf > 0.3 && v$ccf > 4 * v$ccf_se, sprintf("moneyline leads: lagged correlation runs moneyline -> spread (%.2f)", v$ccf))
check(v$sp_follows > 0.7 && v$ml_follows < 0.3,
      sprintf("moneyline leads: spread follows its solo moves (%.0f%%), moneyline ignores the spread's (%.0f%%)",
              100 * v$sp_follows, 100 * v$ml_follows))
check(v$score_gap > 0.3 && v$ahead > 4 * v$ahead_se, sprintf("moneyline leads: it reprices scores first (ahead by %.0f%% in the score minute)", 100 * v$score_gap))
check(v$g_ml > 0.8 && v$g_sp < 0.2, sprintf("moneyline leads: lag test %.0f%% vs %.0f%% of games", 100 * v$g_ml, 100 * v$g_sp))

v <- verdict(leadership(sim("spread", seed = 2)))
check(v$ccf < -0.3 && v$ml_follows > 0.7 && (is.na(v$sp_follows) || v$sp_follows < 0.3) && v$score_gap < -0.3 && v$g_sp > 0.8 && v$g_ml < 0.2,
      sprintf("spread leads: all four tests flip (ccf %.2f; solo %.0f%% vs %.0f%%; score %.0f%%; lag test %.0f%% vs %.0f%%)",
              v$ccf, 100 * v$ml_follows, 100 * v$sp_follows, 100 * v$score_gap, 100 * v$g_sp, 100 * v$g_ml))

for (ns in c(0.003, 0.012)) {
  v <- verdict(leadership(sim("none", seed = 3, noise_sp = ns)))
  check(abs(v$ccf) < 0.05 && abs(v$score_gap) < 0.05 && abs(v$ahead) < 3 * v$ahead_se + 0.02 && v$g_ml < 0.15 && v$g_sp < 0.15,
        sprintf("neither lags (spread noise %.1fc): no leader named (ccf %+.3f; score %+.1f%%; lag test %.0f%% vs %.0f%%)",
                100 * ns, v$ccf, 100 * v$score_gap, 100 * v$g_ml, 100 * v$g_sp))
  if (v$n_sp_solo >= 20) check(v$ml_follows < 0.15, sprintf("neither lags: the spread's solo moves are noise and are not followed (%.0f%%, %d moves)",
                                                           100 * v$ml_follows, v$n_sp_solo))
}

# outputs: subsample table, message, figure
vol <- tibble(game_key = sprintf("G%02d", 1:60), spread_volume = runif(60, 1e4, 1e6), winner_volume = runif(60, 1e5, 5e6))
L <- leadership(sim("moneyline", noise_sp = 0.01), vol)
check(all(c("all games", "Q1", "Q4", "ladder volume: top third") %in% L$by_sample$sample) &&
        all(with(filter(L$by_sample, sample != "pregame (last 3 hours)"), spread_follows_1to5 > moneyline_follows_1to5)),
      "subsample table: every in-game subset names the moneyline")
f <- file.path(tempdir(), "lead.png"); plot_leadership(L, f); msg <- leadership_message(L)
check(file.exists(f) && file.size(f) > 2e4 && length(msg) == 4, "figure and plain-language summary written")
if (nzchar(Sys.getenv("LEAD_PNG"))) file.copy(f, Sys.getenv("LEAD_PNG"), overwrite = TRUE)
cat(msg, sep = "\n")
cat("All leadership checks passed.\n")
