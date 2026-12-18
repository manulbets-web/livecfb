# stage3.R
# Validation of the empirical transfer function.
#   validate_history()        leave-one-season-out, pregame: empirical vs normal vs book moneylines,
#                             scored against what actually happened
#   transfer_error_compare()  Kalshi, pregame and in-game: normal vs empirical against the winner market

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(tidyr) })

.line_bucket <- function(S) {
  cut(S, c(-Inf, 2, 3.5, 6, 7.5, 10.5, 14.5, 21, Inf),
      labels = c("0-2", "2.5-3.5 (key 3)", "4-6", "6.5-7.5 (key 7)", "8-10.5", "11-14.5", "15-21", "21.5+"))
}
.logloss <- function(p, y) { p <- pmin(pmax(p, 1e-4), 1 - 1e-4); -mean(y * log(p) + (1 - y) * log(1 - p)) }

#' Leave-one-season-out pregame check. For each held-out game the inputs are
#' the closing spread at -110/-110 (q = 0.5 at L = S); the model is built
#' without that season.
validate_history <- function(hist, bw_m = 1.5) {
  g <- hist$games; st <- hist$states
  map_dfr(sort(unique(g$season)), function(s) {
    tab <- build_transfer_table(filter(st, season != s), filter(g, season != s),
                                pregame_only = TRUE, bw_m = bw_m)
    te <- filter(g, season == s)
    if (nrow(te) == 0) return(NULL)
    W_emp <- transfer(tab, L = te$S, q = 0.5, tau = 1, c = 0, S_team = te$S)$W
    sf <- lm(abs(M - S) ~ S, data = filter(g, season != s))
    sig <- pmax(5, predict(sf, te) / sqrt(2 / pi))
    te |> transmute(game_id = cfbd_id, season, S, win = as.numeric(M > 0),
                    W_emp = W_emp, W_norm = pnorm(S / sig),
                    W_book = devig(fav_ml, dog_ml))
  })
}

summarise_history_validation <- function(v) {
  one <- function(d, label) {
    b <- filter(d, is.finite(W_book))
    tibble(bucket = label, n = nrow(d), win_rate = mean(d$win),
           W_emp = mean(d$W_emp), W_norm = mean(d$W_norm),
           logloss_emp = .logloss(d$W_emp, d$win), logloss_norm = .logloss(d$W_norm, d$win),
           n_book = nrow(b), W_book = if (nrow(b)) mean(b$W_book) else NA_real_,
           logloss_book = if (nrow(b)) .logloss(b$W_book, b$win) else NA_real_,
           logloss_emp_bookrows = if (nrow(b)) .logloss(b$W_emp, b$win) else NA_real_)
  }
  v <- filter(v, is.finite(W_emp))
  bind_rows(one(v, "all"),
            map_dfr(levels(.line_bucket(0)), function(l) {
              d <- filter(v, .line_bucket(S) == l); if (nrow(d)) one(d, l) else NULL
            }))
}

#' By exact closing line: model differences and realized win rate, relative to the normal.
history_by_line <- function(v, max_S = 21) {
  v |> filter(is.finite(W_emp), S <= max_S) |>
    group_by(S) |>
    summarise(n = n(), emp_minus_norm = mean(W_emp - W_norm),
              book_minus_norm = mean(W_book - W_norm, na.rm = TRUE),
              n_book = sum(is.finite(W_book)),
              realized_minus_norm = mean(win - W_norm),
              realized_se = sd(win) / sqrt(n()), .groups = "drop")
}

#' Kalshi: normal (stage-2 sigma(tau)) vs empirical, single near-the-money line
#' -> moneyline, against the winner market, favorite's side.
transfer_error_compare <- function(prep, snap, tab, sig_params, p_band = c(0.35, 0.65), max_wba = 0.04) {
  pre <- game_pregame(snap)
  fits <- snap |>
    filter(ok, clock_ok, !near_score, is.finite(W_mkt), W_ba <= max_wba,
           phase %in% c("pregame", "Q1", "Q2", "half", "Q3", "Q4")) |>
    inner_join(select(pre, game_key, S, mu_pre), by = "game_key") |>
    select(game_key, ts, mu, sigma, tau, phase, W_mkt, S, mu_pre, ref_margin_now)
  rows <- prep$points |>
    filter(p >= p_band[1], p <= p_band[2]) |>
    select(game_key, ts, x, p) |>
    inner_join(fits, by = c("game_key", "ts")) |>
    mutate(sg = if_else(mu >= 0, 1, -1),
           L = sg * x, q = if_else(sg > 0, p, 1 - p), Wf = if_else(sg > 0, W_mkt, 1 - W_mkt),
           c_f = sg * coalesce(ref_margin_now, 0), S_f = sg * mu_pre,
           W_norm = pnorm(L / sigma_model(tau, S, sig_params) + qnorm(q)),
           stage = factor(case_when(phase == "pregame" ~ "pregame", tau > 0.5 ~ "1st half",
                                    TRUE ~ "2nd half"), c("pregame", "1st half", "2nd half")))
  emp <- transfer(tab, L = rows$L, q = rows$q, tau = rows$tau, c = rows$c_f, S_team = rows$S_f)
  rows <- rows |> mutate(W_emp = emp$W, clamped = emp$clamped,
                         err_norm = 100 * (W_norm - Wf), err_emp = 100 * (W_emp - Wf))
  agg <- rows |>
    filter(is.finite(err_emp)) |>
    pivot_longer(c(err_norm, err_emp), names_to = "method", values_to = "err") |>
    mutate(method = recode(method, err_norm = "normal", err_emp = "empirical")) |>
    group_by(stage, method, L, game_key) |> summarise(e = mean(err), .groups = "drop") |>
    group_by(stage, method, L) |>
    summarise(n_games = n(), err = mean(e), se = if (n() > 1) sd(e) / sqrt(n()) else NA_real_,
              .groups = "drop")
  list(rows = rows, table = agg)
}

# ---------------------------------------------------------------------------
# Dispersion: is the margin distribution as wide as history says?
# ---------------------------------------------------------------------------

#' Spread of final margins around the closing line, by season (era check).
history_dispersion <- function(games) {
  games |>
    group_by(season) |>
    summarise(n = n(), mean_resid = mean(M - S), sd_resid = sd(M - S),
              sigma_mad = mean(abs(M - S)) * sqrt(pi / 2), .groups = "drop")
}

#' Standard deviation of the margin still to come: history (model table) vs
#' the Kalshi ladder's sigma(tau) from stage 2, at matched expected margins.
dispersion_vs_kalshi <- function(tab, sig_params, taus = c(1, 0.75, 0.5, 0.25, 0.1),
                                 S = c(3.5, 7, 14)) {
  g <- expand.grid(tau = taus, S = S)
  map_dfr(seq_len(nrow(g)), function(i) {
    t <- g$tau[i]; s <- g$S[i]; m <- s * t
    P <- .slice(tab, t); j <- which.min(abs(tab$m_grid - m)); p <- P[, j]; r <- tab$r_grid
    mu <- sum(r * p)
    tibble(tau = t, pregame_spread = s, history_sd = sqrt(sum((r - mu)^2 * p)),
           kalshi_sigma = sigma_model(t, s, sig_params),
           support = tab$N[j, which.min(abs(tab$tau_grid - t))])
  }) |> mutate(ratio = history_sd / kalshi_sigma)
}
