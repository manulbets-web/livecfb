# stage2.R
# With the real game clock attached:
#   fit_sigma_tau()     sigma(tau) = sqrt((a + b*S)^2 * tau^beta + c^2), S = |pregame spread|
#   transfer_error()    single-line spread -> moneyline error vs the winner market
#   hist_key_numbers()  realized margin frequencies vs the normal (CFBD history)
#   kalshi_key_numbers() the same excess mass implied by the Kalshi ladders

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(tidyr) })

sigma_model <- function(tau, S, p) {
  sqrt((p[["a"]] + p[["b"]] * S)^2 * pmax(tau, 0)^p[["beta"]] + p[["c"]]^2)
}

#' Per-game pregame spread S (|median pregame mu_hat|) and pregame sigma.
game_pregame <- function(snap) {
  snap |>
    filter(ok, phase == "pregame") |>
    group_by(game_key) |>
    summarise(mu_pre = median(mu), S = abs(median(mu)), sig0_g = median(sigma),
              n_pre = n(), .groups = "drop")
}

#' Rows usable for sigma(tau): ok fit, clock aligned, not around a score, not OT/post.
sigma_rows <- function(snap, pregame_window_min = 60) {
  snap |>
    filter(ok, clock_ok, !near_score, phase %in% c("pregame", "Q1", "Q2", "half", "Q3", "Q4"),
           phase != "pregame" | (kickoff_ts - ts) <= pregame_window_min * 60)
}

.fit_once <- function(pts, start) {
  tryCatch(
    nls(log(sigma) ~ 0.5 * log((a + b * S)^2 * tau^beta + c^2),
        data = pts, start = start, algorithm = "port",
        lower = c(a = 3, b = -0.5, beta = 0.2, c = 0),
        upper = c(a = 30, b = 1, beta = 3, c = 12),
        control = nls.control(maxiter = 200, warnOnly = TRUE)),
    error = function(e) NULL)
}

#' Fit sigma(tau). Each game gets equal weight: snapshots are reduced to one
#' median per game per tau bin first. CIs from a game-level bootstrap.
fit_sigma_tau <- function(snap, nbins = 40, B = 200, seed = 1) {
  pre <- game_pregame(snap)
  d <- sigma_rows(snap) |> inner_join(select(pre, game_key, S, sig0_g), by = "game_key")
  pts <- d |>
    mutate(tbin = if_else(phase == "pregame", nbins + 1L,
                          as.integer(pmin(nbins, floor(tau * nbins) + 1)))) |>
    group_by(game_key, tbin) |>
    summarise(tau = median(tau), sigma = median(sigma), S = first(S), sig0_g = first(sig0_g),
              n = n(), .groups = "drop") |>
    filter(tau > 0.005, sigma > 0)
  start <- c(a = 13.5, b = 0.05, beta = 1, c = 1)
  fit <- .fit_once(pts, start)
  if (is.null(fit)) stop("sigma(tau) fit failed; check stage2_snapshots for tau coverage")
  est <- coef(fit)
  fit_b1 <- tryCatch(nls(log(sigma) ~ 0.5 * log((a + b * S)^2 * tau + c^2), data = pts,
                         start = start[c("a", "b", "c")], algorithm = "port",
                         lower = c(a = 3, b = -0.5, c = 0), upper = c(a = 30, b = 1, c = 12)),
                     error = function(e) NULL)
  set.seed(seed)
  games <- unique(pts$game_key)
  boot <- map_dfr(seq_len(B), function(i) {
    g <- sample(games, replace = TRUE)
    bp <- map_dfr(seq_along(g), ~ filter(pts, game_key == g[.x]) |> mutate(game_key = paste0(game_key, "#", .x)))
    f <- suppressWarnings(.fit_once(bp, est))
    if (is.null(f)) NULL else as_tibble(as.list(coef(f)))
  })
  ci <- map_dfr(names(est), function(n) {
    tibble(param = n, estimate = unname(est[n]),
           lo95 = unname(quantile(boot[[n]], 0.025, na.rm = TRUE)),
           hi95 = unname(quantile(boot[[n]], 0.975, na.rm = TRUE)))
  })
  half <- d |> filter(phase == "half") |> group_by(game_key) |>
    summarise(r = median(sigma) / first(sig0_g), .groups = "drop")
  list(params = est, ci = ci, points = pts, n_games = length(games),
       rss = sum(residuals(fit)^2),
       rss_beta1 = if (!is.null(fit_b1)) sum(residuals(fit_b1)^2) else NA_real_,
       params_beta1 = if (!is.null(fit_b1)) coef(fit_b1) else NULL,
       halftime_ratio = median(half$r), halftime_games = nrow(half))
}

#' Single-line transfer error. For every strike near the money (a stand-in for
#' a sportsbook main line), convert that one line to a moneyline with the
#' normal and compare with the Kalshi winner market, from the favorite's side.
#'   L  = favorite's line (favorite -L), q = P(favorite covers L)
#'   W  = Phi(L / sigma + qnorm(q))
#' err_oracle uses this minute's ladder sigma_hat (isolates key-number error);
#' err_model uses sigma(tau) from the fit (what you would deploy).
transfer_error <- function(prep, snap, params, p_band = c(0.35, 0.65), max_wba = 0.04) {
  pre <- game_pregame(snap)
  fits <- snap |>
    filter(ok, clock_ok, !near_score, is.finite(W_mkt), W_ba <= max_wba,
           phase %in% c("pregame", "Q1", "Q2", "half", "Q3", "Q4")) |>
    inner_join(select(pre, game_key, S), by = "game_key") |>
    select(game_key, ts, mu, sigma, tau, phase, W_mkt, S)
  rows <- prep$points |>
    filter(p >= p_band[1], p <= p_band[2]) |>
    select(game_key, ts, x, p) |>
    inner_join(fits, by = c("game_key", "ts")) |>
    mutate(sg = if_else(mu >= 0, 1, -1),
           L  = sg * x, q = if_else(sg > 0, p, 1 - p), Wf = if_else(sg > 0, W_mkt, 1 - W_mkt),
           sig_m = sigma_model(tau, S, params),
           err_oracle = 100 * (pnorm(L / sigma + qnorm(q)) - Wf),
           err_model  = 100 * (pnorm(L / sig_m + qnorm(q)) - Wf),
           stage = case_when(phase == "pregame" ~ "pregame",
                             tau > 0.5 ~ "1st half", TRUE ~ "2nd half"))
  agg <- rows |>
    pivot_longer(c(err_oracle, err_model), names_to = "sigma_source", values_to = "err") |>
    mutate(sigma_source = recode(sigma_source, err_oracle = "ladder sigma_hat",
                                 err_model = "sigma(tau) model")) |>
    group_by(stage, sigma_source, L, game_key) |>
    summarise(e = mean(err), .groups = "drop") |>
    group_by(stage, sigma_source, L) |>
    summarise(n_games = n(), err = mean(e),
              se = if (n() > 1) sd(e) / sqrt(n()) else NA_real_, .groups = "drop") |>
    mutate(stage = factor(stage, c("pregame", "1st half", "2nd half")))
  list(rows = rows, table = agg)
}

# ---------------------------------------------------------------------------
# Key numbers
# ---------------------------------------------------------------------------

.S_BREAKS <- c(0, 3, 7, 10, 14, 21, 60)

#' Excess probability of the favorite winning by exactly k, relative to a
#' normal, in historical CFBD games. Weighted to match `S_target` (the
#' Kalshi games' pregame spreads) so the comparison is like for like.
hist_key_numbers <- function(lines, S_target = NULL, k_range = -21:35) {
  g <- lines |>
    filter(is.finite(spread), is.finite(home_score), is.finite(away_score),
           home_score != away_score, abs(spread) <= 45) |>
    mutate(S = abs(spread),
           M = if_else(spread <= 0, home_score - away_score, away_score - home_score))
  # normal baseline: sigma linear in S, fit to the residual spread
  sfit <- lm(abs(M - S) ~ S, data = g)              # E|e| = sigma * sqrt(2/pi)
  g$sig <- pmax(5, predict(sfit, g) / sqrt(2 / pi))
  # weights to match the target S distribution
  g$w <- 1
  if (!is.null(S_target) && length(S_target) > 0) {
    tb <- table(cut(S_target, .S_BREAKS, right = FALSE)) / length(S_target)
    hb <- table(cut(g$S, .S_BREAKS, right = FALSE)) / nrow(g)
    ratio <- as.numeric(tb / hb); ratio[!is.finite(ratio)] <- 0
    g$w <- ratio[as.integer(cut(g$S, .S_BREAKS, right = FALSE))]
  }
  W <- sum(g$w)
  ex <- map_dfr(k_range, function(k) {
    p_norm <- pnorm((k + 0.5 - g$S) / g$sig) - pnorm((k - 0.5 - g$S) / g$sig)
    hit <- as.numeric(g$M == k)
    tibble(k = k, realized = sum(g$w * hit) / W, normal = sum(g$w * p_norm) / W,
           se = sqrt(sum(g$w^2 * (hit - p_norm)^2)) / W)
  }) |> mutate(excess = realized - normal)
  list(table = ex, n_games = nrow(g), sigma_fit = coef(sfit) / sqrt(2 / pi))
}

#' Excess mass at each margin k implied by the Kalshi ladders (pregame), from
#' the ladder's own normal fit: r(k - 0.5) - r(k + 0.5), favorite's side.
kalshi_key_numbers <- function(prep, snap, k_range = -21:35) {
  r <- ladder_residuals(prep, snap |> filter(phase == "pregame")) |>
    mutate(sg = if_else(mu >= 0, 1, -1), xf = sg * x, rf = sg * resid) |>
    select(game_key, ts, xf, rf)
  map_dfr(k_range, function(k) {
    lo <- filter(r, abs(xf - (k - 0.5)) < 1e-6) |> select(game_key, ts, r_lo = rf)
    hi <- filter(r, abs(xf - (k + 0.5)) < 1e-6) |> select(game_key, ts, r_hi = rf)
    e <- inner_join(lo, hi, by = c("game_key", "ts")) |>
      group_by(game_key) |> summarise(e = mean(r_lo - r_hi), .groups = "drop")
    tibble(k = k, excess = if (nrow(e)) mean(e$e) else NA_real_,
           se = if (nrow(e) > 1) sd(e$e) / sqrt(nrow(e)) else NA_real_, n_games = nrow(e))
  })
}
