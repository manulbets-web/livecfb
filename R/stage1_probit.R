# stage1_probit.R
# Stage 1: per-snapshot probit fit of the Kalshi spread ladder.
#
# Model: D = reference team's final margin, D ~ N(mu, sigma^2) at each snapshot.
# Every spread strike gives a point on the survival curve P(D > x):
#   ref team "wins by over s"   -> x =  s, P(D > x) = mid
#   other team "wins by over s" -> x = -s, P(D > x) = 1 - mid
# Under normality, probit(P(D > x)) = mu/sigma - x/sigma, a straight line in x.
# Weighted least squares per snapshot gives sigma_hat = -1/slope and
# mu_hat = -intercept/slope. The winner market is NOT used in the fit; it is
# carried along only as a held-out check (W_mkt vs W_ladder = Phi(mu/sigma)).

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(tidyr)
})

#' Convert grid snapshots into survival-curve points for the reference team.
#'
#' @param snaps     output of to_minute_grid() (or simulated equivalent):
#'                  game_key, ts, kind, team_code, strike, bid, ask
#' @param ref_teams tibble(game_key, ref_team)
#' @param max_ba    max bid-ask width (dollars) for a strike to be usable
#' @param p_lo,p_hi usable price range; the probit is unstable near 0 and 1
prep_ladder <- function(snaps, ref_teams, max_ba = 0.06, p_lo = 0.05, p_hi = 0.95) {
  spread <- snaps |>
    filter(kind == "spread") |>
    inner_join(ref_teams, by = "game_key") |>
    filter(is.finite(bid), is.finite(ask), bid > 0, ask < 1, ask >= bid,
           ask - bid <= max_ba) |>
    mutate(is_ref = team_code == ref_team,
           mid    = (bid + ask) / 2,
           x      = if_else(is_ref, strike, -strike),
           p      = if_else(is_ref, mid, 1 - mid),
           p_bid  = if_else(is_ref, bid, 1 - ask),   # lower bound on P(D > x)
           p_ask  = if_else(is_ref, ask, 1 - bid),   # upper bound on P(D > x)
           h      = (ask - bid) / 2)

  winner <- snaps |>
    filter(kind == "winner", is.finite(bid), is.finite(ask), ask >= bid, bid >= 0, ask <= 1) |>
    inner_join(ref_teams, by = "game_key") |>
    mutate(mid = (bid + ask) / 2,
           W   = if_else(team_code == ref_team, mid, 1 - mid),
           ba  = ask - bid) |>
    group_by(game_key, ts) |>
    slice_min(ba, n = 1, with_ties = FALSE) |>   # use the tighter of the two team markets
    ungroup() |>
    select(game_key, ts, W_mkt = W, W_ba = ba)

  list(points = spread, winner = winner, p_lo = p_lo, p_hi = p_hi)
}

#' Count arbitrage-level monotonicity violations: P(D > x) must not increase
#' with x, so a higher strike's bid above a lower strike's ask is an inversion.
.mono_violations <- function(x, p_bid, p_ask) {
  o <- order(x)
  x <- x[o]; lo <- p_bid[o]; hi <- p_ask[o]
  if (length(x) < 2) return(0L)
  # for each strike, compare its bid with the min ask of all lower strikes
  run_min_ask <- cummin(hi)
  sum(lo[-1] > run_min_ask[-length(run_min_ask)] + 1e-9)
}

FIT_COLS <- c("n", "sigma", "mu", "a", "b", "v_aa", "v_bb", "v_ab", "rss_w", "df",
              "curv", "curv_t", "mono_viol", "x_min", "x_max", "z_range", "w_local", "local_gap")

#' Nearly model-free win probability from the ladder: probit-interpolate
#' P(D > x) at x = 0 between the nearest quoted strikes on each side (within
#' +-max_local). Final margins can't be 0 (overtime) and are rarely +-1, so
#' the bracket from the +-1.5 strikes is tight.
.local_w <- function(x, p, max_local = 4.5, plim = c(0.02, 0.98)) {
  k <- is.finite(p) & p >= plim[1] & p <= plim[2]
  x <- x[k]; p <- p[k]
  lo <- which(x < 0 & x >= -max_local); hi <- which(x > 0 & x <= max_local)
  if (!length(lo) || !length(hi)) return(c(NA_real_, NA_real_))
  i <- lo[which.max(x[lo])]; j <- hi[which.min(x[hi])]
  z <- qnorm(c(p[i], p[j])); w <- (0 - x[i]) / (x[j] - x[i])
  c(pnorm(z[1] + w * (z[2] - z[1])), x[j] - x[i])
}

#' Fit one snapshot (vector inputs, for speed). Returns a numeric vector
#' named FIT_COLS. Covariance terms v_* are the UNSCALED (X'WX)^-1; the
#' residual scale is applied later in run_stage1() with shrinkage.
fit_snapshot <- function(x, p, h, p_bid, p_ask,
                         p_lo = 0.05, p_hi = 0.95, h_floor = 0.01, min_pts = 3) {
  out <- setNames(rep(NA_real_, length(FIT_COLS)), FIT_COLS)
  out["mono_viol"] <- .mono_violations(x, p_bid, p_ask)
  out[c("w_local", "local_gap")] <- .local_w(x, p)
  keep <- p >= p_lo & p <= p_hi
  x <- x[keep]; p <- p[keep]; h <- h[keep]
  out["n"] <- length(x)
  if (length(x) < min_pts || length(unique(x)) < min_pts) return(out)

  z <- qnorm(p)
  # delta method: var(probit(p)) ~ var(p) / phi(z)^2. var(p) is proxied by the
  # half bid-ask plus a one-tick floor; only RELATIVE weights matter, because
  # the absolute noise scale is estimated from residuals in run_stage1().
  w <- dnorm(z)^2 / (h^2 + h_floor^2)
  X <- cbind(1, x)
  fit <- lm.wfit(X, z, w)
  a <- fit$coefficients[1]; b <- fit$coefficients[2]
  if (!is.finite(b) || b >= 0) return(out)
  Vu <- tryCatch(solve(crossprod(X * sqrt(w))), error = function(e) NULL)
  if (is.null(Vu)) return(out)

  out[c("sigma", "mu", "a", "b")] <- c(-1 / b, -a / b, a, b)
  out[c("v_aa", "v_bb", "v_ab")]  <- c(Vu[1, 1], Vu[2, 2], Vu[1, 2])
  out["rss_w"] <- sum(w * fit$residuals^2)
  out["df"]    <- length(x) - 2
  out[c("x_min", "x_max")] <- range(x)
  out["z_range"] <- diff(range(z))

  # curvature: quadratic term in the probit plot (0 under normality);
  # nonzero = skew / key-number lumpiness in the margin distribution.
  if (length(x) >= 5 && length(unique(x)) >= 4) {
    xc <- x - mean(x)
    Xq <- cbind(1, xc, xc^2)
    fq <- lm.wfit(Xq, z, w)
    Vq <- tryCatch(solve(crossprod(Xq * sqrt(w))), error = function(e) NULL)
    if (!is.null(Vq)) {
      s2q <- sum(w * fq$residuals^2) / (length(x) - 3)
      out["curv"]   <- fq$coefficients[3]
      out["curv_t"] <- fq$coefficients[3] / sqrt(Vq[3, 3] * s2q)
    }
  }
  out
}

#' Run stage 1 across all snapshots.
#'
#' Standard errors: each snapshot has only a handful of strikes, so its own
#' residual variance is very noisy. The scale is shrunk toward the pooled
#' value (empirical-Bayes, as in limma): s2_i = (df_i*chi2_i + df0*chi2_pool)/(df_i + df0).
#'
#' Quality flags (first failing check wins; only flag == "ok" sets ok = TRUE):
#'   too_few     fewer than min_pts usable strikes, or no downward slope
#'   mono        arbitrage-level inversion in the ladder
#'   flat        usable strikes span < min_z_range in probit units, so the slope
#'               (sigma) is barely identified (e.g. 3 strikes all priced ~93c)
#'   implausible sigma outside sigma_range or |mu| > max_abs_mu
#'   imprecise   sigma_se / sigma > max_rel_se
#'   step        chi2_red > step_mult x median: the ladder is a step, not a line.
#'               Typical late in decided games, when the margin has collapsed onto
#'               a few integers. Kept for the discrete-regime model, not for sigma(tau).
#'
#' Returns one row per (game_key, ts) with sigma_hat, mu_hat, SEs, flags,
#' diagnostics, W_ladder = Phi(mu/sigma), and the held-out winner mid W_mkt.
run_stage1 <- function(prep, h_floor = 0.01, min_pts = 3, df0 = 4,
                       min_z_range = 0.5, sigma_range = c(1, 30), max_abs_mu = 60,
                       max_rel_se = 0.5, step_mult = 10) {
  stage1_finalize(stage1_raw_fits(prep, h_floor = h_floor, min_pts = min_pts),
                  min_pts = min_pts, df0 = df0, min_z_range = min_z_range,
                  sigma_range = sigma_range, max_abs_mu = max_abs_mu,
                  max_rel_se = max_rel_se, step_mult = step_mult)
}

#' Per-snapshot fits without any pooling, plus the winner-market quote.
#' Safe to run one game at a time; stage1_finalize() then pools across games.
stage1_raw_fits <- function(prep, h_floor = 0.01, min_pts = 3) {
  pts <- prep$points
  if (nrow(pts) == 0) return(NULL)
  key <- paste(pts$game_key, pts$ts, sep = "|")
  idx <- split(seq_len(nrow(pts)), key)
  res <- vapply(idx, function(i) {
    fit_snapshot(pts$x[i], pts$p[i], pts$h[i], pts$p_bid[i], pts$p_ask[i],
                 prep$p_lo, prep$p_hi, h_floor, min_pts)
  }, numeric(length(FIT_COLS)))
  fits <- as_tibble(t(res))
  first <- vapply(idx, `[`, integer(1), 1)
  fits$game_key <- pts$game_key[first]
  fits$ts       <- pts$ts[first]
  left_join(fits, prep$winner, by = c("game_key", "ts"))
}

#' Pooled residual scale, standard errors and quality flags (see run_stage1).
stage1_finalize <- function(fits, min_pts = 3, df0 = 4, min_z_range = 0.5,
                            sigma_range = c(1, 30), max_abs_mu = 60,
                            max_rel_se = 0.5, step_mult = 10) {
  chi2  <- fits$rss_w / fits$df
  valid <- is.finite(fits$sigma) & fits$n >= min_pts
  good  <- valid & is.finite(chi2) & fits$df > 0
  chi2_med <- median(chi2[good])
  step  <- good & chi2 > step_mult * chi2_med
  pool  <- good & !step & fits$mono_viol == 0
  chi2_pool <- sum(fits$rss_w[pool]) / sum(fits$df[pool])
  df_i <- ifelse(is.finite(fits$df), fits$df, 0)
  s2 <- (df_i * ifelse(good, chi2, 0) + df0 * chi2_pool) / (df_i + df0)

  fits |>
    mutate(chi2_red = chi2,
           s2 = s2,
           sigma_se = sqrt(v_bb * s2) / b^2,
           # mu = -a/b, gradient (-1/b, a/b^2)
           mu_se = sqrt(s2 * ((1 / b^2) * v_aa + (a^2 / b^4) * v_bb - 2 * (a / b^3) * v_ab)),
           n = as.integer(n), mono_viol = as.integer(mono_viol),
           flag = case_when(
             !valid                                   ~ "too_few",
             mono_viol > 0                            ~ "mono",
             z_range < min_z_range                    ~ "flat",
             sigma < sigma_range[1] | sigma > sigma_range[2] |
               abs(mu) > max_abs_mu                   ~ "implausible",
             !is.finite(sigma_se) | sigma_se / sigma > max_rel_se ~ "imprecise",
             step                                     ~ "step",
             TRUE                                     ~ "ok"),
           ok = flag == "ok") |>
    select(game_key, ts, flag, ok, n, sigma, sigma_se, mu, mu_se, chi2_red, curv, curv_t,
           mono_viol, x_min, x_max, z_range, any_of(c("W_mkt", "W_ba")),
           W_local = w_local, local_gap) |>
    mutate(W_ladder = pnorm(mu / sigma)) |>
    arrange(game_key, ts) |>
    structure(chi2_pool = chi2_pool, chi2_median = chi2_med)
}

#' Add elapsed time and a crude tau proxy.
#' kickoffs: tibble(game_key, kickoff_ts) in unix seconds. Without kickoffs,
#' only minutes-before-last-snapshot is available.
#' tau_proxy assumes a ~200-minute game and is a PLACEHOLDER until the
#' play-by-play join supplies the real game clock.
add_time <- function(stage1, kickoffs = NULL, game_minutes = 200) {
  # "end" = last snapshot that passed every quality check (post-game and
  # collapsed end-game minutes would otherwise shift the time axis)
  out <- stage1 |>
    group_by(game_key) |>
    mutate(end_ok = if (any(ok)) max(ts[ok]) else max(ts),
           min_to_end = (end_ok - ts) / 60) |>
    ungroup() |>
    select(-end_ok)
  if (!is.null(kickoffs)) {
    out <- out |>
      left_join(kickoffs, by = "game_key") |>
      mutate(min_since_kick = (ts - kickoff_ts) / 60,
             tau_proxy = pmin(1, pmax(0, 1 - min_since_kick / game_minutes)))
  }
  out
}

#' Summaries for a quick look.
summarise_stage1 <- function(stage1) {
  ok <- filter(stage1, ok)
  live <- filter(ok, is.finite(W_mkt), W_mkt > 0.05, W_mkt < 0.95)
  list(
    snapshots_total = nrow(stage1),
    snapshots_ok    = nrow(ok),
    flags           = table(stage1$flag),
    games           = n_distinct(ok$game_key),
    median_chi2_red = median(ok$chi2_red, na.rm = TRUE),
    share_curv_sig  = mean(abs(ok$curv_t) > 2, na.rm = TRUE),
    W_check_mae     = mean(abs(ok$W_ladder - ok$W_mkt), na.rm = TRUE),
    W_check_mae_5_95 = mean(abs(live$W_ladder - live$W_mkt)),
    W_check_bias    = mean(ok$W_ladder - ok$W_mkt, na.rm = TRUE),
    W_check_corr    = suppressWarnings(cor(ok$W_ladder, ok$W_mkt, use = "complete.obs"))
  )
}

#' Per-strike residuals of the ok fits, in probability units (cents):
#' resid = observed P(D > x) - Phi((mu_hat - x) / sigma_hat).
#' Pooled over snapshots, systematic residuals at particular strikes are the
#' key-number structure the normal can't capture.
ladder_residuals <- function(prep, stage1) {
  fits <- stage1 |> filter(ok) |> select(game_key, ts, mu, sigma, any_of("min_to_end"))
  prep$points |>
    filter(p >= prep$p_lo, p <= prep$p_hi) |>
    inner_join(fits, by = c("game_key", "ts")) |>
    mutate(p_fit = pnorm((mu - x) / sigma),
           resid = p - p_fit)
}
