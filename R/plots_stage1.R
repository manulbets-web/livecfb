# plots_stage1.R
# Diagnostic figures for stage 1. All take the output of run_stage1() |> add_time().

suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })

.time_axis <- function(s1) {
  if ("min_since_kick" %in% names(s1)) {
    list(var = "min_since_kick", lab = "minutes since kickoff")
  } else {
    s1$neg_min_to_end <- -s1$min_to_end
    list(var = "neg_min_to_end", lab = "minutes before last ladder quote (~ game end)")
  }
}

#' sigma_hat over time for a set of games, with +/- 1.96 SE ribbons.
plot_sigma_by_game <- function(s1, games = NULL, max_games = 12) {
  s1 <- filter(s1, ok)
  if (!"min_since_kick" %in% names(s1)) s1$neg_min_to_end <- -s1$min_to_end
  ax <- .time_axis(s1)
  if (is.null(games)) {
    games <- s1 |> count(game_key, sort = TRUE) |> head(max_games) |> pull(game_key)
  }
  d <- filter(s1, game_key %in% games)
  ggplot(d, aes(.data[[ax$var]], sigma)) +
    geom_ribbon(aes(ymin = pmax(0, sigma - 1.96 * sigma_se), ymax = sigma + 1.96 * sigma_se),
                fill = "#2b6cb0", alpha = 0.18) +
    geom_line(colour = "#2b6cb0", linewidth = 0.5) +
    facet_wrap(~ game_key, scales = "free_x") +
    coord_cartesian(ylim = c(0, 25)) +
    labs(title = "Ladder-implied sigma by game",
         subtitle = "Per-minute probit fit of the spread ladder; ribbon = +/- 1.96 SE",
         x = ax$lab, y = "sigma_hat (points)") +
    theme_minimal(base_size = 11)
}

#' Pooled sigma_hat vs time (or tau_proxy / tau), binned median and IQR,
#' with an optional reference curve sqrt(sigma0^2 * tau + sigma_min^2).
plot_sigma_pooled <- function(s1, xvar = NULL, bins = 40, sigma0 = NULL, sigma_min = 0) {
  s1 <- filter(s1, ok)
  if (is.null(xvar)) {
    xvar <- if ("tau" %in% names(s1)) "tau" else if ("tau_proxy" %in% names(s1)) "tau_proxy" else {
      s1$neg_min_to_end <- -s1$min_to_end; "neg_min_to_end" }
  }
  b <- s1 |>
    mutate(bin = cut(.data[[xvar]], bins)) |>
    group_by(bin) |>
    summarise(x = median(.data[[xvar]]), med = median(sigma),
              lo = quantile(sigma, 0.25), hi = quantile(sigma, 0.75), n = n(),
              .groups = "drop") |>
    filter(n >= 20)
  p <- ggplot(b, aes(x, med)) +
    geom_linerange(aes(ymin = lo, ymax = hi), colour = "#2b6cb0", alpha = 0.5) +
    geom_point(colour = "#2b6cb0") +
    labs(title = "Pooled ladder-implied sigma",
         subtitle = "Binned median and IQR across all fitted snapshots",
         x = xvar, y = "sigma_hat (points)") +
    theme_minimal(base_size = 11)
  if (!is.null(sigma0) && xvar %in% c("tau", "tau_proxy")) {
    ref <- tibble(x = seq(0, 1, 0.01), y = sqrt(sigma0^2 * x + sigma_min^2))
    p <- p + geom_line(data = ref, aes(x, y), colour = "#c53030", linetype = 2)
  }
  p
}

#' Held-out check: ladder-implied Phi(mu/sigma) vs winner-market mid.
plot_W_check <- function(s1) {
  d <- filter(s1, ok, is.finite(W_mkt))
  ggplot(d, aes(W_mkt, W_ladder)) +
    geom_abline(colour = "grey50", linetype = 2) +
    geom_point(alpha = 0.08, size = 0.6, colour = "#2b6cb0") +
    coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    labs(title = "Held-out check: winner market vs ladder",
         subtitle = sprintf("MAE = %.3f across %d snapshots (winner market not used in fit)",
                            mean(abs(d$W_ladder - d$W_mkt)), nrow(d)),
         x = "Kalshi winner-market mid", y = "Phi(mu_hat / sigma_hat)") +
    theme_minimal(base_size = 11)
}

#' Probit plots for one game at a few snapshots: points should fall on a line
#' if the margin is normal; bends show skew/key-number structure.
plot_probit_game <- function(prep, s1, game, n_snaps = 4) {
  fits <- s1 |> filter(game_key == game, ok)
  if (nrow(fits) == 0) stop("no fitted snapshots for ", game)
  pick <- fits$ts[unique(round(seq(1, nrow(fits), length.out = n_snaps)))]
  pts <- prep$points |>
    filter(game_key == game, ts %in% pick, p >= prep$p_lo, p <= prep$p_hi) |>
    mutate(z = qnorm(p), z_lo = qnorm(pmax(p_bid, 1e-4)), z_hi = qnorm(pmin(p_ask, 1 - 1e-4)))
  lines <- fits |> filter(ts %in% pick) |>
    arrange(ts) |>
    mutate(label = sprintf("%s:  sigma=%.1f  mu=%+.1f",
                           format(as.POSIXct(ts, origin = "1970-01-01", tz = "UTC"), "%H:%M UTC"),
                           sigma, mu),
           label = factor(label, levels = label))
  pts <- left_join(pts, select(lines, ts, label), by = "ts")
  ggplot(pts, aes(x, z)) +
    geom_abline(data = lines, aes(intercept = mu / sigma, slope = -1 / sigma),
                colour = "#c53030") +
    geom_linerange(aes(ymin = z_lo, ymax = z_hi), colour = "grey60") +
    geom_point(colour = "#2b6cb0") +
    facet_wrap(~ label) +
    labs(title = paste("Probit plots:", game),
         subtitle = "probit P(D > x) vs strike x; red = WLS line; grey = bid/ask",
         x = "x (reference-team margin)", y = "probit P(D > x)") +
    theme_minimal(base_size = 11)
}

#' Key-number check: mean residual (observed minus normal-fit probability, in
#' cents) at each strike, pooled across games. Under a normal margin the
#' residuals scatter around 0. Mass at a key number k shows up as a +/- pair:
#' positive just below k (x = k - 0.5), negative just above (x = k + 0.5), and
#' mirrored for -k. SEs are clustered by game (game means first, then across games).
plot_key_numbers <- function(prep, s1, max_abs_x = 24.5, pregame_min = 200,
                             key_numbers = c(3, 7, 10, 14, 17, 21)) {
  r <- ladder_residuals(prep, s1)
  if (!"min_to_end" %in% names(r)) r$min_to_end <- Inf
  r <- r |>
    filter(abs(x) <= max_abs_x) |>
    mutate(phase = if_else(min_to_end > pregame_min, "pregame (> 200 min to end)",
                           "in-game (<= 200 min to end)"))
  by_game <- r |> group_by(phase, x, game_key) |> summarise(m = mean(resid), .groups = "drop")
  agg <- by_game |>
    group_by(phase, x) |>
    summarise(n_games = n(), mean = mean(m) * 100,
              se = if (n() > 1) sd(m) / sqrt(n()) * 100 else NA_real_, .groups = "drop") |>
    filter(n_games >= 5)
  kn <- c(-key_numbers, key_numbers)
  ggplot(agg, aes(x, mean)) +
    geom_vline(xintercept = kn, colour = "#c53030", alpha = 0.25, linetype = 2) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_linerange(aes(ymin = mean - 1.96 * se, ymax = mean + 1.96 * se), colour = "#2b6cb0", alpha = 0.6) +
    geom_point(colour = "#2b6cb0") +
    facet_wrap(~ phase, ncol = 1) +
    labs(title = "Key-number check: ladder residuals vs the normal fit",
         subtitle = "Mean observed minus fitted P(D > x), cents; bars = 95% CI clustered by game; red = key numbers",
         x = "strike x (reference-team margin)", y = "residual (cents)") +
    theme_minimal(base_size = 11)
}

#' Share of snapshots by quality flag over time (where the fit drops out).
plot_flags <- function(s1, bins = 30) {
  d <- s1 |> filter(is.finite(min_to_end), min_to_end >= -30)
  ggplot(d, aes(-min_to_end, fill = flag)) +
    geom_histogram(bins = bins, position = "fill") +
    scale_fill_manual(values = c(ok = "#2b6cb0", step = "#c53030", flat = "#dd6b20",
                                 implausible = "#805ad5", imprecise = "#d69e2e",
                                 mono = "#38a169", too_few = "grey70")) +
    labs(title = "Fit quality over the game",
         subtitle = "Share of snapshots by flag; 'step' = ladder collapsed onto a few margins",
         x = "minutes before last ok snapshot", y = "share") +
    theme_minimal(base_size = 11)
}
