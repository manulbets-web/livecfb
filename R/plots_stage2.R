# plots_stage2.R
suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })

.KEYS <- c(3, 7, 10, 14, 17, 21)

#' sigma_hat vs tau with the fitted curve (at the median spread) and the
#' Brownian reference sigma0 * sqrt(tau).
plot_sigma_tau <- function(sf) {
  p <- sf$params
  S_med <- median(unique(sf$points[c("game_key", "S")])$S)
  binned <- sf$points |>
    mutate(b = cut(tau, seq(0, 1.0001, length.out = 26), include.lowest = TRUE)) |>
    group_by(b) |>
    summarise(tau = median(tau), med = median(sigma), lo = quantile(sigma, .25),
              hi = quantile(sigma, .75), .groups = "drop")
  curve <- tibble(tau = seq(0, 1, 0.005)) |>
    mutate(fit = sigma_model(tau, S_med, p),
           brownian = (p[["a"]] + p[["b"]] * S_med) * sqrt(tau))
  ggplot() +
    geom_point(data = sf$points, aes(tau, sigma), alpha = 0.12, size = 0.7, colour = "#2b6cb0") +
    geom_linerange(data = binned, aes(tau, ymin = lo, ymax = hi), colour = "#1a365d") +
    geom_point(data = binned, aes(tau, med), colour = "#1a365d", size = 1.6) +
    geom_line(data = curve, aes(tau, fit), colour = "#c53030", linewidth = 1) +
    geom_line(data = curve, aes(tau, brownian), colour = "grey40", linetype = 2) +
    scale_x_reverse() +
    labs(title = "sigma vs game time remaining",
         subtitle = sprintf(paste0("Red: fit sqrt((%.2f + %.3f S)^2 tau^%.2f + %.2f^2) at median S = %.1f.",
                                   "  Dashed: sigma0 sqrt(tau)\nDots: one per game per tau bin; dark: binned median and IQR"),
                            p[["a"]], p[["b"]], p[["beta"]], p[["c"]], S_med),
         x = "tau (fraction of regulation remaining; kickoff at left)", y = "sigma_hat (points)") +
    theme_minimal(base_size = 11)
}

#' Brownian check: (sigma_hat / pregame sigma)^2 should equal tau.
plot_brownian <- function(sf) {
  d <- sf$points |> mutate(r2 = (sigma / sig0_g)^2) |> filter(is.finite(r2))
  binned <- d |> mutate(b = cut(tau, seq(0, 1.0001, length.out = 21), include.lowest = TRUE)) |>
    group_by(b) |> summarise(tau = median(tau), med = median(r2), .groups = "drop")
  ggplot(d, aes(tau, r2)) +
    geom_abline(colour = "grey40", linetype = 2) +
    geom_point(alpha = 0.12, size = 0.7, colour = "#2b6cb0") +
    geom_line(data = binned, aes(tau, med), colour = "#c53030", linewidth = 1) +
    coord_cartesian(ylim = c(0, 1.3)) +
    labs(title = "Brownian check: share of pregame variance still to come",
         subtitle = sprintf("(sigma_hat / pregame sigma)^2 vs tau; dashed = Brownian (equal to tau). Halftime ratio sigma/sigma0 = %.3f (Brownian 0.707, %d games)",
                            sf$halftime_ratio, sf$halftime_games),
         x = "tau", y = "(sigma / sigma0)^2") +
    theme_minimal(base_size = 11)
}

#' Transfer error by line: what a normal anchored on one line gets wrong.
plot_transfer <- function(te, max_L = 24.5, min_games = 5) {
  d <- te$table |> filter(L > 0, L <= max_L, n_games >= min_games)
  ggplot(d, aes(L, err, colour = sigma_source)) +
    geom_vline(xintercept = .KEYS, colour = "#c53030", alpha = 0.25, linetype = 2) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_linerange(aes(ymin = err - 1.96 * se, ymax = err + 1.96 * se),
                   position = position_dodge(width = 0.4), alpha = 0.6) +
    geom_point(position = position_dodge(width = 0.4)) +
    facet_wrap(~ stage, ncol = 1) +
    scale_colour_manual(values = c("ladder sigma_hat" = "#2b6cb0", "sigma(tau) model" = "#dd6b20")) +
    labs(title = "Single-line moneyline error by favorite's line",
         subtitle = "Normal moneyline from one near-the-money line minus Kalshi winner mid, favorite's side (points of win prob)\nPositive = normal overprices the favorite; bars = 95% CI clustered by game; red = key numbers",
         x = "favorite's line L (favorite -L)", y = "error (points)", colour = NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "top")
}

#' Excess mass at each final margin: history vs Kalshi pregame ladders.
plot_key_compare <- function(hk, kk, k_lim = c(-14, 28)) {
  d <- bind_rows(
    hk$table |> transmute(k, excess = 100 * excess, se = 100 * se,
                          source = sprintf("realized, CFBD history (%d games)", hk$n_games)),
    kk |> transmute(k, excess = 100 * excess, se = 100 * se, source = "Kalshi pregame ladders")
  ) |> filter(k >= k_lim[1], k <= k_lim[2], is.finite(excess))
  ggplot(d, aes(k, excess, colour = source)) +
    geom_vline(xintercept = c(-rev(.KEYS), .KEYS), colour = "#c53030", alpha = 0.2, linetype = 2) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_linerange(aes(ymin = excess - 1.96 * se, ymax = excess + 1.96 * se),
                   position = position_dodge(width = 0.5), alpha = 0.6) +
    geom_point(position = position_dodge(width = 0.5)) +
    scale_colour_manual(values = c("#2b6cb0", "#dd6b20")) +
    labs(title = "Key numbers: probability of the favorite winning by exactly k, above a normal",
         subtitle = "Cents per contract; history weighted to the Kalshi games' spread mix; bars = 95% CI",
         x = "favorite's final margin k", y = "excess over normal (cents)", colour = NULL) +
    theme_minimal(base_size = 11) + theme(legend.position = "top")
}

#' Scoreboard check: mu_hat vs current margin + pregame spread * tau.
plot_scoreboard <- function(snap, games) {
  d <- snap |> filter(game_key %in% games, clock_ok, ok | flag == "step",
                      phase %in% c("pregame", "Q1", "Q2", "half", "Q3", "Q4")) |>
    group_by(game_key) |>
    mutate(mu0 = median(mu[phase == "pregame"]),
           naive = ref_margin_now + mu0 * tau,
           game_min = 60 * (1 - tau)) |> ungroup()
  ggplot(d, aes(game_min)) +
    geom_step(aes(y = ref_margin_now), colour = "grey55") +
    geom_line(aes(y = naive), colour = "#dd6b20", linetype = 2) +
    geom_line(aes(y = mu), colour = "#2b6cb0") +
    facet_wrap(~ game_key, scales = "free_y") +
    labs(title = "Clock join check: market vs scoreboard",
         subtitle = "Blue: ladder mu_hat. Grey: current margin (CFBD). Orange: margin + pregame spread x tau.\nScores should line up with jumps in mu_hat.",
         x = "game minutes elapsed", y = "reference team margin") +
    theme_minimal(base_size = 11)
}
