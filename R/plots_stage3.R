# plots_stage3.R
suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(purrr) })

.KEYS3 <- c(3, 7, 10, 14, 17, 21)

#' Empirical distribution of the margin still to come vs a normal with the same mean and sd.
plot_pmf_examples <- function(tab, cases = list(c(tau = 1, m = 3.5), c(tau = 1, m = 7),
                                                c(tau = 0.5, m = 2), c(tau = 0.1, m = 0))) {
  d <- map_dfr(cases, function(cs) {
    P <- .slice(tab, cs[["tau"]])
    j <- which.min(abs(tab$m_grid - cs[["m"]]))
    p <- P[, j]; r <- tab$r_grid
    mu <- sum(r * p); sdv <- sqrt(sum((r - mu)^2 * p))
    tibble(r = r, p = p, normal = diff(pnorm(c(r - 0.5, max(r) + 0.5), mu, sdv)),
           case = sprintf("tau = %.2f, expected margin to come = %+.1f", cs[["tau"]], cs[["m"]]))
  }) |> filter(abs(r) <= 35)
  ggplot(d, aes(r)) +
    geom_col(aes(y = 100 * p), fill = "#2b6cb0", width = 0.8) +
    geom_line(aes(y = 100 * normal), colour = "#c53030", linewidth = 0.7) +
    facet_wrap(~ case, scales = "free_y") +
    labs(title = "Margin still to come: empirical (bars) vs normal with the same mean and sd (red)",
         subtitle = "Regulation only; a regulation tie goes to overtime separately",
         x = "points of margin still to come (team's view)", y = "probability (%)") +
    theme_minimal(base_size = 11)
}

#' The transfer function itself: fair win probability at -110/-110 vs the line.
plot_transfer_curves <- function(tab, taus = c(1, 0.75, 0.5, 0.25, 0.1), sigma0 = 13.4) {
  lines <- seq(0.5, 24.5, by = 0.5)
  d <- map_dfr(taus, function(t) fair_moneyline(tab, -lines, tau = t) |> mutate(tau = t)) |>
    filter(!clamped)                                   # lines impossible at that point of a tied game
  ref <- tibble(spread = -lines, win_prob = pnorm(lines / (sigma0 + 0.045 * lines)))
  ggplot(d, aes(-spread, 100 * win_prob, colour = factor(tau))) +
    geom_vline(xintercept = .KEYS3, colour = "#c53030", alpha = 0.2, linetype = 2) +
    geom_line(data = ref, aes(-spread, 100 * win_prob), inherit.aes = FALSE, colour = "grey50", linetype = 2) +
    geom_line() + geom_point(aes(shape = thin), size = 1.1) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 1), labels = c("well supported", "thin data (tilted)"),
                       name = NULL) +
    scale_colour_viridis_d(end = 0.85, name = "tau (share of game left)") +
    labs(title = "Empirical transfer function: fair win probability at -110 / -110, score tied",
         subtitle = "Dashed grey: pregame normal. Steps at key numbers are the point. Open circles: few comparable games.",
         x = "favorite's line (lays L points)", y = "favorite win probability (%)") +
    theme_minimal(base_size = 11) + theme(legend.position = "top")
}

#' History, out of sample: empirical and book moneylines relative to the normal, and what happened.
plot_history_by_line <- function(bl) {
  d <- bind_rows(
    bl |> transmute(S, value = 100 * emp_minus_norm, lo = NA_real_, hi = NA_real_, series = "empirical model"),
    bl |> filter(n_book >= 30) |> transmute(S, value = 100 * book_minus_norm, lo = NA_real_, hi = NA_real_,
                                            series = "closing book moneyline"),
    bl |> filter(n >= 30) |> transmute(S, value = 100 * realized_minus_norm,
                                       lo = value - 196 * realized_se, hi = value + 196 * realized_se,
                                       series = "realized win rate"))
  ggplot(d, aes(S, value, colour = series)) +
    geom_vline(xintercept = .KEYS3, colour = "#c53030", alpha = 0.2, linetype = 2) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_linerange(aes(ymin = lo, ymax = hi), alpha = 0.4, na.rm = TRUE) +
    geom_point(size = 1.4) + geom_line(alpha = 0.5) +
    scale_colour_manual(values = c("empirical model" = "#2b6cb0", "closing book moneyline" = "#dd6b20",
                                   "realized win rate" = "grey30"), name = NULL) +
    labs(title = "Pregame, out of sample: favorite win probability minus the normal's, by closing line",
         subtitle = "Leave-one-season-out; bars = 95% CI on the realized rate",
         x = "closing line (favorite lays)", y = "difference from normal (points)") +
    theme_minimal(base_size = 11) + theme(legend.position = "top")
}

#' Kalshi: normal vs empirical single-line error by line and stage.
plot_transfer_compare <- function(te, max_L = 24.5, min_games = 5) {
  d <- te$table |> filter(L > 0, L <= max_L, n_games >= min_games)
  ggplot(d, aes(L, err, colour = method)) +
    geom_vline(xintercept = .KEYS3, colour = "#c53030", alpha = 0.25, linetype = 2) +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_linerange(aes(ymin = err - 1.96 * se, ymax = err + 1.96 * se),
                   position = position_dodge(width = 0.4), alpha = 0.6, na.rm = TRUE) +
    geom_point(position = position_dodge(width = 0.4)) +
    facet_wrap(~ stage, ncol = 1) +
    scale_colour_manual(values = c(normal = "#dd6b20", empirical = "#2b6cb0"), name = NULL) +
    labs(title = "Single-line moneyline error vs Kalshi winner market: normal vs empirical",
         subtitle = "Favorite's side, points of win probability; + = overprices the favorite; bars = 95% CI by game",
         x = "favorite's line L", y = "error (points)") +
    theme_minimal(base_size = 11) + theme(legend.position = "top")
}
