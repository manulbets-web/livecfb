# efficiency.R
# Which market is more efficient: the spread ladder or the moneyline (winner market)?
#   price_discovery()  when the two disagree, which one moves to close the gap
#                      (error-correction slopes, game-clustered SEs; a noise-robust
#                      version measures the gap a few minutes before the window)
#   lead_lag()         does one market's 1-minute change predict the other's next minute
#   accuracy_at_checkpoints()  which price better predicted the winner (log loss, Brier)
# Inputs: stage-2 snapshots (W_mkt = winner mid, W_ladder = spread-implied win prob).

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(tidyr) })

#' @param w_sp which spread-implied win probability to use: "W_local" (strikes
#'   either side of zero; nearly model-free) or "W_ladder" (full-ladder normal fit)
#' @param outcomes optional tibble(game_key, win) for the reference team; by
#'   default taken from the CFBD final margin, else the last winner-market price
eff_data <- function(snap, max_wba = 0.04, p_lim = c(0.02, 0.98), w_sp = "W_ladder", outcomes = NULL) {
  if (is.null(outcomes)) {
    outcomes <- snap |> arrange(game_key, ts) |> group_by(game_key) |>
      summarise(final = { x <- ref_margin_now[phase %in% "post" & clock_ok %in% TRUE]
                          if (length(x)) last(x) else NA_real_ },
                last_w = last(W_mkt[is.finite(W_mkt)]), .groups = "drop") |>
      mutate(win = if_else(is.finite(final), as.numeric(final > 0), as.numeric(last_w > 0.5))) |>
      select(game_key, win)
  }
  if (!w_sp %in% names(snap)) stop("column ", w_sp, " not in snapshots (rerun stage 1 with v0.8 for W_local)")
  # W_local needs only the two strikes either side of zero, so it doesn't need a
  # usable full-ladder fit; W_ladder does.
  need_fit <- w_sp == "W_ladder"
  if (!"clock_ok" %in% names(snap)) snap$clock_ok <- TRUE
  if (!"clock_src" %in% names(snap)) snap$clock_src <- "aligned"
  snap |>
    mutate(W_sp = .data[[w_sp]]) |>
    filter(!need_fit | ok %in% TRUE, clock_ok %in% TRUE,
           is.finite(W_mkt), is.finite(W_sp), W_ba <= max_wba,
           W_mkt > p_lim[1], W_mkt < p_lim[2],
           phase %in% c("pregame", "Q1", "Q2", "half", "Q3", "Q4")) |>
    transmute(game_key, ts, phase, tau, near_score = near_score %in% TRUE, clock_src,
              margin = if ("ref_margin_now" %in% names(snap)) ref_margin_now else NA_real_,
              W_ml = W_mkt, W_sp = pmin(pmax(W_sp, 0.005), 0.995)) |>
    left_join(outcomes, by = "game_key") |>
    arrange(game_key, ts)
}

#' Correlation that returns NA instead of failing on too few pairs or no variation.
.cor2 <- function(x, y, min_n = 3) {
  k <- is.finite(x) & is.finite(y)
  if (sum(k) < min_n) return(NA_real_)
  x <- x[k]; y <- y[k]
  if (sd(x) == 0 || sd(y) == 0) return(NA_real_)
  cor(x, y)
}

#' Run one analysis; on error, say which one failed and carry on.
.safe <- function(label, expr) {
  tryCatch(expr, error = function(e) {
    message(sprintf("  [%s] skipped: %s", label, conditionMessage(e))); NULL })
}

.clslope <- function(y, x, g) {
  ok <- is.finite(y) & is.finite(x); y <- y[ok]; x <- x[ok]; g <- g[ok]
  if (length(y) < 10 || length(unique(g)) < 2 || sd(x) == 0)
    return(c(slope = NA_real_, se = NA_real_, n = length(y), games = length(unique(g))))
  X <- cbind(1, x); XtX_inv <- solve(crossprod(X)); b <- XtX_inv %*% crossprod(X, y)
  u <- as.numeric(y - X %*% b)
  meat <- Reduce(`+`, lapply(split(seq_along(y), g), function(i) {
    s <- crossprod(X[i, , drop = FALSE], u[i]); s %*% t(s) }))
  G <- length(unique(g)); V <- XtX_inv %*% meat %*% XtX_inv * G / (G - 1)
  c(slope = b[2], se = sqrt(V[2, 2]), n = length(y), games = G)
}

#' Error correction. z = W_ml - W_sp (demeaned per game). ml_moves < 0 means the
#' moneyline closes the gap; sp_moves > 0 means the spread does. spread_share is
#' the spread's share of price discovery (Gonzalo-Granger weight): near 1 = the
#' spread leads, near 0 = the moneyline leads.
#' windows = "no score": drop windows in which the score changes. A score moves
#' both prices by far more than any gap, so a few windows that happen to follow a
#' gap with a big score otherwise dominate the slopes (late-game scores most of all).
price_discovery <- function(d, horizons = c(1, 5, 10), skips = c(0, 2), windows = c("all", "no score")) {
  if (!"margin" %in% names(d)) d$margin <- NA_real_
  tidyr::expand_grid(sk = skips, k = horizons, w = windows) |> pmap_dfr(function(sk, k, w) {
    e <- d |> group_by(game_key) |>
      mutate(z0 = (W_ml - W_sp) - mean(W_ml - W_sp),
             z = if (sk > 0) lag(z0, sk) else z0,
             f_ml = lead(W_ml, k) - W_ml, f_sp = lead(W_sp, k) - W_sp,
             calm = lead(margin, k) == margin & (sk == 0 | lag(margin, max(sk, 1)) == margin),
             contig = lead(ts, k) - ts == 60 * k & (sk == 0 | ts - lag(ts, max(sk, 1)) == 60 * sk)) |>
      ungroup() |> filter(contig %in% TRUE)
    if (w == "no score") e <- filter(e, calm %in% TRUE)
    a <- .clslope(e$f_ml, e$z, e$game_key); b <- .clslope(e$f_sp, e$z, e$game_key)
    tibble(gap_measured_min_before = sk, horizon_min = k, windows = w,
           ml_moves = a[["slope"]], ml_se = a[["se"]], sp_moves = b[["slope"]], sp_se = b[["se"]],
           spread_share = -a[["slope"]] / (b[["slope"]] - a[["slope"]]),
           minutes = a[["n"]], games = a[["games"]])
  })
}

#' Correlation of 1-minute changes: same minute, spread one minute after the
#' moneyline, moneyline one minute after the spread; by game segment.
lead_lag <- function(d, min_pairs_game = 20) {
  x <- d |> group_by(game_key) |>
    mutate(dml = W_ml - lag(W_ml), dsp = W_sp - lag(W_sp), c1 = ts - lag(ts) == 60,
           dsp_next = lead(dsp), c_next = lead(c1), dsp_prev = lag(dsp), c_prev = lag(c1),
           segment = case_when(phase == "pregame" ~ "pregame",
                               near_score ~ "in-game, around scores",
                               TRUE ~ "in-game, no score")) |>
    ungroup() |> filter(c1 %in% TRUE)
  by_seg <- x |> group_by(segment) |>
    summarise(minutes = n(),
              same_minute = .cor2(dml, dsp),
              spread_follows = .cor2(dml[c_next %in% TRUE], dsp_next[c_next %in% TRUE]),
              moneyline_follows = .cor2(dml[c_prev %in% TRUE], dsp_prev[c_prev %in% TRUE]),
              .groups = "drop")
  # per game: games with too few consecutive in-game minutes get NA (thin markets)
  per_game <- x |> filter(segment != "pregame") |> group_by(game_key) |>
    summarise(spread_follows = .cor2(dml[c_next %in% TRUE], dsp_next[c_next %in% TRUE], min_pairs_game),
              moneyline_follows = .cor2(dml[c_prev %in% TRUE], dsp_prev[c_prev %in% TRUE], min_pairs_game),
              .groups = "drop")
  list(by_segment = by_seg, per_game = per_game,
       games_spread_follows = sum(per_game$spread_follows > per_game$moneyline_follows, na.rm = TRUE),
       games = sum(is.finite(per_game$spread_follows - per_game$moneyline_follows)))
}

.ll <- function(p, y) { p <- pmin(pmax(p, 1e-4), 1 - 1e-4); -(y * log(p) + (1 - y) * log(1 - p)) }

#' One row per game per checkpoint: last pregame minute, then the first minute
#' at or below each share of regulation left.
checkpoint_rows <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  bind_rows(
    d |> filter(phase == "pregame") |> group_by(game_key) |> slice_max(ts, n = 1, with_ties = FALSE) |>
      ungroup() |> mutate(checkpoint = "pregame"),
    map_dfr(taus, function(t) d |> filter(phase %in% c("Q1", "Q2", "Q3", "Q4"), tau <= t) |>
              group_by(game_key) |> slice_min(ts, n = 1, with_ties = FALSE) |> ungroup() |>
              mutate(checkpoint = sprintf("%.0f%% of game left", 100 * t)))) |>
    filter(is.finite(win))
}

#' Log loss and Brier at fixed points of the game, one row per game per checkpoint.
#' diff = moneyline log loss minus spread log loss (> 0: spread was more accurate).
accuracy_at_checkpoints <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  checkpoint_rows(d, taus) |>
    mutate(l_ml = .ll(W_ml, win), l_sp = .ll(W_sp, win)) |>
    group_by(checkpoint) |>
    summarise(games = n(), logloss_moneyline = mean(l_ml), logloss_spread = mean(l_sp),
              diff = mean(l_ml - l_sp), diff_se = sd(l_ml - l_sp) / sqrt(n()),
              brier_moneyline = mean((W_ml - win)^2), brier_spread = mean((W_sp - win)^2),
              .groups = "drop")
}

#' Pooled accuracy: each game's average log-loss difference over its in-game
#' checkpoints (and over all checkpoints incl. pregame), tested across games.
#' mde_80 = smallest true difference this sample detects 80% of the time (5% two-sided).
accuracy_pooled <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  cp <- checkpoint_rows(d, taus) |> mutate(dl = .ll(W_ml, win) - .ll(W_sp, win))
  one <- function(x, label) {
    g <- x |> group_by(game_key) |> summarise(dl = mean(dl), .groups = "drop")
    se <- sd(g$dl) / sqrt(nrow(g))
    tibble(scope = label, games = nrow(g), diff = mean(g$dl), diff_se = se,
           z = mean(g$dl) / se, mde_80 = 2.8 * se)
  }
  bind_rows(one(cp, "all checkpoints"), one(filter(cp, checkpoint != "pregame"), "in-game checkpoints"),
            one(filter(cp, checkpoint == "pregame"), "pregame"))
}

.logit_cl <- function(y, X, g) {
  na_out <- tibble(term = colnames(X), estimate = NA_real_, se = NA_real_)
  if (length(y) < 20 || length(unique(g)) < 5 || length(unique(y)) < 2) return(na_out)
  tryCatch(.logit_cl_fit(y, X, g), error = function(e) na_out)
}

.logit_cl_fit <- function(y, X, g) {
  fit <- suppressWarnings(glm.fit(X, y, family = binomial()))
  b <- fit$coefficients; p <- fit$fitted.values
  bread <- solve(crossprod(X * sqrt(p * (1 - p))))
  sc <- X * (y - p)
  meat <- Reduce(`+`, lapply(split(seq_along(y), g), function(i) {
    s <- colSums(sc[i, , drop = FALSE]); s %o% s }))
  G <- length(unique(g)); V <- bread %*% meat %*% bread * G / (G - 1)
  tibble(term = colnames(X), estimate = unname(b), se = sqrt(diag(V)))
}

#' Encompassing test: logit P(win) = a + b_ml * logit(W_ml) + b_sp * logit(W_sp).
#' If one market is efficient and the other adds nothing, its coefficient is ~1
#' and the other's ~0. Game-clustered SEs.
encompassing <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  cp <- checkpoint_rows(d, taus)
  fit <- function(x, label) {
    X <- cbind(intercept = 1, moneyline = qlogis(x$W_ml), spread = qlogis(x$W_sp))
    .logit_cl(x$win, X, x$game_key) |> mutate(scope = label, rows = nrow(x), games = n_distinct(x$game_key))
  }
  bind_rows(fit(cp, "all checkpoints"), fit(filter(cp, checkpoint != "pregame"), "in-game"),
            fit(filter(cp, checkpoint == "pregame"), "pregame"))
}

#' Calibration of each market alone: logit P(win) = a + b * logit(W). Well
#' calibrated: a = 0, b = 1. b < 1 means prices are too extreme.
calibration_fit <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  cp <- checkpoint_rows(d, taus)
  bind_rows(
    .logit_cl(cp$win, cbind(intercept = 1, slope = qlogis(cp$W_ml)), cp$game_key) |> mutate(market = "moneyline"),
    .logit_cl(cp$win, cbind(intercept = 1, slope = qlogis(cp$W_sp)), cp$game_key) |> mutate(market = "spread"))
}

#' Does the leader depend on relative liquidity? Per game: (spread follows) -
#' (moneyline follows), against log(ladder volume / winner volume).
leader_vs_liquidity <- function(ll, vol) {
  x <- ll$per_game |> inner_join(vol, by = "game_key") |>
    mutate(lead_ml = spread_follows - moneyline_follows,
           log_ratio = log(pmax(spread_volume, 1) / pmax(winner_volume, 1))) |>
    filter(is.finite(lead_ml), is.finite(log_ratio))
  if (nrow(x) < 10) return(list(data = x, fit = NULL, terciles = NULL))
  f <- summary(lm(lead_ml ~ log_ratio, data = x))$coefficients
  terc <- x |> mutate(tercile = ntile(log_ratio, 3)) |> group_by(tercile) |>
    summarise(games = n(), median_volume_ratio = exp(median(log_ratio)),
              mean_lead_ml = mean(lead_ml), share_ml_leads = mean(lead_ml > 0), .groups = "drop")
  list(data = x, fit = f, terciles = terc)
}

run_efficiency <- function(out_dir = "out", max_wba = 0.04) {
  snap <- readr::read_csv(file.path(out_dir, "stage2_snapshots.csv"), show_col_types = FALSE)
  d <- eff_data(snap, max_wba = max_wba)
  pd <- price_discovery(d); ll <- lead_lag(d); acc <- accuracy_at_checkpoints(d)
  readr::write_csv(pd, file.path(out_dir, "efficiency_price_discovery.csv"))
  readr::write_csv(ll$by_segment, file.path(out_dir, "efficiency_lead_lag.csv"))
  readr::write_csv(acc, file.path(out_dir, "efficiency_accuracy.csv"))
  r3 <- function(x) mutate(x, across(where(is.double), ~ round(.x, 3)))
  cat(sprintf("\n== Efficiency: spread ladder vs moneyline (%d games, %d minutes) ==\n",
              n_distinct(d$game_key), nrow(d)))
  cat("\nPrice discovery (ml_moves < 0: moneyline closes the gap; sp_moves > 0: spread does)\n")
  print(r3(pd))
  cat("\nLead-lag of 1-minute changes\n"); print(r3(ll$by_segment))
  cat(sprintf("In-game, the spread follows the moneyline more than the reverse in %d of %d games\n",
              ll$games_spread_follows, ll$games))
  cat("\nAccuracy vs outcome (diff > 0: spread more accurate)\n"); print(r3(acc))
  invisible(list(data = d, price_discovery = pd, lead_lag = ll, accuracy = acc))
}


# ---------------------------------------------------------------------------
# Full-sample run
# ---------------------------------------------------------------------------

#' The headline numbers on subsamples of games, to see whether the answer depends
#' on which games are in. `samples` is a named list of game_key vectors.
efficiency_by_sample <- function(d, ll, samples, min_games = 10) {
  map_dfr(names(samples), function(nm) {
    ds <- filter(d, game_key %in% samples[[nm]])
    if (n_distinct(ds$game_key) < min_games) return(NULL)
    pd <- .safe(paste("price discovery,", nm), price_discovery(ds, horizons = 5, skips = 2, windows = "no score"))
    pg <- filter(ll$per_game, game_key %in% samples[[nm]],
                 is.finite(spread_follows), is.finite(moneyline_follows))
    ap <- .safe(paste("pooled accuracy,", nm), accuracy_pooled(ds))
    get_ap <- function(scope_) {
      r <- if (is.null(ap)) NULL else filter(ap, scope == scope_)
      if (is.null(r) || !nrow(r)) c(NA_real_, NA_real_) else c(r$diff, r$diff_se)
    }
    ig <- get_ap("in-game checkpoints"); pg0 <- get_ap("pregame")
    tibble(sample = nm, games = n_distinct(ds$game_key), minutes = nrow(ds),
           spread_share = pd$spread_share %||% NA_real_,
           lead_lag_games = nrow(pg),
           share_games_ml_leads = if (nrow(pg)) mean(pg$spread_follows > pg$moneyline_follows) else NA_real_,
           ingame_logloss_diff = ig[1], ingame_se = ig[2],
           pregame_logloss_diff = pg0[1], pregame_se = pg0[2])
  })
}

run_efficiency_universe <- function(snap, outcomes, vol, out_dir, max_wba = 0.04, game_info = NULL) {
  r3 <- function(x) mutate(x, across(where(is.double), ~ round(.x, 3)))
  res <- map(c(local = "W_local", fit = "W_ladder"), function(w) {
    d <- eff_data(snap, max_wba = max_wba, w_sp = w, outcomes = outcomes)
    ll <- .safe("lead-lag", lead_lag(d))
    list(data = d,
         price_discovery = .safe("price discovery", price_discovery(d)),
         lead_lag = ll,
         accuracy = .safe("accuracy", accuracy_at_checkpoints(d)),
         pooled = .safe("pooled accuracy", accuracy_pooled(d)),
         encompassing = .safe("encompassing", encompassing(d)),
         calibration = .safe("calibration", calibration_fit(d)),
         liquidity = if (is.null(ll)) NULL else .safe("liquidity", leader_vs_liquidity(ll, vol)),
         by_sample = if (is.null(ll)) NULL else .safe("by sample",
                       efficiency_by_sample(d, ll, .samples(d, vol, game_info))))
  })
  wr <- function(x, stem, nm) if (!is.null(x) && nrow(x)) readr::write_csv(x, file.path(out_dir, sprintf("%s_%s.csv", stem, nm)))
  for (nm in names(res)) {
    r <- res[[nm]]
    wr(r$price_discovery, "efficiency_price_discovery", nm)
    wr(r$lead_lag$by_segment, "efficiency_lead_lag", nm)
    wr(r$lead_lag$per_game, "efficiency_lead_lag_per_game", nm)
    wr(r$accuracy, "efficiency_accuracy", nm)
    wr(r$pooled, "efficiency_accuracy_pooled", nm)
    wr(r$encompassing, "efficiency_encompassing", nm)
    wr(r$calibration, "efficiency_calibration", nm)
    wr(r$liquidity$terciles, "efficiency_liquidity", nm)
    wr(r$by_sample, "efficiency_by_sample", nm)
  }
  pdf(file.path(out_dir, "efficiency_diagnostics.pdf"), width = 10, height = 7)
  if (all(map_lgl(res, ~ !is.null(.x$accuracy)))) print(plot_accuracy_diff(res))
  .safe("calibration plot", print(plot_calibration(res$local$data)))
  if (!is.null(res$local$liquidity$fit)) print(plot_leader_liquidity(res$local$liquidity$data))
  invisible(dev.off())

  L <- res$local
  ow <- options(width = max(getOption("width"), 150)); on.exit(options(ow), add = TRUE)
  pr <- function(title, x) if (!is.null(x)) { cat(title); print(as.data.frame(r3(x)), row.names = FALSE) }
  cat(sprintf("\n== Efficiency, full sample: %d games, %d game-minutes ==\n",
              n_distinct(L$data$game_key), nrow(L$data)))
  if ("clock_src" %in% names(L$data)) {
    cs <- L$data |> distinct(game_key, clock_src) |> count(clock_src)
    cat(paste0("  clock: ", paste(sprintf("%s %d", cs$clock_src, cs$n), collapse = ", "), " games\n"))
  }
  cat("Spread-implied price: strikes either side of zero (W_local). Same tables with the\n")
  cat("full-ladder normal fit are in the *_fit.csv files.\n")
  pr("\nPrice discovery (ml_moves < 0: moneyline closes the gap; sp_moves > 0: spread does)\n", L$price_discovery)
  pr("\nLead-lag of 1-minute changes\n", L$lead_lag$by_segment)
  if (!is.null(L$lead_lag))
    cat(sprintf("In-game, the spread follows the moneyline more than the reverse in %d of %d games\n",
                L$lead_lag$games_spread_follows, L$lead_lag$games))
  pr("\nLeader by relative liquidity (ladder volume / winner volume terciles)\n", L$liquidity$terciles)
  pr("\nAccuracy vs outcome by checkpoint (diff > 0: spread more accurate)\n", L$accuracy)
  pr("\nPooled accuracy (per-game average; mde_80 = smallest difference this sample detects)\n", L$pooled)
  pr("\nEncompassing: logit P(win) on both markets' logits (one market efficient => its b ~ 1, other ~ 0)\n",
     if (!is.null(L$encompassing)) filter(L$encompassing, term != "intercept"))
  pr("\nCalibration of each market alone (well calibrated: intercept 0, slope 1)\n", L$calibration)
  pr(paste0("\nBy subsample (spread_share: spread's share of price discovery, gap 2 min before, 5-min horizon,\n",
            "windows without a score;\n",
            "share_games_ml_leads: share of games where the spread follows the moneyline;\n",
            "logloss diff > 0: spread more accurate)\n"), L$by_sample)
  invisible(res)
}

#' Subsamples for efficiency_by_sample(): clock source, season, division, and
#' ladder liquidity (absolute, and relative to the winner market).
.samples <- function(d, vol, game_info = NULL) {
  gk <- unique(d$game_key)
  s <- list(`all games` = gk)
  gi <- tibble(game_key = gk)
  if (!is.null(game_info)) gi <- left_join(gi, game_info, by = "game_key")
  add <- function(label, keys) if (length(keys)) s[[label]] <<- keys
  if ("clock_src" %in% names(gi)) {
    add("clock aligned to the market", gi$game_key[gi$clock_src %in% "aligned"])
    add("clock from wallclock only", gi$game_key[gi$clock_src %in% "fallback"])
  }
  if ("season" %in% names(gi)) for (y in sort(unique(na.omit(gi$season))))
    add(sprintf("%d season", y), gi$game_key[gi$season %in% y])
  if ("division" %in% names(gi)) for (v in sort(unique(na.omit(gi$division))))
    add(v, gi$game_key[gi$division %in% v])
  v <- vol |> filter(game_key %in% gk) |>
    mutate(t_abs = ntile(spread_volume, 3),
           t_rel = ntile(log(pmax(spread_volume, 1) / pmax(winner_volume, 1)), 3))
  add("ladder volume: top third", v$game_key[v$t_abs %in% 3])
  add("ladder volume: bottom third", v$game_key[v$t_abs %in% 1])
  add("ladder/winner volume: top third", v$game_key[v$t_rel %in% 3])
  add("ladder/winner volume: bottom third", v$game_key[v$t_rel %in% 1])
  s
}

plot_accuracy_diff <- function(res) {
  d <- imap_dfr(res, function(r, nm) r$accuracy |>
                  mutate(spread_price = if (nm == "local") "strikes either side of zero" else "full-ladder normal fit"))
  ord <- c("pregame", "75% of game left", "50% of game left", "25% of game left", "10% of game left")
  d$checkpoint <- factor(d$checkpoint, levels = ord)
  ggplot2::ggplot(d, ggplot2::aes(checkpoint, diff, colour = spread_price)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = diff - 1.96 * diff_se, ymax = diff + 1.96 * diff_se),
                             position = ggplot2::position_dodge(width = 0.4)) +
    ggplot2::labs(title = "Which market predicted the winner better?",
                  subtitle = "Moneyline log loss minus spread-implied log loss; above 0 = spread more accurate; 95% CI",
                  x = NULL, y = "log-loss difference", colour = "spread-implied price") +
    ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(legend.position = "top")
}

plot_calibration <- function(d, taus = c(0.75, 0.5, 0.25, 0.1)) {
  cp <- checkpoint_rows(d, taus)
  b <- bind_rows(cp |> transmute(W = W_ml, win, market = "moneyline"),
                 cp |> transmute(W = W_sp, win, market = "spread-implied")) |>
    mutate(bin = cut(W, seq(0, 1, 0.1), include.lowest = TRUE)) |>
    group_by(market, bin) |>
    summarise(W = mean(W), rate = mean(win), n = n(), se = sqrt(rate * (1 - rate) / n), .groups = "drop") |>
    filter(n >= 15) |>
    mutate(W = W + if_else(market == "moneyline", -0.006, 0.006))   # side by side
  ggplot2::ggplot(b, ggplot2::aes(W, rate, colour = market)) +
    ggplot2::geom_abline(colour = "grey50", linetype = 2) +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = rate - 1.96 * se, ymax = rate + 1.96 * se)) +
    ggplot2::coord_equal(xlim = c(0, 1), ylim = c(0, 1)) +
    ggplot2::labs(title = "Calibration at checkpoints (pregame and in-game pooled)",
                  x = "market win probability", y = "realized win rate", colour = NULL) +
    ggplot2::theme_minimal(base_size = 11) + ggplot2::theme(legend.position = "top")
}

plot_leader_liquidity <- function(x) {
  ggplot2::ggplot(x, ggplot2::aes(log_ratio, lead_ml)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey50") +
    ggplot2::geom_point(alpha = 0.4, colour = "#2b6cb0") +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, colour = "#c53030") +
    ggplot2::labs(title = "Does the leader depend on where the volume is?",
                  subtitle = "Above 0: the moneyline leads (spread follows it). Each point is one game.",
                  x = "log(spread-ladder volume / winner-market volume)", y = "moneyline lead (correlation gap)") +
    ggplot2::theme_minimal(base_size = 11)
}
