# leadership.R
# Which Kalshi market moves first in-game: the winner market (moneyline) or the
# spread ladder? Five tests built only on timing, on the clocked minute
# snapshots (no API calls). "Spread" is the win probability the ladder implies:
# W_local (strikes either side of zero; primary) or W_ladder (normal fit).
#
#   cross_lag       correlation of the moneyline's 1-minute change with the
#                   spread's change k minutes later (k > 0: spread follows) or
#                   earlier (k < 0: moneyline follows), k = -5..5. Correlations,
#                   not slopes, so quote noise in either market hurts both
#                   directions equally.
#   solo_moves      one market moves >= 3c in a minute while the other has not
#                   moved. Does the other follow over the next 10 minutes, and
#                   does the mover keep its move? A leader's solo moves are
#                   followed; a follower's solo moves are not (they are noise, or
#                   catch-up to something the leader did earlier).
#   score_reaction  around each score: the share of each market's eventual
#                   repricing (5 min before -> 5 min after) that is done by each
#                   minute. Both markets share one clock, so clock error shifts
#                   both curves equally and the gap between them is clean.
#   granger         per game: do the other market's last 3 changes predict this
#                   market's next change? (F-test, no own lags. Conditioning on own
#                   lags, as a textbook Granger test does, is not safe here: quote
#                   noise makes each market's own last change partly reverse, and
#                   the cleaner market's past then "predicts" the noisier one even
#                   when neither leads. In simulation that gave 18-23% false
#                   positives; this version gives the nominal 5%.)
#   by_sample       the headline numbers by quarter, season, division, liquidity.
#
# Limit: minute candles. Most in-game co-movement is inside the same minute
# (correlation 0.73-0.82), and these tests cannot say who is first within a minute.

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(tidyr) })

INGAME <- c("Q1", "Q2", "half", "Q3", "Q4")

#' Value of `col` k minutes later (k < 0: earlier) in the same game; NA if that
#' minute is missing.
.atk <- function(d, col, k) {
  key <- attr(d, "key")
  d[[col]][match(key + 60 * k, key)]
}
.lead_prep <- function(d) {
  d <- d |> arrange(game_key, ts)
  if (!"margin" %in% names(d)) d$margin <- NA_real_
  attr(d, "key") <- as.numeric(as.integer(factor(d$game_key))) * 1e11 + d$ts
  d$dml <- d$W_ml - .atk(d, "W_ml", -1)
  d$dsp <- d$W_sp - .atk(d, "W_sp", -1)
  d$ingame <- d$phase %in% INGAME
  d
}

#' Ratio of sums with a game-clustered standard error.
.cratio <- function(num, den, g) {
  ok <- is.finite(num) & is.finite(den); num <- num[ok]; den <- den[ok]; g <- g[ok]
  G <- length(unique(g))
  if (length(num) < 5 || G < 2 || sum(den) == 0) return(c(r = NA_real_, se = NA_real_, n = length(num), games = G))
  r <- sum(num) / sum(den)
  e <- tapply(num - r * den, g, sum)
  c(r = r, se = sqrt(sum(e^2) * G / (G - 1)) / abs(sum(den)), n = length(num), games = G)
}

# ---------------------------------------------------------------------------

#' Cross-correlation of 1-minute changes at lags -max_lag..max_lag.
cross_lag <- function(p, max_lag = 5, rows = p$ingame) {
  z <- function(x, use) (x - mean(x[use], na.rm = TRUE)) / sd(x[use], na.rm = TRUE)
  use0 <- rows & is.finite(p$dml) & is.finite(p$dsp)
  if (sum(use0) < 50) return(NULL)
  zml <- z(p$dml, use0); p$zsp <- z(p$dsp, use0)
  map_dfr(-max_lag:max_lag, function(k) {
    y <- .atk(p, "zsp", k); use <- rows & is.finite(zml) & is.finite(y)
    s <- .clslope(y[use], zml[use], p$game_key[use])
    tibble(lag_min = k, corr = s[["slope"]], se = s[["se"]], minutes = s[["n"]], games = s[["games"]],
           meaning = if (k > 0) "spread follows" else if (k < 0) "moneyline follows" else "same minute")
  })
}

#' Sum of the lagged correlations each way.
cross_lag_summary <- function(cl) {
  if (is.null(cl)) return(NULL)
  tibble(same_minute = cl$corr[cl$lag_min == 0],
         spread_follows_1 = cl$corr[cl$lag_min == 1], moneyline_follows_1 = cl$corr[cl$lag_min == -1],
         spread_follows_1to5 = sum(cl$corr[cl$lag_min > 0]), moneyline_follows_1to5 = sum(cl$corr[cl$lag_min < 0]),
         se_1to5 = sqrt(sum(cl$se[cl$lag_min > 0]^2)))
}

#' Solo moves. mover = "moneyline": the moneyline moved >= thr in minute t and
#' the spread moved less than `frac` of that (same direction) over minutes t-1..t.
#' own_kept(h): share of the move the mover still holds h minutes later.
#' other_followed(h): share of it the other market has made by then.
solo_moves <- function(p, thr = 0.03, frac = 1 / 3, hmax = 10, rows = p$ingame) {
  one <- function(own, oth, label, no_score) {
    m <- p[[own]] - .atk(p, own, -1)
    o2 <- p[[oth]] - .atk(p, oth, -2)
    s <- sign(m)
    ev <- rows & is.finite(m) & is.finite(o2) & abs(m) >= thr & s * o2 < frac * abs(m)
    base_own <- .atk(p, own, -1); base_oth <- .atk(p, oth, -2); m0 <- .atk(p, "margin", -2)
    map_dfr(0:hmax, function(h) {
      use <- ev
      if (no_score) use <- use & (.atk(p, "margin", h) == m0) %in% TRUE
      a <- .cratio((s * (.atk(p, own, h) - base_own))[use], abs(m)[use], p$game_key[use])
      b <- .cratio((s * (.atk(p, oth, h) - base_oth))[use], abs(m)[use], p$game_key[use])
      tibble(mover = label, windows = if (no_score) "no score" else "all", minutes_after = h,
             own_kept = a[["r"]], own_se = a[["se"]], other_followed = b[["r"]], other_se = b[["se"]],
             events = b[["n"]], games = b[["games"]])
    })
  }
  bind_rows(one("W_ml", "W_sp", "moneyline", FALSE), one("W_sp", "W_ml", "spread", FALSE),
            one("W_ml", "W_sp", "moneyline", TRUE),  one("W_sp", "W_ml", "spread", TRUE))
}

#' Repricing around scores. A score is a minute where the reference team's margin
#' changes, with no other score from `w` minutes before to `w` after.
score_reaction <- function(p, w = 5, min_move = 0.02, rows = p$ingame) {
  m1 <- .atk(p, "margin", -1); dm <- p$margin - m1
  ev <- rows & is.finite(dm) & dm != 0
  for (k in 1:w) ev <- ev & (.atk(p, "margin", k) == p$margin) %in% TRUE & (.atk(p, "margin", -k) == m1) %in% TRUE
  s <- sign(dm)
  tot <- function(col) s * (.atk(p, col, w) - .atk(p, col, -w))
  tm <- tot("W_ml"); tsp <- tot("W_sp")
  ev <- ev & is.finite(tm) & is.finite(tsp) & tm >= min_move & tsp >= min_move   # both repriced the right way
  if (sum(ev) < 5) return(NULL)
  map_dfr(-w:w, function(k) {
    a <- .cratio((s * (.atk(p, "W_ml", k) - .atk(p, "W_ml", -w)))[ev], tm[ev], p$game_key[ev])
    b <- .cratio((s * (.atk(p, "W_sp", k) - .atk(p, "W_sp", -w)))[ev], tsp[ev], p$game_key[ev])
    # paired difference: how far ahead the moneyline is, as a share of the repricing
    ok <- ev & is.finite(.atk(p, "W_ml", k)) & is.finite(.atk(p, "W_sp", k))
    dd <- (s * (.atk(p, "W_ml", k) - .atk(p, "W_ml", -w)) / tm - s * (.atk(p, "W_sp", k) - .atk(p, "W_sp", -w)) / tsp)[ok]
    gm <- tapply(dd, p$game_key[ok], mean)
    tibble(minute = k, moneyline_done = a[["r"]], ml_se = a[["se"]], spread_done = b[["r"]], sp_se = b[["se"]],
           ml_ahead_median = median(dd), ml_ahead_mean_by_game = mean(gm), ahead_se = sd(gm) / sqrt(length(gm)),
           scores = a[["n"]], games = a[["games"]])
  })
}

#' Per-game lag tests with `L` lags (see the header for why no own lags).
granger_games <- function(p, L = 3, min_n = 80, rows = p$ingame) {
  lagm <- function(col) sapply(1:L, function(k) .atk(p, col, -k))
  A <- lagm("dml"); B <- lagm("dsp")
  ok <- rows & is.finite(p$dml) & is.finite(p$dsp) & rowSums(!is.finite(A)) == 0 & rowSums(!is.finite(B)) == 0
  ftest <- function(y, Xf) {
    r0 <- sum((y - mean(y))^2); r1 <- sum(lm.fit(cbind(1, Xf), y)$residuals^2)
    df2 <- length(y) - 1 - ncol(Xf)
    if (df2 < 10 || r1 <= 0) return(NA_real_)
    pf(((r0 - r1) / ncol(Xf)) / (r1 / df2), ncol(Xf), df2, lower.tail = FALSE)
  }
  map_dfr(split(which(ok), p$game_key[ok]), function(i) {
    if (length(i) < min_n || sd(p$dml[i]) == 0 || sd(p$dsp[i]) == 0) return(NULL)
    tibble(game_key = p$game_key[i[1]], n = length(i),
           p_ml_to_sp = ftest(p$dsp[i], A[i, , drop = FALSE]),
           p_sp_to_ml = ftest(p$dml[i], B[i, , drop = FALSE]))
  })
}
granger_summary <- function(g, alpha = 0.05) {
  g <- filter(g, is.finite(p_ml_to_sp), is.finite(p_sp_to_ml))
  if (!nrow(g)) return(NULL)
  a <- g$p_ml_to_sp < alpha; b <- g$p_sp_to_ml < alpha
  tibble(games = nrow(g), moneyline_predicts_spread = mean(a), spread_predicts_moneyline = mean(b),
         only_moneyline_leads = mean(a & !b), only_spread_leads = mean(b & !a), both = mean(a & b),
         neither = mean(!a & !b), expected_by_chance = alpha)
}

#' Headline numbers on subsets of games and by quarter.
leadership_by_sample <- function(p, samples, min_games = 10) {
  one <- function(label, rows) {
    if (n_distinct(p$game_key[rows]) < min_games) return(NULL)
    cl <- .safe(paste("cross-lag,", label), cross_lag(p, 5, rows)); if (is.null(cl)) return(NULL)
    cs <- cross_lag_summary(cl)
    sm <- .safe(paste("solo moves,", label), solo_moves(p, rows = rows, hmax = 5))
    f5 <- function(mv) { x <- if (is.null(sm)) NULL else filter(sm, mover == mv, windows == "all", minutes_after == 5)
      if (is.null(x) || !nrow(x)) c(NA_real_, NA_real_) else c(x$other_followed, x$events) }
    a <- f5("moneyline"); b <- f5("spread")
    tibble(sample = label, games = n_distinct(p$game_key[rows]), minutes = sum(rows),
           spread_follows_1to5 = cs$spread_follows_1to5, moneyline_follows_1to5 = cs$moneyline_follows_1to5,
           se = cs$se_1to5,
           spread_follows_ml_solo_5m = a[1], ml_solo_events = a[2],
           ml_follows_spread_solo_5m = b[1], spread_solo_events = b[2])
  }
  bind_rows(
    map_dfr(names(samples), function(nm) one(nm, p$ingame & p$game_key %in% samples[[nm]])),
    map_dfr(c("Q1", "Q2", "Q3", "Q4"), function(q) one(q, p$phase %in% q)),
    one("pregame (last 3 hours)", p$phase %in% "pregame"))
}

# ---------------------------------------------------------------------------

leadership <- function(d, vol = NULL, game_info = NULL) {
  p <- .lead_prep(d)
  cl <- .safe("cross-lag", cross_lag(p))
  gr <- .safe("granger", granger_games(p))
  list(cross_lag = cl, cross_lag_summary = cross_lag_summary(cl),
       cross_lag_pregame = .safe("cross-lag pregame", cross_lag(p, rows = p$phase %in% "pregame")),
       solo = .safe("solo moves", solo_moves(p)),
       score = .safe("score reaction", score_reaction(p)),
       granger_games = gr, granger = if (is.null(gr)) NULL else granger_summary(gr),
       by_sample = .safe("by sample", leadership_by_sample(p, if (is.null(vol)) list(`all games` = unique(p$game_key))
                                                              else .samples(d, vol, game_info))),
       games = n_distinct(p$game_key[p$ingame]), minutes = sum(p$ingame))
}

plot_leadership <- function(L, file) {
  png(file, width = 2100, height = 720, res = 150); on.exit(dev.off())
  par(mfrow = c(1, 3), mar = c(4.5, 4.5, 4, 1), cex.main = 1)
  blue <- "#1f4e9c"; red <- "#c0392b"
  if (!is.null(L$cross_lag)) {
    cl <- filter(L$cross_lag, lag_min != 0)
    bp <- barplot(cl$corr, names.arg = cl$lag_min, col = ifelse(cl$lag_min > 0, blue, red), border = NA,
                  ylim = range(c(0, cl$corr - 2 * cl$se, cl$corr + 2 * cl$se)),
                  xlab = "minutes after the moneyline's move", ylab = "correlation with the spread's move",
                  main = "1. Whose move predicts the other's?")
    arrows(bp, cl$corr - 2 * cl$se, bp, cl$corr + 2 * cl$se, angle = 90, code = 3, length = 0.03)
    legend("topleft", bty = "n", fill = c(blue, red), border = NA,
           legend = c("spread moves after the moneyline", "moneyline moves after the spread"))
  } else plot.new()
  if (!is.null(L$solo)) {
    s <- filter(L$solo, windows == "all"); a <- filter(s, mover == "moneyline"); b <- filter(s, mover == "spread")
    plot(a$minutes_after, a$other_followed, type = "b", pch = 19, col = blue, ylim = range(c(0, 1, s$other_followed), na.rm = TRUE),
         xlab = "minutes after the solo move", ylab = "share of the move the other market has made",
         main = "2. One market moves 3c+ alone.\nDoes the other follow?")
    lines(b$minutes_after, b$other_followed, type = "b", pch = 19, col = red); abline(h = c(0, 1), lty = 3)
    legend("right", bty = "n", col = c(blue, red), pch = 19, lty = 1,
           legend = c(sprintf("moneyline moved first (%d moves)", max(a$events)), sprintf("spread moved first (%d moves)", max(b$events))))
  } else plot.new()
  if (!is.null(L$score)) {
    s <- L$score
    plot(s$minute, s$moneyline_done, type = "b", pch = 19, col = blue, ylim = range(c(0, 1, s$moneyline_done, s$spread_done)),
         xlab = "minutes from the score (play-by-play clock)", ylab = "share of the repricing done",
         main = sprintf("3. Repricing around %d scores", max(s$scores)))
    lines(s$minute, s$spread_done, type = "b", pch = 19, col = red); abline(h = c(0, 1), lty = 3); abline(v = 0, lty = 3)
    legend("right", bty = "n", col = c(blue, red), pch = 19, lty = 1, legend = c("moneyline", "spread"))
  } else plot.new()
}

#' Small three-panel bar chart for sharing: moneyline first vs spread first.
#' Reads the leadership_*_local.csv files in `dir`.
plot_leadership_small <- function(dir, file = file.path(dir, "leadership_small.png")) {
  cl <- read_csv(file.path(dir, "leadership_cross_lag_local.csv"), show_col_types = FALSE)
  sc <- read_csv(file.path(dir, "leadership_score_reaction_local.csv"), show_col_types = FALSE) |> filter(minute == 0)
  gr <- read_csv(file.path(dir, "leadership_granger_local.csv"), show_col_types = FALSE)
  blue <- "#1f4e9c"; red <- "#c0392b"
  png(file, width = 1500, height = 640, res = 170); on.exit(dev.off())
  par(mfrow = c(1, 3), mar = c(3, 4.2, 4.2, 0.8), oma = c(2.2, 0, 2.6, 0), cex.main = 0.95, font.main = 1, mgp = c(2.6, 0.7, 0))
  bars <- function(v, se, main, ylab, fmt, ymax) {
    bp <- barplot(v, col = c(blue, red), border = NA, ylim = c(0, ymax), names.arg = c("moneyline\nfirst", "spread\nfirst"),
                  main = main, ylab = ylab, las = 1, cex.names = 0.95)
    if (!is.null(se)) arrows(bp, v - 2 * se, bp, v + 2 * se, angle = 90, code = 3, length = 0.04, col = "grey25")
    text(bp, v + if (is.null(se)) 0 else 2 * se, sprintf(fmt, v), pos = 3, cex = 1.05, xpd = NA)
  }
  a <- cl[cl$lag_min == 1, ]; b <- cl[cl$lag_min == -1, ]
  bars(c(a$corr, b$corr), c(a$se, b$se), "Its move predicts the other's\nmove a minute later", "correlation", "%.3f",
       1.35 * max(a$corr + 2 * a$se, b$corr + 2 * b$se))
  bars(100 * c(sc$moneyline_done, sc$spread_done), 100 * c(sc$ml_se, sc$sp_se),
       sprintf("Repricing done in the minute\nof a score (%s scores)", format(sc$scores, big.mark = ",")), "% of its repricing", "%.0f%%", 100)
  bars(100 * c(gr$moneyline_predicts_spread, gr$spread_predicts_moneyline), NULL,
       sprintf("Games where its past moves\npredict the other's (%d games)", gr$games), "% of games", "%.0f%%",
       135 * max(gr$moneyline_predicts_spread, gr$spread_predicts_moneyline))
  mtext(sprintf("Kalshi live college football: the moneyline leads the spread ladder (%s games)",
                format(max(cl$games), big.mark = ",")), outer = TRUE, font = 2, cex = 0.95, line = 0.8)
  mtext("In-game 1-minute prices, 2025-26 seasons. Bars: 95% intervals. Lead is small: same-minute correlation is far larger.",
        outer = TRUE, side = 1, cex = 0.62, col = "grey30", line = 0.8)
  invisible(file)
}

leadership_print <- function(L, label) {
  ow <- options(width = max(getOption("width"), 150)); on.exit(options(ow), add = TRUE)
  r3 <- function(x) mutate(x, across(where(is.double), ~ signif(.x, 3)))
  pr <- function(title, x) if (!is.null(x) && nrow(x)) { cat(title); print(as.data.frame(r3(x)), row.names = FALSE) }
  cat(sprintf("\n== Which market moves first? %s: %d games, %d in-game minutes ==\n", label, L$games, L$minutes))
  pr("\n1. Correlation of the moneyline's 1-minute change with the spread's change k minutes later (k < 0: earlier)\n", L$cross_lag)
  pr("   Summed over lags 1-5:\n", L$cross_lag_summary)
  pr("\n2. Solo moves of 3c+ (own_kept: share the mover still holds; other_followed: share the other market has made)\n",
     if (!is.null(L$solo)) filter(L$solo, minutes_after %in% c(0, 1, 2, 5, 10)))
  pr("\n3. Repricing around scores: share of each market's 10-minute repricing done by each minute\n   (ml_ahead: moneyline's share minus the spread's, same score)\n",
     L$score)
  pr("\n4. Game by game: share of games where one market's last 3 changes predict the other's next change (p < 0.05)\n", L$granger)
  pr("\n5. By subsample (lagged correlations summed over 1-5 min; *_solo_5m: share of a solo move the other market made within 5 min)\n",
     L$by_sample)
}

#' Plain-language lines for a message, filled in from the results.
leadership_message <- function(L) {
  cs <- L$cross_lag_summary; out <- character()
  pct <- function(x) sprintf("%.0f%%", 100 * x)
  if (!is.null(cs)) out <- c(out, sprintf(
    "- Minute to minute: the spread's move tracks the moneyline's move from 1-5 minutes earlier (summed correlation %.2f); the reverse is %.2f. Most of the co-movement is inside the same minute (correlation %.2f), which minute data can't split.",
    cs$spread_follows_1to5, cs$moneyline_follows_1to5, cs$same_minute))
  if (!is.null(L$solo)) {
    g <- function(mv, h) filter(L$solo, mover == mv, windows == "all", minutes_after == h)
    a <- g("moneyline", 5); b <- g("spread", 5)
    if (nrow(a) && nrow(b)) out <- c(out, sprintf(
      "- When the moneyline moved 3c+ on its own (%d times), the spread had made %s of that move 5 minutes later and the moneyline kept %s of it. When the spread moved 3c+ on its own (%d times), the moneyline followed by %s and the spread kept %s.",
      a$events, pct(a$other_followed), pct(a$own_kept), b$events, pct(b$other_followed), pct(b$own_kept)))
  }
  if (!is.null(L$score)) {
    s0 <- filter(L$score, minute == 0); s1 <- filter(L$score, minute == 1)
    out <- c(out, sprintf(
      "- Around %d scores: in the minute of the score the moneyline had done %s of its repricing, the spread %s; a minute later %s vs %s.",
      s0$scores, pct(s0$moneyline_done), pct(s0$spread_done), pct(s1$moneyline_done), pct(s1$spread_done)))
  }
  if (!is.null(L$granger)) out <- c(out, sprintf(
    "- Game by game (%d games): the moneyline's past moves predict the spread's next move in %s of games; the spread's predict the moneyline's in %s (roughly 5-10%% expected by chance).",
    L$granger$games, pct(L$granger$moneyline_predicts_spread), pct(L$granger$spread_predicts_moneyline)))
  out
}

#' Runs on out_universe/universe_snapshots.rds (from run_universe.R). No API calls.
run_leadership <- function(out_dir = "out_universe", max_wba = 0.04) {
  snap <- readRDS(file.path(out_dir, "universe_snapshots.rds"))
  games <- read_csv(file.path(out_dir, "universe_games.csv"), show_col_types = FALSE)
  vol <- games |> select(game_key, spread_volume, winner_volume)
  rf <- file.path(out_dir, "universe_clock_report.csv")
  gi <- if (file.exists(rf)) read_csv(rf, show_col_types = FALSE) |>
    select(any_of(c("game_key", "clock_src", "season", "division"))) else NULL
  res <- map(c(local = "W_local", fit = "W_ladder"), function(w) {
    leadership(eff_data(snap, max_wba = max_wba, w_sp = w), vol, gi)
  })
  wr <- function(x, stem, nm) if (!is.null(x) && nrow(x)) write_csv(x, file.path(out_dir, sprintf("leadership_%s_%s.csv", stem, nm)))
  for (nm in names(res)) {
    L <- res[[nm]]
    wr(L$cross_lag, "cross_lag", nm); wr(L$cross_lag_pregame, "cross_lag_pregame", nm); wr(L$solo, "solo_moves", nm)
    wr(L$score, "score_reaction", nm); wr(L$granger, "granger", nm); wr(L$granger_games, "granger_per_game", nm)
    wr(L$by_sample, "by_sample", nm)
  }
  .safe("figure", plot_leadership(res$local, file.path(out_dir, "leadership_summary.png")))
  .safe("small figure", plot_leadership_small(out_dir))
  leadership_print(res$local, "spread = strikes either side of zero")
  leadership_print(res$fit, "spread = full-ladder fit (robustness)")
  msg <- leadership_message(res$local)
  writeLines(msg, file.path(out_dir, "leadership_message.txt"))
  cat("\n== In plain words (also in leadership_message.txt) ==\n"); cat(msg, sep = "\n")
  invisible(res)
}
