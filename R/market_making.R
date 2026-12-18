# market_making.R
# The Kalshi winner market leads the spread ladder. Can we price every ladder
# strike off the moneyline well enough to make (or take) markets on the ladder
# profitably, after Kalshi's fees?
#
# Fair value of each strike's YES price, three ways:
#   ladder   the strike's own mid. Benchmark: quoting with no outside information.
#   shift    the ladder's own shape, moved so its win probability matches the
#            moneyline: probit(p_x) + [probit(W_moneyline) - probit(W_local)].
#            Exact for a normal ladder that is right in shape but stale in level.
#   history  the stage-3 empirical model: the expected margin to come that makes
#            P(win) = W_moneyline given the time left and the score, then
#            P(final margin > x). Shape from 10 seasons of games, not from Kalshi.
#
# Tests (one contract per trade, held to settlement):
#   fair value  log loss against each strike's result; how much of (fair - mid)
#               shows up in the result and in the mid 1/5/15 minutes later
#   taker       buy at the ask (sell at the bid) when the fair value clears it by
#               the taker fee plus a threshold, at the same minute's quotes
#               ("now") or the next minute's ("next", i.e. one minute of latency)
#   maker       every minute, quote fair -/+ delta without crossing the market.
#               A quote is filled in the next minute if the market reaches it:
#                 close    the next minute's closing quote crosses our price
#                          (pessimistic: misses fills that come back within the minute)
#                 touch    the minute's lowest ask / lowest trade reaches our bid
#                          (or highest bid / trade our ask); a quote that improved
#                          the market is first in line, so touching it fills it.
#                          A quote that joined or sat behind the best price needs
#                          the market to go through it.
#                 through  the market must go through our price either way
#               touch/through need intra-minute ranges (step "ohlc").
#               At most max_pos contracts per strike each way.
#
# Fees (Kalshi fee schedule): taker 0.07 * P * (1 - P) per contract, maker
# 0.0175 * P * (1 - P) where the series charges maker fees.

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(tidyr) })

default_cfg_mm <- function() list(
  out_dir        = "out_universe",
  cache_dir      = "cache",
  ohlc_dir       = file.path("cache", "ohlc_v1"),
  transfer_model = file.path("out", "transfer_model.rds"),   # from run_stage3.R; "history" is skipped without it
  mid_range      = c(0.03, 0.97),   # strikes priced here are scored and traded
  max_ladder_ba  = 0.10,            # ignore strike quotes wider than this
  max_wba        = 0.04,            # winner-market bid-ask needed to trust the moneyline
  max_stale_min  = 2,
  taker_fee      = 0.07,
  maker_fee      = 0.0175,          # set 0 if the spread series has no maker fee
  thresholds     = c(0, 0.01, 0.02, 0.04),
  deltas         = c(0, 0.01, 0.02),
  max_pos        = 5,               # contracts per strike, each way
  sample_every   = 5,               # minutes between rows in the fair-value tables
  horizons       = c(1, 5, 15),
  max_games      = Inf,
  kalshi_rate    = 15
)

PH_MM <- c("pregame", "Q1", "Q2", "half", "Q3", "Q4")
.fee <- function(p, rate) rate * p * (1 - p)
.clip <- function(p, e = 0.001) pmin(pmax(p, e), 1 - e)

# ---------------------------------------------------------------------------
# Fair values
# ---------------------------------------------------------------------------

#' Ladder shape moved to the moneyline. p_surv: the strike's P(D > x) from its
#' mid; W_ml, W_local: win probability from the winner market and from the ladder.
fair_shift <- function(p_surv, W_ml, W_local) {
  pnorm(qnorm(.clip(p_surv)) + qnorm(.clip(W_ml)) - qnorm(.clip(W_local)))
}

.hist_cache <- function(tab) { e <- new.env(); e$tab <- tab; e }
.hist_slice <- function(hc, tk) {
  key <- sprintf("t%.2f", tk)
  if (is.null(hc[[key]])) {
    Pm <- .slice(hc$tab, tk)
    assign(key, list(Pm = Pm, TC = apply(Pm, 2, function(col) rev(cumsum(rev(col))))), envir = hc)
  }
  hc[[key]]
}

#' P(final margin > x) for the reference team from the empirical model, given its
#' win probability W, the share of regulation left, its current margin c and the
#' OT tilt theta. Vectorised over rows; NA where W is outside what the model can
#' reach at that time and score.
fair_history <- function(hc, W, tau, c, theta, x) {
  tab <- hc$tab; rmin <- tab$r_grid[1]; nr <- length(tab$r_grid)
  n <- length(W); theta <- rep_len(theta, n)
  tk <- round(pmin(pmax(tau, 0), 1), 2)
  out <- rep(NA_real_, n)
  ok0 <- is.finite(W) & is.finite(tk) & is.finite(c) & is.finite(x)
  if (!any(ok0)) return(out)
  grp <- split(which(ok0), paste(tk[ok0], c[ok0], round(theta[ok0], 4)))
  mono <- function(v) (cummax(v) + rev(cummin(rev(v)))) / 2
  for (g in grp) {
    s <- .hist_slice(hc, tk[g[1]]); TC <- s$TC; Pm <- s$Pm; cc <- c[g[1]]; th <- theta[g[1]]
    row_ge <- function(v) { k <- v - rmin + 1
      if (k <= 1) rep(1, ncol(TC)) else if (k > nr) rep(0, ncol(TC)) else TC[k, ] }
    kt <- -cc - rmin + 1
    tie <- if (kt < 1 || kt > nr) rep(0, ncol(Pm)) else Pm[kt, ]
    Wv <- mono(row_ge(-cc + 1) + th * tie)
    w <- W[g]
    inside <- w > Wv[1] & w < Wv[length(Wv)]
    j <- findInterval(w, Wv, all.inside = TRUE)
    fr <- pmin(pmax((w - Wv[j]) / pmax(Wv[j + 1] - Wv[j], 1e-12), 0), 1)
    xs <- x[g]
    for (xv in unique(xs)) {
      ii <- which(xs == xv)
      pg <- mono(row_ge(floor(xv - cc) + 1) - tie * (0 > xv) + tie * .ot_gt(tab, xv, th))
      v <- (1 - fr[ii]) * pg[j[ii]] + fr[ii] * pg[j[ii] + 1]
      out[g[ii]] <- ifelse(inside[ii], v, NA_real_)
    }
  }
  out
}

# ---------------------------------------------------------------------------
# One game: strike-by-minute table with quotes, next-minute ranges, fair values
# ---------------------------------------------------------------------------

#' Spread candles -> one row per strike and minute. Quotes are carried forward
#' up to max_stale_min; in a carried minute nothing traded and the quote did
#' not move, so its intra-minute range is the quote itself.
.mm_grid <- function(sp, max_stale_min = 2) {
  for (cl in c("vol", "bid_hi", "ask_lo", "px_lo", "px_hi")) if (!cl %in% names(sp)) sp[[cl]] <- NA_real_
  sp <- sp |> filter(is.finite(ts)) |> arrange(ticker, ts) |> distinct(ticker, ts, .keep_all = TRUE)
  if (!nrow(sp)) return(NULL)
  grid <- seq(min(sp$ts), max(sp$ts), by = 60)
  bind_rows(lapply(split(sp, sp$ticker), function(d) {
    idx <- findInterval(grid, d$ts); keep <- idx > 0
    g <- grid[keep]; i <- idx[keep]
    fresh <- g - d$ts[i] <= max_stale_min * 60
    g <- g[fresh]; i <- i[fresh]; on <- d$ts[i] == g
    bid <- d$bid[i]; ask <- d$ask[i]
    tibble(ticker = d$ticker[1], team_code = d$team_code[1], strike = d$strike[1], ts = g,
           bid = bid, ask = ask,
           vol    = ifelse(on, coalesce(d$vol[i], 0), 0),
           ask_lo = ifelse(on & is.finite(d$ask_lo[i]), d$ask_lo[i], ask),
           bid_hi = ifelse(on & is.finite(d$bid_hi[i]), d$bid_hi[i], bid),
           px_lo  = ifelse(on, d$px_lo[i], NA_real_),
           px_hi  = ifelse(on, d$px_hi[i], NA_real_))
  }))
}

#' gi: list(game_key, ref_team, spread = spread candles, snap = clocked snapshot
#' rows, results = tibble(ticker, y)).
mm_game_table <- function(gi, cfg, hc = NULL) {
  sg <- gi$snap |> filter(clock_ok %in% TRUE, phase %in% PH_MM)
  if (!nrow(sg) || is.null(gi$spread) || !nrow(gi$spread)) return(NULL)
  grid <- .mm_grid(filter(gi$spread, kind == "spread"), cfg$max_stale_min)
  if (is.null(grid)) return(NULL)
  grid <- inner_join(grid, gi$results, by = "ticker") |> filter(is.finite(y))
  if (!nrow(grid)) return(NULL)
  st <- sg |> transmute(ts, phase, tau, c = ref_margin_now, W_ml = W_mkt, W_ba, W_local)
  d <- grid |> left_join(st, by = "ts") |> arrange(ticker, ts) |> group_by(ticker) |>
    mutate(nxt = lead(ts) - ts == 60,
           bid1 = if_else(nxt, lead(bid), NA_real_), ask1 = if_else(nxt, lead(ask), NA_real_),
           ask_lo1 = if_else(nxt, lead(ask_lo), NA_real_), bid_hi1 = if_else(nxt, lead(bid_hi), NA_real_),
           px_lo1 = if_else(nxt, lead(px_lo), NA_real_), px_hi1 = if_else(nxt, lead(px_hi), NA_real_),
           vol1 = if_else(nxt, lead(vol), NA_real_)) |>
    ungroup() |>
    mutate(game_key = gi$game_key,
           is_ref = team_code == gi$ref_team, x = if_else(is_ref, strike, -strike),
           ok_q  = is.finite(bid) & is.finite(ask) & bid >= 0.01 & ask <= 0.99 & ask >= bid &
                   ask - bid <= cfg$max_ladder_ba,
           mid   = if_else(ok_q, (bid + ask) / 2, NA_real_),
           ok_q1 = is.finite(bid1) & is.finite(ask1) & bid1 >= 0.01 & ask1 <= 0.99 & ask1 >= bid1,
           ok_w  = is.finite(W_ml) & W_ba <= cfg$max_wba & W_ml > 0.01 & W_ml < 0.99,
           tradable = ok_q & !is.na(phase) & mid >= cfg$mid_range[1] & mid <= cfg$mid_range[2])
  for (k in cfg$horizons) {
    fut <- d |> transmute(ticker, ts = ts - 60 * k, m_k = mid)
    d <- left_join(d, fut, by = c("ticker", "ts")) |> rename(!!paste0("mid_", k) := m_k)
  }
  ps <- if_else(d$is_ref, d$mid, 1 - d$mid)
  fs <- fair_shift(ps, d$W_ml, d$W_local)
  d$F_ladder <- d$mid
  d$F_shift  <- if_else(d$ok_w & is.finite(d$W_local) & is.finite(fs), if_else(d$is_ref, fs, 1 - fs), NA_real_)
  d$F_history <- NA_real_
  if (!is.null(hc)) {
    pre <- sg |> filter(phase == "pregame", ok %in% TRUE, is.finite(mu)) |> arrange(ts) |> tail(30)
    th <- ot_theta(hc$tab, if (nrow(pre)) median(pre$mu) else NA_real_)
    use <- d$tradable & d$ok_w & is.finite(d$tau) & is.finite(d$c)
    if (any(use)) {
      sv <- fair_history(hc, d$W_ml[use], d$tau[use], d$c[use], th, d$x[use])
      d$F_history[use] <- if_else(d$is_ref[use], sv, 1 - sv)
    }
  }
  d
}

# ---------------------------------------------------------------------------
# Strategies
# ---------------------------------------------------------------------------

#' Keep trades in time order per strike while the net position stays within
#' +/- max_pos (side: +1 buy, -1 sell).
.cap <- function(ticker, ts, side, max_pos) {
  keep <- logical(length(side)); if (!length(side)) return(keep)
  o <- order(ticker, ts, -side); pos <- 0; cur <- ""
  for (k in o) {
    if (ticker[k] != cur) { cur <- ticker[k]; pos <- 0 }
    if ((side[k] > 0 && pos < max_pos) || (side[k] < 0 && pos > -max_pos)) { keep[k] <- TRUE; pos <- pos + side[k] }
  }
  keep
}

.trades <- function(d, i_buy, i_sell, px_buy, px_sell, fee_rate, max_pos) {
  ev <- tibble(i = c(i_buy, i_sell), side = c(rep(1, length(i_buy)), rep(-1, length(i_sell))),
               px = c(px_buy, px_sell))
  if (!nrow(ev)) return(NULL)
  ev <- ev[.cap(d$ticker[ev$i], d$ts[ev$i], ev$side, max_pos), ]
  if (!nrow(ev)) return(NULL)
  m5 <- if ("mid_5" %in% names(d)) d$mid_5[ev$i] else NA_real_
  m15 <- if ("mid_15" %in% names(d)) d$mid_15[ev$i] else NA_real_
  ev |> mutate(ticker = d$ticker[i], ts = d$ts[i], phase = d$phase[i], y = d$y[i],
               fee = .fee(px, fee_rate), gross = side * (y - px), net = gross - fee,
               mark5 = side * (m5 - px), mark15 = side * (m15 - px))
}

#' Take liquidity when the fair value clears the quote by the fee plus theta.
mm_taker <- function(d, model, theta, exec = c("now", "next"), cfg) {
  exec <- match.arg(exec)
  Fv <- d[[paste0("F_", model)]]
  if (exec == "now") { b <- d$bid; a <- d$ask; okx <- d$ok_q } else { b <- d$bid1; a <- d$ask1; okx <- d$ok_q1 }
  base <- d$tradable & is.finite(Fv) & okx
  buy  <- which(base & Fv - a > .fee(a, cfg$taker_fee) + theta + 1e-9)
  sell <- which(base & b - Fv > .fee(b, cfg$taker_fee) + theta + 1e-9)
  .trades(d, buy, sell, a[buy], b[sell], cfg$taker_fee, cfg$max_pos)
}

#' Quote fair -/+ delta (never crossing the market) and see what fills next minute.
mm_maker <- function(d, model, delta, rule = c("close", "touch", "through"), cfg) {
  rule <- match.arg(rule)
  Fv <- d[[paste0("F_", model)]]
  base <- d$tradable & is.finite(Fv) & d$ok_q1
  b <- pmin(floor((Fv - delta) * 100 + 1e-6) / 100, d$ask - 0.01)
  a <- pmax(ceiling((Fv + delta) * 100 - 1e-6) / 100, d$bid + 0.01)
  qb <- base & b >= 0.01; qa <- base & a <= 0.99
  imp_b <- b > d$bid + 1e-9; imp_a <- a < d$ask - 1e-9
  if (rule == "close") { lo <- d$ask1; hi <- d$bid1 } else {
    tr_lo <- ifelse(d$vol1 > 0 & is.finite(d$px_lo1), d$px_lo1, Inf)
    tr_hi <- ifelse(d$vol1 > 0 & is.finite(d$px_hi1), d$px_hi1, -Inf)
    lo <- pmin(d$ask_lo1, tr_lo); hi <- pmax(d$bid_hi1, tr_hi)
  }
  first_b <- imp_b & rule != "through"; first_a <- imp_a & rule != "through"
  fb <- qb & ifelse(first_b, lo <= b + 1e-9, lo < b - 1e-9)
  fa <- qa & ifelse(first_a, hi >= a - 1e-9, hi > a + 1e-9)
  buy <- which(fb %in% TRUE); sell <- which(fa %in% TRUE)
  .trades(d, buy, sell, b[buy], a[sell], cfg$maker_fee, cfg$max_pos)
}

#' Every strategy on one game -> per-game, per-config sums (pregame / in-game).
mm_game_strategies <- function(d, cfg, models, rules) {
  seg_sum <- function(ev) {
    if (is.null(ev) || !nrow(ev)) return(NULL)
    ev |> mutate(seg = if_else(phase == "pregame", "pregame", "in-game")) |> group_by(seg) |>
      summarise(contracts = n(), buys = sum(side > 0), gross = sum(gross), fees = sum(fee), net = sum(net),
                n5 = sum(is.finite(mark5)), m5 = sum(mark5, na.rm = TRUE),
                n15 = sum(is.finite(mark15)), m15 = sum(mark15, na.rm = TRUE), .groups = "drop")
  }
  tk <- expand_grid(model = setdiff(models, "ladder"), exec = c("now", "next"), param = cfg$thresholds) |>
    mutate(res = pmap(list(model, exec, param), function(m, e, p) seg_sum(mm_taker(d, m, p, e, cfg))),
           strategy = "taker", rule = NA_character_)
  mk <- expand_grid(model = models, rule = rules, param = cfg$deltas) |>
    mutate(res = pmap(list(model, rule, param), function(m, r, p) seg_sum(mm_maker(d, m, p, r, cfg))),
           strategy = "maker", exec = NA_character_)
  bind_rows(tk, mk) |> filter(!map_lgl(res, is.null)) |> unnest(res) |>
    mutate(game_key = d$game_key[1])
}

# ---------------------------------------------------------------------------
# Summaries
# ---------------------------------------------------------------------------

.ll1 <- function(p, y) { p <- .clip(p, 1e-4); -(y * log(p) + (1 - y) * log(1 - p)) }

#' Per-contract ratio with a game-clustered standard error.
.ratio <- function(num_g, den_g) {
  r <- sum(num_g) / sum(den_g)
  se <- sqrt(sum((num_g - r * den_g)^2)) / sum(den_g)
  c(r = r, se = se)
}

mm_fair_value <- function(acc, models) {
  scopes <- list(`all` = acc, pregame = filter(acc, phase == "pregame"), `in-game` = filter(acc, phase != "pregame"))
  map_dfr(names(scopes), function(sc) {
    a <- scopes[[sc]]; if (!nrow(a)) return(NULL)
    map_dfr(models, function(m) {
      pg <- a |> mutate(l_m = .ll1(.data[[paste0("F_", m)]], y), l_0 = .ll1(F_ladder, y),
                        b_m = (.data[[paste0("F_", m)]] - y)^2) |>
        group_by(game_key) |> summarise(n = n(), l_m = mean(l_m), l_0 = mean(l_0), b_m = mean(b_m), .groups = "drop")
      dd <- pg$l_m - pg$l_0
      tibble(scope = sc, model = m, rows = sum(pg$n), games = nrow(pg), logloss = weighted.mean(pg$l_m, pg$n),
             brier = weighted.mean(pg$b_m, pg$n), diff_vs_ladder = mean(dd),
             diff_se = sd(dd) / sqrt(length(dd)))
    })
  })
}

#' How much of (fair - mid) shows up later: slope of (target - mid) on (fair - mid).
#' Settlement slope 1: the fair value is right and the mid wrong; 0: no information.
mm_information <- function(acc, models, horizons) {
  targets <- c(setNames("y", "settlement"), setNames(paste0("mid_", horizons), paste0("mid +", horizons, " min")))
  map_dfr(models, function(m) map_dfr(names(targets), function(tn) {
    a <- acc |> filter(is.finite(.data[[targets[[tn]]]]))
    s <- .clslope(a[[targets[[tn]]]] - a$mid, a[[paste0("F_", m)]] - a$mid, a$game_key)
    tibble(model = m, target = tn, slope = s[["slope"]], se = s[["se"]], rows = s[["n"]], games = s[["games"]])
  }))
}

#' Realised edge by how far the fair value is from the mid (cents per contract):
#' at the mid, and after paying the half-spread at the same minute's quotes.
mm_disagreement <- function(acc, models, breaks = c(0, 0.01, 0.02, 0.03, 0.05, 1)) {
  map_dfr(models, function(m) {
    acc |> mutate(gap = .data[[paste0("F_", m)]] - mid, s = sign(gap),
                  bucket = cut(abs(gap), breaks, right = FALSE,
                               labels = sprintf("%g-%g c", 100 * head(breaks, -1), 100 * tail(breaks, -1))),
                  e_mid = s * (y - mid), e_cross = if_else(s > 0, y - ask, bid - y)) |>
      filter(s != 0) |>
      group_by(bucket) |>
      group_modify(function(x, k) {
        g <- x |> group_by(game_key) |> summarise(n = n(), em = sum(e_mid), ec = sum(e_cross), .groups = "drop")
        r1 <- .ratio(g$em, g$n); r2 <- .ratio(g$ec, g$n)
        tibble(rows = sum(g$n), games = nrow(g), edge_at_mid_c = 100 * r1[["r"]], se_c = 100 * r1[["se"]],
               edge_after_spread_c = 100 * r2[["r"]], se2_c = 100 * r2[["se"]])
      }) |> ungroup() |> mutate(model = m, .before = 1)
  })
}

mm_pnl_table <- function(agg, by = character()) {
  agg |> group_by(across(all_of(c("strategy", "model", "exec", "rule", "param", by)))) |>
    group_modify(function(x, k) {
      g <- x |> group_by(game_key) |>
        summarise(contracts = sum(contracts), buys = sum(buys), gross = sum(gross), fees = sum(fees),
                  net = sum(net), n5 = sum(n5), m5 = sum(m5), n15 = sum(n15), m15 = sum(m15), .groups = "drop")
      rn <- .ratio(g$net, g$contracts)
      r15 <- if (sum(g$n15) > 0) .ratio(g$m15, g$n15) else c(r = NA_real_, se = NA_real_)
      tibble(games = nrow(g), contracts = sum(g$contracts), buy_share = sum(g$buys) / sum(g$contracts),
             gross_c = 100 * sum(g$gross) / sum(g$contracts), fee_c = 100 * sum(g$fees) / sum(g$contracts),
             net_c = 100 * rn[["r"]], net_se_c = 100 * rn[["se"]],
             markout5_c = 100 * sum(g$m5) / pmax(sum(g$n5), 1),
             markout15_c = 100 * r15[["r"]], markout15_se_c = 100 * r15[["se"]],
             total_net = sum(g$net), share_games_positive = mean(g$net > 0))
    }) |> ungroup()
}

# ---------------------------------------------------------------------------
# Backtest over a list of games
# ---------------------------------------------------------------------------

#' games: list of gi (see mm_game_table); vol: tibble(game_key, spread_volume).
mm_backtest <- function(games, cfg = default_cfg_mm(), hc = NULL, vol = NULL, has_ohlc = FALSE, progress = TRUE) {
  models <- c("ladder", "shift", if (!is.null(hc)) "history")
  rules <- if (has_ohlc) c("close", "touch", "through") else "close"
  acc <- vector("list", length(games)); agg <- vector("list", length(games)); t0 <- Sys.time()
  for (i in seq_along(games)) {
    d <- tryCatch(mm_game_table(games[[i]], cfg, hc), error = function(e) {
      message("  ", games[[i]]$game_key, ": ", conditionMessage(e)); NULL })
    if (!is.null(d) && nrow(d)) {
      fm <- paste0("F_", setdiff(models, "ladder"))
      keep <- d$tradable & d$ok_w & (d$ts - min(d$ts)) %% (60 * cfg$sample_every) == 0
      for (f in fm) keep <- keep & is.finite(d[[f]])
      acc[[i]] <- d[keep, c("game_key", "ticker", "ts", "phase", "x", "bid", "ask", "mid", "y",
                            paste0("mid_", cfg$horizons), "F_ladder", fm)]
      agg[[i]] <- mm_game_strategies(d, cfg, models, rules)
    }
    if (progress && (i %% 50 == 0 || i == length(games))) {
      el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
      message(sprintf("  backtest %d/%d games (%.1f min)", i, length(games), el))
    }
  }
  acc <- bind_rows(acc); agg <- bind_rows(agg)
  m_eval <- setdiff(models, "ladder")
  out <- list(models = models, rules = rules, acc = acc, agg = agg,
              fair_value = mm_fair_value(acc, m_eval),
              information = mm_information(acc, m_eval, cfg$horizons),
              disagreement = mm_disagreement(acc, m_eval),
              pnl = mm_pnl_table(agg),
              pnl_by_segment = mm_pnl_table(agg, "seg"))
  if (!is.null(vol)) {
    tv <- vol |> distinct(game_key, .keep_all = TRUE) |> mutate(liquidity = c("low", "mid", "high")[ntile(spread_volume, 3)]) |> select(game_key, liquidity)
    out$pnl_by_liquidity <- mm_pnl_table(left_join(agg, tv, by = "game_key"), "liquidity")
  }
  out
}

# ---------------------------------------------------------------------------
# Intra-minute ranges for the strikes that matter (one extra pull)
# ---------------------------------------------------------------------------

#' Re-pull minute candles, now with the intra-minute range of the best bid/ask and
#' of traded prices, for every strike that was ever priced inside mid_range.
#' Same window as the cached pull. Resumable (one file per game).
mm_pull_ohlc <- function(keys, lst, cfg) {
  dir.create(cfg$ohlc_dir, showWarnings = FALSE, recursive = TRUE)
  todo <- keys[!file.exists(file.path(cfg$ohlc_dir, paste0(keys, ".rds")))]
  if (!length(todo)) return(invisible(NULL))
  message(sprintf("Pulling intra-minute ranges for %d games (resumable)...", length(todo)))
  old <- options(cfbml.kalshi_rate = cfg$kalshi_rate); on.exit(options(old), add = TRUE)
  t0 <- Sys.time()
  for (i in seq_along(todo)) {
    gk <- todo[i]; f_raw <- file.path(cfg$cache_dir, paste0(gk, ".rds"))
    out <- tryCatch({
      raw <- readRDS(f_raw)
      sp <- raw |> filter(kind == "spread", is.finite(bid), is.finite(ask), bid > 0, ask < 1) |>
        mutate(mid = (bid + ask) / 2)
      tks <- unique(sp$ticker[sp$mid >= cfg$mid_range[1] & sp$mid <= cfg$mid_range[2]])
      mk <- lst$spread |> filter(ticker %in% tks, game_key == gk) |> mutate(series = SERIES_SPREAD)
      if (!nrow(mk)) tibble() else .pull_markets(mk, min(raw$ts) - 60, max(raw$ts) + 60, gk)
    }, error = function(e) { message("  ", gk, ": ", conditionMessage(e)); NULL })
    if (!is.null(out)) saveRDS(out, file.path(cfg$ohlc_dir, paste0(gk, ".rds")))
    if (i %% 25 == 0 || i == length(todo)) {
      el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
      message(sprintf("  %d/%d games  (%.1f min elapsed, ~%.0f min left)", i, length(todo), el,
                      el / i * (length(todo) - i)))
    }
  }
}

# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------

#' Steps: "ohlc" (re-pull candles with intra-minute ranges; ~1 h, resumable),
#' "backtest" (minutes; uses the ranges where they exist).
run_market_making <- function(cfg = default_cfg_mm(), steps = c("ohlc", "backtest")) {
  od <- cfg$out_dir; cd <- cfg$cache_dir
  snap <- readRDS(file.path(od, "universe_snapshots.rds"))
  games <- read_csv(file.path(od, "universe_games.csv"), show_col_types = FALSE)
  lst <- .kalshi_listing(cd, Inf)
  keys <- snap |> filter(clock_ok %in% TRUE) |> distinct(game_key) |> pull(game_key)
  keys <- intersect(keys, games$game_key)
  keys <- keys[file.exists(file.path(cd, paste0(keys, ".rds")))]
  if (is.finite(cfg$max_games)) keys <- head(keys[order(-games$spread_volume[match(keys, games$game_key)])], cfg$max_games)
  message(sprintf("%d games with a game clock and cached candles", length(keys)))

  if ("ohlc" %in% steps) mm_pull_ohlc(keys, lst, cfg)
  if (!"backtest" %in% steps) return(invisible(NULL))

  hc <- NULL
  if (file.exists(cfg$transfer_model)) hc <- .hist_cache(readRDS(cfg$transfer_model)) else
    message("No ", cfg$transfer_model, ": skipping the 'history' fair value (run run_stage3.R to build it)")
  results <- lst$spread |> filter(result %in% c("yes", "no")) |>
    transmute(ticker, y = as.numeric(result == "yes")) |> distinct(ticker, .keep_all = TRUE)
  sp_by <- split(snap, snap$game_key)
  n_ohlc <- 0; n_rng <- 0
  gl <- map(keys, function(gk) {
    fo <- file.path(cfg$ohlc_dir, paste0(gk, ".rds"))
    spr <- if (file.exists(fo)) readRDS(fo) else NULL
    if (!is.null(spr) && nrow(spr)) {
      n_ohlc <<- n_ohlc + 1
      if ("ask_lo" %in% names(spr) && any(is.finite(spr$ask_lo))) n_rng <<- n_rng + 1
    } else spr <- readRDS(file.path(cd, paste0(gk, ".rds")))
    list(game_key = gk, ref_team = games$ref_team[match(gk, games$game_key)],
         spread = filter(spr, kind == "spread"), snap = sp_by[[gk]], results = results)
  })
  has_ohlc <- n_rng > 0
  message(sprintf("Intra-minute ranges for %d of %d games%s", n_rng, length(keys),
                  if (n_rng < length(keys) && has_ohlc) "; touch/through fills fall back to closing quotes for the rest" else ""))
  message("Backtesting...")
  res <- mm_backtest(gl, cfg, hc, vol = select(games, game_key, spread_volume), has_ohlc = has_ohlc)

  wr <- function(x, f) if (!is.null(x) && nrow(x)) write_csv(x, file.path(od, f))
  wr(res$fair_value, "mm_fair_value.csv"); wr(res$information, "mm_information.csv")
  wr(res$disagreement, "mm_disagreement.csv"); wr(res$pnl, "mm_pnl.csv")
  wr(res$pnl_by_segment, "mm_pnl_by_segment.csv"); wr(res$pnl_by_liquidity, "mm_pnl_by_liquidity.csv")
  mm_print(res, cfg)
  invisible(res)
}

mm_print <- function(res, cfg) {
  ow <- options(width = max(getOption("width"), 150)); on.exit(options(ow), add = TRUE)
  r2 <- function(x) mutate(x, across(where(is.double), ~ signif(.x, 4)))
  pr <- function(title, x) if (!is.null(x) && nrow(x)) { cat(title); print(as.data.frame(r2(x)), row.names = FALSE) }
  cat(sprintf("\n== Ladder fair values from the moneyline: %d games, %d strike-minutes scored ==\n",
              n_distinct(res$acc$game_key), nrow(res$acc)))
  pr("\nFair value vs each strike's result (diff_vs_ladder < 0: better than the strike's own mid)\n",
     res$fair_value)
  pr("\nHow much of (fair - mid) shows up later (slope 1 = all of it; settlement = in the result)\n",
     res$information)
  pr("\nRealised edge by |fair - mid| (cents per contract; after_spread = at the same minute's bid/ask, before fees)\n",
     res$disagreement)
  p <- res$pnl
  cat(paste0("\nP&L in cents per contract. gross/net: held to settlement (net = after fees; total_net in dollars,\n",
             "one contract per trade). markout15: the strike's mid 15 min after the signal minus the trade price,\n",
             "before fees: the same edge measured without the noise of the final score.\n"))
  pr("\nTaker, one minute of latency (trade at the next minute's quotes)\n",
     p |> filter(strategy == "taker", exec == "next") |>
       select(model, threshold = param, games, contracts, gross_c, fee_c, net_c, net_se_c, markout15_c, markout15_se_c,
              total_net, share_games_positive))
  pr("\nTaker, at the same minute's quotes (no latency; an upper bound)\n",
     p |> filter(strategy == "taker", exec == "now") |>
       select(model, threshold = param, games, contracts, gross_c, fee_c, net_c, net_se_c, markout15_c, markout15_se_c, total_net))
  pr(sprintf("\nMaker: quote fair -/+ delta every minute (maker fee %.4f * P(1-P); ladder = quoting around the strike's own mid)\n",
             cfg$maker_fee),
     p |> filter(strategy == "maker") |>
       select(model, rule, delta = param, games, contracts, buy_share, gross_c, fee_c, net_c, net_se_c,
              markout15_c, markout15_se_c, total_net))
  if (!is.null(res$pnl_by_liquidity)) {
    head_rule <- if ("touch" %in% res$rules) "touch" else "close"
    pr(sprintf("\nBy ladder liquidity (tercile of ladder volume): taker next/1c and maker %s/1c\n", head_rule),
       res$pnl_by_liquidity |>
         filter((strategy == "taker" & exec %in% "next" & abs(param - 0.01) < 1e-9) |
                (strategy == "maker" & rule %in% head_rule & abs(param - 0.01) < 1e-9)) |>
         select(strategy, model, liquidity, games, contracts, gross_c, net_c, net_se_c, markout15_c, markout15_se_c, total_net))
  }
}
