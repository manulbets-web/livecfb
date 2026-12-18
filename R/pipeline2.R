# pipeline2.R
# Stage 2 end to end. Reads stage-1 outputs (out/) and the Kalshi candle cache
# (cache/), so stage 1 must have run first. Kalshi calls: one winner-market
# listing (cached). CFBD calls: ~4 game listings, 1 team list, 1 play-by-play
# per game, ~2 per historical season of lines; all cached.

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(ggplot2) })

default_cfg2 <- function() list(
  out_dir            = "out",
  cache_dir          = "cache",
  hist_years         = 2016:2025,     # seasons of closing lines for the key-number check
  min_match_score    = 1.2,           # out of 2 (both teams); see match_games()
  min_clock_coverage = 0.5,           # share of plays with a wallclock timestamp
  offset_bound_sec   = 600,           # fine clock offset searched within +- this
  default_offset_sec = -120,          # used when the best offset sits at the bound
  max_clock_rmse     = 8,             # mu_hat vs scoreboard RMSE (points) above which the clock is rejected
  fallback_clock     = FALSE,         # TRUE: when the ladder is too thin to align, use CFBD wallclock as is
  fallback_offset_sec = -60,          # offset used then (median of market-aligned real games: -1 min)
  fallback_min_minutes = 30,          # in-game minutes with prices needed to accept the fallback clock
  sigma_boot         = 200,           # bootstrap resamples for sigma(tau) CIs
  p_band             = c(0.35, 0.65)  # "near the money" strikes for the transfer test
)

#' Team names and results per game from the Kalshi winner markets (cached).
kalshi_winner_teams <- function(game_keys, cache_dir) {
  f <- file.path(cache_dir, "kalshi_winner_markets.rds")
  w <- if (file.exists(f)) readRDS(f) else NULL
  if (is.null(w) || !all(game_keys %in% w$game_key)) {
    message("Listing Kalshi winner markets...")
    w <- list_series_markets(SERIES_GAME) |> parse_winner_markets()
    saveRDS(w, f)
  }
  w |>
    filter(game_key %in% game_keys) |>
    transmute(game_key, team_code, team_name = coalesce(yes_sub_title, title), result) |>
    distinct(game_key, team_code, .keep_all = TRUE)
}

.clock_one <- function(r, s1, cfg, cfbd_cache, plays = NULL) {
  row <- tibble(game_key = r$game_key, cfbd_id = r$cfbd_id, home_team = r$home_team,
                away_team = r$away_team, match_score = r$match_score, result_ok = r$result_ok,
                n_plays = NA_integer_, wallclock_coverage = NA_real_, tz_shift_sec = NA_real_,
                offset_sec = NA_real_, offset_at_bound = NA, clock_rmse = NA_real_,
                clock_rmse_at_0 = NA_real_, n_events = NA_integer_, score_agreement = NA_real_,
                clock_ok = FALSE, clock_src = NA_character_, status = "ok")
  s1g <- filter(s1, game_key == r$game_key) |> arrange(ts)
  st <- if (is.na(r$cfbd_id)) "no CFBD match" else if (isFALSE(r$result_ok)) "result mismatch" else
    if (is.na(r$ref_is_home)) "reference team not matched" else "ok"
  if (st != "ok") { row$status <- st; return(list(row = row, snap = NULL)) }

  pl <- if (!is.null(plays)) filter(plays, game_id == r$cfbd_id) else
    tryCatch(cfbd_plays(r$season, r$week, r$season_type, r$home_team, r$cfbd_id,
                        cache_dir = cfbd_cache),
             error = function(e) { message("    plays failed: ", conditionMessage(e)); tibble() })
  clk <- build_clock(pl, r$ref_is_home)
  row <- mutate(row, n_plays = clk$n_plays, wallclock_coverage = clk$coverage)
  if (clk$coverage < cfg$min_clock_coverage || nrow(clk$clock) < 20) {
    row$status <- "no wallclock in play-by-play"
    return(list(row = row, snap = NULL))
  }
  # Whole-hour timezone fix suggested by the scheduled kickoff, accepted only if
  # the market agrees: a weather delay or a moved kickoff also puts the first
  # play hours away from the schedule, and there the timestamps are right.
  ms <- s1g |> filter(flag %in% c("ok", "step")) |> select(ts, mu)
  try_tz <- function(tz) {
    k <- clk; k$clock$wall <- k$clock$wall + tz; k$events$t <- k$events$t + tz
    list(tz = tz, clk = k,
         al = align_clock_rmse(k, ms, bound = cfg$offset_bound_sec, default = cfg$default_offset_sec))
  }
  tz_c <- tz_correction(min(clk$clock$wall), r$start_ts, r$start_tbd)
  cand <- list(try_tz(0))
  if (tz_c != 0) cand <- c(cand, list(try_tz(tz_c)))
  rm <- vapply(cand, function(x) if (is.finite(x$al$rmse)) x$al$rmse else Inf, numeric(1))
  best <- cand[[which.min(rm)]]
  tz <- best$tz; clk <- best$clk; al <- best$al
  ok <- is.finite(al$offset) && is.finite(al$rmse) && al$rmse <= cfg$max_clock_rmse
  src <- if (ok) "aligned" else NA_character_
  off <- al$offset
  # Fallback: too few ladder fits to align. On 595 market-aligned real games
  # CFBD wallclock needed no timezone fix and the fitted offset changed the fit
  # by ~0.1 pt, so the wallclock is used as is, after a sanity check.
  fb <- NULL
  if (!is.finite(al$offset) && isTRUE(cfg$fallback_clock)) {
    tz <- 0; clk <- cand[[1]]$clk; off <- cfg$fallback_offset_sec
    fb <- .fallback_check(clk, s1g, off, cfg$fallback_min_minutes)
    if (fb$ok) { ok <- TRUE; src <- "fallback" }
  }
  sa <- score_agreement(clk$events, ms, off)
  row$tz_shift_sec <- tz; row$offset_sec <- tz + off; row$offset_at_bound <- al$at_bound
  row$clock_rmse <- al$rmse; row$clock_rmse_at_0 <- al$rmse_at_0
  row$n_events <- as.integer(sa[["n"]]); row$score_agreement <- sa[["mean"]]; row$clock_ok <- ok
  row$clock_src <- src
  row$status <- if (ok && src == "aligned") "ok" else if (ok) "ok (wallclock only: ladder too thin to align)" else
    if (!is.null(fb)) paste0("too little in-game market data (", fb$why, ")") else
    if (!is.finite(al$offset)) "too little in-game market data to align" else
    sprintf("market and scoreboard disagree (RMSE %.1f pts)", al$rmse)
  snap <- assign_clock(s1g, clk, if (is.finite(off)) off else cfg$default_offset_sec) |>
    mutate(clock_ok = .env$ok, clock_src = .env$src)   # .env: s1g has its own `ok` column (fit flag)
  list(row = row, snap = snap)
}

#' Is the unaligned wallclock plausible? Needs enough in-game minutes with prices,
#' and (when the score moved) prices that rise and fall with the reference team's
#' margin. Uses the average of both markets so neither is favoured.
.fallback_check <- function(clk, s1g, offset, min_minutes = 30, min_cor = 0.3) {
  if (is.null(s1g) || nrow(s1g) == 0) return(list(ok = FALSE, why = "no market data"))
  a <- .clock_at(clk, s1g$ts, offset)
  W <- cbind(s1g$W_mkt, if ("W_local" %in% names(s1g)) s1g$W_local else NA_real_)
  W <- suppressWarnings(rowMeans(W, na.rm = TRUE))
  use <- a$ingame & is.finite(W)
  if (sum(use) < min_minutes) return(list(ok = FALSE, why = sprintf("%d in-game minutes with prices", sum(use))))
  m <- a$margin[use]
  if (sd(m) >= 3) {
    r <- suppressWarnings(cor(qlogis(pmin(pmax(W[use], 0.01), 0.99)), m, method = "spearman"))
    if (!is.finite(r) || r < min_cor) return(list(ok = FALSE, why = sprintf("prices don't track the score, r = %.2f", r)))
  }
  list(ok = TRUE, why = "")
}

run_stage2 <- function(cfg = default_cfg2(), s1cfg = default_cfg()) {
  od <- cfg$out_dir; cd <- cfg$cache_dir; cfbd_cache <- file.path(cd, "cfbd")
  games <- read_csv(file.path(od, "games_index.csv"), show_col_types = FALSE)
  s1    <- read_csv(file.path(od, "stage1_snapshots.csv"), show_col_types = FALSE)

  message("Rebuilding ladders from the stage-1 cache...")
  raw <- map_dfr(games$game_key, function(gk) {
    f <- file.path(cd, paste0(gk, ".rds")); if (file.exists(f)) readRDS(f) else NULL
  })
  grid <- to_minute_grid(raw, max_stale_min = s1cfg$max_stale_min)
  prep <- prep_ladder(grid, select(games, game_key, ref_team), max_ba = s1cfg$max_ba,
                      p_lo = s1cfg$p_range[1], p_hi = s1cfg$p_range[2])

  # --- match to CFBD --------------------------------------------------------
  kw <- kalshi_winner_teams(games$game_key, cd)
  seasons <- sort(unique(season_of(key_date(games$game_key))))
  cur <- season_of(Sys.Date())
  message("CFBD: games for seasons ", paste(seasons, collapse = ", "), "...")
  cg <- map_dfr(seasons, function(s) map_dfr(c("regular", "postseason"), function(st)
    cfbd_games(s, st, max_age_hours = if (s >= cur) 12 else Inf, cache_dir = cfbd_cache)))
  teams <- cfbd_teams(cache_dir = cfbd_cache)
  m <- match_games(kw, cg, teams, min_score = cfg$min_match_score) |>
    left_join(select(games, game_key, ref_team), by = "game_key") |>
    mutate(ref_is_home = case_when(ref_team == home_code ~ TRUE,
                                   ref_team == away_code ~ FALSE, TRUE ~ NA))

  # --- clock join -------------------------------------------------------------
  message("CFBD: play-by-play and clock alignment...")
  res <- map(seq_len(nrow(m)), function(i) {
    message(sprintf("  [%d/%d] %s", i, nrow(m), m$game_key[i]))
    .clock_one(m[i, ], s1, cfg, cfbd_cache)
  })
  report <- map_dfr(res, "row")
  missing <- setdiff(games$game_key, report$game_key)
  if (length(missing)) {
    report <- bind_rows(report, tibble(game_key = missing, clock_ok = FALSE,
                                       status = "no Kalshi winner market listed"))
  }
  report <- report[match(games$game_key, report$game_key), ]
  snap <- bind_rows(map(res, "snap"))
  snap <- bind_rows(snap, s1 |> filter(!game_key %in% snap$game_key) |> mutate(clock_ok = FALSE))
  write_csv(report, file.path(od, "stage2_clock_report.csv"))
  write_csv(snap, file.path(od, "stage2_snapshots.csv"))
  n_ok <- sum(report$clock_ok)
  message(sprintf("Clock joined for %d of %d games", n_ok, nrow(report)))
  bad <- filter(report, !clock_ok)
  for (i in seq_len(nrow(bad))) message(sprintf("  %s: %s", bad$game_key[i], bad$status[i]))
  if (n_ok < 3) stop("Too few games with a usable clock to continue; see stage2_clock_report.csv")

  # --- sigma(tau) ---------------------------------------------------------------
  message("Fitting sigma(tau)...")
  sf <- fit_sigma_tau(snap, B = cfg$sigma_boot)
  write_csv(sf$ci, file.path(od, "stage2_sigma_fit.csv"))

  # --- transfer error -------------------------------------------------------------
  te <- transfer_error(prep, snap, sf$params, p_band = cfg$p_band)
  write_csv(te$table, file.path(od, "stage2_transfer_error.csv"))

  # --- key numbers ------------------------------------------------------------------
  kk <- kalshi_key_numbers(prep, snap)
  S_target <- game_pregame(snap)$S
  hk <- tryCatch({
    message("CFBD: historical lines ", min(cfg$hist_years), "-", max(cfg$hist_years), "...")
    ln <- map_dfr(cfg$hist_years, function(y) map_dfr(c("regular", "postseason"), function(st)
      cfbd_lines(y, st, cache_dir = cfbd_cache)))
    hist_key_numbers(ln, S_target)
  }, error = function(e) { message("  key-number history skipped: ", conditionMessage(e)); NULL })
  if (!is.null(hk)) {
    kn <- full_join(hk$table |> select(k, hist_excess = excess, hist_se = se, hist_realized = realized),
                    kk |> select(k, kalshi_excess = excess, kalshi_se = se, kalshi_games = n_games), by = "k")
    write_csv(kn, file.path(od, "stage2_keynumbers.csv"))
  }

  # --- plots ----------------------------------------------------------------------------
  pdf(file.path(od, "stage2_diagnostics.pdf"), width = 10, height = 7)
  print(plot_sigma_tau(sf))
  print(plot_brownian(sf))
  print(plot_transfer(te))
  if (!is.null(hk)) print(plot_key_compare(hk, kk))
  top <- snap |> filter(clock_ok, ok) |> count(game_key, sort = TRUE) |> head(6) |> pull(game_key)
  print(plot_scoreboard(snap, top))
  invisible(dev.off())

  summ <- summarise_stage2(report, sf, te, hk, kk)
  print_stage2(summ)
  message("Wrote stage2_*.csv and stage2_diagnostics.pdf to ", od)
  invisible(list(report = report, snap = snap, prep = prep, sigma_fit = sf,
                 transfer = te, hist_keys = hk, kalshi_keys = kk, summary = summ))
}

summarise_stage2 <- function(report, sf, te, hk, kk) {
  focus <- c(2.5, 3.5, 6.5, 7.5, 10.5, 13.5, 14.5)
  tl <- te$table |> filter(sigma_source == "sigma(tau) model", L %in% focus) |>
    select(stage, L, err, se, n_games) |> arrange(stage, L)
  mae <- te$rows |> group_by(stage) |>
    summarise(mae_model = mean(abs(err_model)), mae_ladder = mean(abs(err_oracle)),
              bias_model = mean(err_model), .groups = "drop")
  keys <- NULL
  if (!is.null(hk)) {
    keys <- full_join(hk$table |> select(k, history = excess),
                      kk |> select(k, kalshi = excess), by = "k") |>
      filter(k %in% c(-7, -3, 1, 2, 3, 4, 7, 10, 14)) |>
      mutate(across(c(history, kalshi), ~ round(100 * .x, 2)))
  }
  okr <- filter(report, clock_ok)
  list(games = nrow(report), clock_ok = sum(report$clock_ok),
       offset_min = c(median = median(okr$offset_sec - okr$tz_shift_sec) / 60,
                      at_bound = sum(okr$offset_at_bound, na.rm = TRUE),
                      tz_fixed = sum(okr$tz_shift_sec != 0, na.rm = TRUE)),
       status = table(report$status), sigma = sf$ci,
       rss = c(free_beta = sf$rss, beta_1 = sf$rss_beta1),
       halftime_ratio = sf$halftime_ratio, transfer_focus = tl, transfer_mae = mae,
       key_numbers_cents = keys)
}

print_stage2 <- function(s) {
  cat("\n== Stage 2 summary ==\n")
  cat(sprintf("Games with clock: %d of %d (median fine offset %.1f min; %d at search bound; %d timezone-corrected)\n",
              s$clock_ok, s$games, s$offset_min[["median"]], as.integer(s$offset_min[["at_bound"]]),
              as.integer(s$offset_min[["tz_fixed"]])))
  print(s$status)
  cat("\nsigma(tau) = sqrt((a + b*S)^2 * tau^beta + c^2):\n"); print(s$sigma, digits = 3)
  cat(sprintf("RSS free beta %.2f vs beta = 1: %.2f\n", s$rss[1], s$rss[2]))
  cat(sprintf("Halftime sigma / pregame sigma: %.3f (Brownian: 0.707)\n", s$halftime_ratio))
  cat("\nSingle-line moneyline error, sigma(tau) model (points of win prob, + = overprices favorite):\n")
  print(s$transfer_focus, n = 50)
  cat("\nMean absolute error by stage:\n"); print(s$transfer_mae)
  if (!is.null(s$key_numbers_cents)) {
    cat("\nExcess probability at margin k over a normal (cents): history vs Kalshi pregame\n")
    print(s$key_numbers_cents)
  }
}
