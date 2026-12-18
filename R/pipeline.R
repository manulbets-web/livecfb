# pipeline.R
# End-to-end stage 1: list markets -> pull candles -> minute grid -> probit fits
# -> snapshot table + diagnostics PDF. Called by run_stage1_kalshi.R.

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(ggplot2) })

default_cfg <- function() list(
  since             = "2025-08-01",  # first settlement date to include (UTC)
  max_games         = 40,            # start small; raise once the plots look sane
  min_strikes       = 8,             # ladder must have at least this many strikes
  min_spread_volume = 0,             # total contracts across the ladder; raise to drop thin games
  window_hours      = 7,             # candle window ending at settlement
  max_stale_min     = 2,             # carry quotes forward at most this many minutes
  max_ba            = 0.06,          # max bid-ask (dollars) for a usable strike
  p_range           = c(0.05, 0.95), # usable strike prices
  kickoffs_csv      = NULL,          # optional CSV: game_key, kickoff_utc ("2026-10-31 18:00:00")
  min_usable        = 500,           # fewer usable quotes than this -> relocate game by volume
  # fit-quality filters (see run_stage1 docs)
  min_z_range       = 0.5,           # usable strikes must span this much in probit units
  sigma_range       = c(1, 30),      # plausible sigma (points)
  max_rel_se        = 0.5,           # max sigma_se / sigma
  step_mult         = 10,            # chi2_red above step_mult x median -> "step" (collapsed ladder)
  cache_dir         = "cache",
  out_dir           = "out"
)

run_pipeline <- function(cfg = default_cfg()) {
  dir.create(cfg$out_dir, showWarnings = FALSE, recursive = TRUE)

  message("Listing settled markets...")
  spread_mk <- list_series_markets(SERIES_SPREAD) |> parse_spread_markets()
  winner_mk <- list_series_markets(SERIES_GAME)   |> parse_winner_markets()
  message(sprintf("  %d spread markets, %d winner markets", nrow(spread_mk), nrow(winner_mk)))

  games <- build_game_index(spread_mk, winner_mk,
                            min_strikes = cfg$min_strikes,
                            min_spread_volume = cfg$min_spread_volume,
                            window_hours = cfg$window_hours) |>
    filter(end_ts >= as.numeric(as.POSIXct(cfg$since, tz = "UTC"))) |>
    arrange(desc(spread_volume)) |>
    head(cfg$max_games)
  message(sprintf("  %d games selected (highest ladder volume first)", nrow(games)))
  if (nrow(games) == 0) stop("No games passed the filters; loosen min_strikes / since.")
  write_csv(games, file.path(cfg$out_dir, "games_index.csv"))

  raw <- map_dfr(seq_len(nrow(games)), function(i) {
    g <- games[i, ]
    message(sprintf("  [%d/%d] %s", i, nrow(games), g$game_key))
    tryCatch(pull_game(g, spread_mk, winner_mk, cfg$cache_dir, min_usable = cfg$min_usable),
             error = function(e) { message("    skipped: ", conditionMessage(e)); NULL })
  })
  if (!"window_source" %in% names(raw)) raw$window_source <- NA_character_
  pull_report <- raw |>
    group_by(game_key) |>
    summarise(candles = n(),
              usable_quotes = sum(is.finite(bid) & is.finite(ask) & bid > 0 & ask < 1 & ask >= bid),
              window_source = dplyr::first(window_source),
              .groups = "drop")
  grid <- to_minute_grid(raw, max_stale_min = cfg$max_stale_min)

  prep <- prep_ladder(grid, select(games, game_key, ref_team),
                      max_ba = cfg$max_ba, p_lo = cfg$p_range[1], p_hi = cfg$p_range[2])
  s1 <- run_stage1(prep, min_z_range = cfg$min_z_range, sigma_range = cfg$sigma_range,
                   max_rel_se = cfg$max_rel_se, step_mult = cfg$step_mult)

  kick <- NULL
  if (!is.null(cfg$kickoffs_csv)) {
    kick <- read_csv(cfg$kickoffs_csv, show_col_types = FALSE) |>
      mutate(kickoff_ts = as.numeric(as.POSIXct(kickoff_utc, tz = "UTC"))) |>
      select(game_key, kickoff_ts)
  }
  s1 <- add_time(s1, kick)
  write_csv(s1, file.path(cfg$out_dir, "stage1_snapshots.csv"))

  # per-game report: what was pulled and how much survived each filter
  game_report <- games |>
    select(game_key, ref_team, n_strikes, spread_volume) |>
    left_join(pull_report, by = "game_key") |>
    left_join(s1 |> count(game_key, flag) |>
                tidyr::pivot_wider(names_from = flag, values_from = n, values_fill = 0),
              by = "game_key") |>
    mutate(across(where(is.numeric), ~ coalesce(.x, 0)))
  if (!"ok" %in% names(game_report)) game_report$ok <- 0
  write_csv(game_report, file.path(cfg$out_dir, "game_report.csv"))
  no_fit <- filter(game_report, ok == 0)
  if (nrow(no_fit) > 0) {
    message(sprintf("%d games produced no usable fits (details in game_report.csv):", nrow(no_fit)))
    for (i in seq_len(nrow(no_fit))) {
      message(sprintf("  %s: %d candles, %d usable quotes, window: %s", no_fit$game_key[i],
                      as.integer(no_fit$candles[i]), as.integer(no_fit$usable_quotes[i]),
                      coalesce(no_fit$window_source[i], "none")))
    }
  }

  summ <- summarise_stage1(s1)
  print(summ)
  pdf(file.path(cfg$out_dir, "stage1_diagnostics.pdf"), width = 10, height = 7)
  print(plot_sigma_by_game(s1))
  print(plot_sigma_pooled(s1))
  print(plot_W_check(s1))
  print(plot_key_numbers(prep, s1))
  print(plot_flags(s1))
  top <- s1 |> filter(ok) |> count(game_key, sort = TRUE) |> head(3) |> pull(game_key)
  for (gk in top) print(plot_probit_game(prep, s1, gk))
  invisible(dev.off())
  message("Wrote stage1_snapshots.csv, game_report.csv and stage1_diagnostics.pdf to ", cfg$out_dir)
  invisible(list(games = games, prep = prep, s1 = s1, summary = summ, game_report = game_report))
}
