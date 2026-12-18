# universe.R
# Every Kalshi CFB game with a spread ladder: pull, fit, clock, outcome.
# Built to scale to ~1,000+ games:
#   - one game at a time, so memory stays flat; per-game fits are cached, so an
#     interrupted run resumes where it stopped
#   - settled markets go straight to Kalshi's historical endpoint
#   - play-by-play comes one WEEK at a time from CFBD (~35 calls in total; FCS
#     weeks are fetched separately, only where FCS-vs-FCS games are missing)
#   - outcomes come from the settled Kalshi winner markets themselves
#   - games whose ladder is too thin to align the clock to the market use the
#     CFBD wallclock as is (it needed no correction on any market-aligned game)

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr) })

default_cfg_u <- function() list(
  since                 = "2025-08-01",   # first settlement date (UTC)
  until                 = NA,             # optional last settlement date
  min_strikes           = 8,
  min_spread_volume     = 0,
  window_hours          = 7,
  max_games             = Inf,            # e.g. 200 for a first pass
  kalshi_rate           = 15,             # requests/second (basic tier allows 20 reads/s)
  listing_max_age_hours = 12,             # ignored when "pull" isn't among the steps
  fallback_clock        = TRUE,           # wallclock-only clock for thin ladders (see pipeline2.R)
  cache_dir             = "cache",
  out_dir               = "out_universe"
)

.kalshi_listing <- function(cd, max_age_hours) {
  f <- file.path(cd, "kalshi_listing.rds")
  if (file.exists(f) && as.numeric(difftime(Sys.time(), file.mtime(f), units = "hours")) < max_age_hours) {
    out <- readRDS(f)
  } else {
    message("Listing settled Kalshi CFB markets (spread + winner)...")
    out <- list(spread = list_series_markets(SERIES_SPREAD) |> parse_spread_markets(),
                winner = list_series_markets(SERIES_GAME) |> parse_winner_markets())
    dir.create(cd, showWarnings = FALSE, recursive = TRUE)
    saveRDS(out, f)
  }
  out$winner <- .align_winner_keys(out$spread, out$winner)
  out
}

#' A game's spread and winner events normally share a key ("26OCT24TCUKSU"). If
#' a winner event's key differs, match it to the spread event with the same two
#' team codes and a date within a day. From mid-October 2026 Kalshi dated many
#' winner events a day before their spread events ("26OCT23..." vs "26OCT24..."),
#' which dropped about 70 games from the first full run.
.align_winner_keys <- function(spread, winner) {
  sig <- function(df) df |> filter(!is.na(team_code), nzchar(team_code)) |> group_by(game_key) |>
    summarise(sig = paste(sort(unique(team_code)), collapse = "/"), date = key_date(first(game_key)), .groups = "drop")
  ss <- sig(spread); ws <- sig(winner)
  m <- inner_join(filter(ws, !game_key %in% ss$game_key), filter(ss, !game_key %in% ws$game_key),
                  by = "sig", suffix = c("_w", "_s"), relationship = "many-to-many") |>
    filter(abs(as.numeric(date_w - date_s)) <= 1) |>
    group_by(game_key_w) |> filter(n() == 1) |> group_by(game_key_s) |> filter(n() == 1) |> ungroup()   # unambiguous only
  if (nrow(m)) {
    message(sprintf("  %d winner events re-keyed to their spread event (same teams, dates within a day; %d with a different date)",
                    nrow(m), sum(m$date_w != m$date_s)))
    winner <- mutate(winner, game_key = coalesce(m$game_key_s[match(game_key, m$game_key_w)], game_key))
  }
  winner
}

#' Where games drop out between the Kalshi listing and the analysis, by week
#' (labelled by the week's Saturday). Few events in a week means a gap in the
#' listing, not thin markets.
universe_coverage <- function(lst, games, report = NULL) {
  sp <- lst$spread |> group_by(game_key) |>
    summarise(strikes = n(), spread_tier = paste(sort(unique(tier)), collapse = "+"), .groups = "drop")
  wn <- lst$winner |> group_by(game_key) |>
    summarise(winner_tier = paste(sort(unique(tier)), collapse = "+"), .groups = "drop")
  x <- full_join(sp, wn, by = "game_key") |>
    mutate(date = key_date(game_key),
           week_of = date + ((8L - as.integer(format(date, "%u"))) %% 7L) - 2L,   # that week's Saturday (Mon-Sun)
           has_spread = !is.na(strikes), has_winner = !is.na(winner_tier),
           indexed = game_key %in% games$game_key)
  if (!is.null(report)) x <- left_join(x, select(report, game_key, clock_ok), by = "game_key")
  x |> filter(is.finite(date)) |> group_by(week_of) |>
    summarise(winner = sum(has_winner), spread = sum(has_spread),
              spread_8plus = sum(strikes >= 8, na.rm = TRUE),
              spread_only = sum(has_spread & !has_winner),
              winner_only = sum(has_winner & !has_spread),
              analysed = sum(indexed),
              clock_ok = if ("clock_ok" %in% names(x)) sum(clock_ok %in% TRUE) else NA_integer_,
              tier = paste(sort(unique(na.omit(c(spread_tier, winner_tier)))), collapse = ","),
              .groups = "drop") |>
    arrange(week_of)
}

.game_fits <- function(gk, raw, ref_team, s1cfg, fit_dir) {
  f <- file.path(fit_dir, paste0(gk, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  fits <- NULL
  if (!is.null(raw) && nrow(raw) > 0) {
    grid <- to_minute_grid(raw, max_stale_min = s1cfg$max_stale_min)
    prep <- prep_ladder(grid, tibble(game_key = gk, ref_team = ref_team), max_ba = s1cfg$max_ba,
                        p_lo = s1cfg$p_range[1], p_hi = s1cfg$p_range[2])
    fits <- stage1_raw_fits(prep)
  }
  saveRDS(fits, f)
  fits
}

#' Outcome for each game from the settled winner markets: 1 if the stage-1
#' reference team won.
kalshi_outcomes <- function(winner_mk, games) {
  winner_mk |>
    inner_join(select(games, game_key, ref_team), by = "game_key") |>
    filter(team_code == ref_team, result %in% c("yes", "no")) |>
    distinct(game_key, .keep_all = TRUE) |>
    transmute(game_key, win = as.numeric(result == "yes"))
}

#' Steps: "pull" (Kalshi candles + per-game fits), "clock" (CFBD join), "efficiency".
run_universe <- function(cfg = default_cfg_u(), s1cfg = default_cfg(), cfg2 = default_cfg2(),
                         steps = c("pull", "clock", "efficiency")) {
  od <- cfg$out_dir; cd <- cfg$cache_dir; fit_dir <- file.path(cd, "fits_v1")
  dir.create(od, showWarnings = FALSE, recursive = TRUE)
  dir.create(fit_dir, showWarnings = FALSE, recursive = TRUE)
  old <- options(cfbml.kalshi_rate = cfg$kalshi_rate, cfbml.quiet_pull = TRUE)
  on.exit(options(old), add = TRUE)

  cfg2$fallback_clock <- cfg$fallback_clock
  # Without "pull", keep the listing the fits were made from, however old.
  lst <- .kalshi_listing(cd, if ("pull" %in% steps) cfg$listing_max_age_hours else Inf)
  games <- build_game_index(lst$spread, lst$winner, min_strikes = cfg$min_strikes,
                            min_spread_volume = cfg$min_spread_volume,
                            window_hours = cfg$window_hours) |>
    filter(end_ts >= as.numeric(as.POSIXct(cfg$since, tz = "UTC")),
           is.na(cfg$until) | end_ts <= as.numeric(as.POSIXct(cfg$until, tz = "UTC")) + 86400) |>
    arrange(desc(spread_volume)) |>
    head(cfg$max_games)
  winner_vol <- lst$winner |> group_by(game_key) |>
    summarise(winner_volume = sum(volume, na.rm = TRUE), .groups = "drop")
  games <- left_join(games, winner_vol, by = "game_key")
  write_csv(games, file.path(od, "universe_games.csv"))
  message(sprintf("%d games with a spread ladder of %d+ strikes since %s", nrow(games),
                  cfg$min_strikes, cfg$since))
  since_d <- as.Date(cfg$since)
  cov <- universe_coverage(lst, games) |> filter(week_of >= since_d)
  write_csv(cov, file.path(od, "universe_coverage.csv"))
  message("Kalshi events listed per week (week of the Saturday shown; spread_only/winner_only = one series missing):")
  ow <- options(width = max(getOption("width"), 120))
  print(as.data.frame(select(cov, -clock_ok)), row.names = FALSE)
  options(ow)

  s1_file <- file.path(od, "universe_stage1.rds")
  if ("pull" %in% steps) {
    t0 <- Sys.time(); fits <- vector("list", nrow(games)); fails <- character()
    for (i in seq_len(nrow(games))) {
      g <- games[i, ]
      fits[[i]] <- tryCatch({
        f <- file.path(fit_dir, paste0(g$game_key, ".rds"))
        if (file.exists(f)) readRDS(f) else {
          raw <- pull_game(g, lst$spread, lst$winner, cd)
          .game_fits(g$game_key, raw, g$ref_team, s1cfg, fit_dir)
        }
      }, error = function(e) { fails <<- c(fails, g$game_key); NULL })
      if (i %% 25 == 0 || i == nrow(games)) {
        el <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
        message(sprintf("  %d/%d games  (%.1f min elapsed, ~%.0f min left)", i, nrow(games), el,
                        el / i * (nrow(games) - i)))
      }
    }
    if (length(fails)) message(sprintf("  %d games failed and were skipped: %s", length(fails),
                                       paste(head(fails, 10), collapse = ", ")))
    raw_fits <- bind_rows(fits)
    s1 <- stage1_finalize(raw_fits, min_z_range = s1cfg$min_z_range, sigma_range = s1cfg$sigma_range,
                          max_rel_se = s1cfg$max_rel_se, step_mult = s1cfg$step_mult) |>
      add_time()
    saveRDS(s1, s1_file)
    message(sprintf("Stage 1: %d games, %d snapshots (%.0f%% ok)", n_distinct(s1$game_key), nrow(s1),
                    100 * mean(s1$ok)))
  }
  if (!file.exists(s1_file)) stop("No Kalshi pull found in ", od, "; run with steps = c(\"pull\", \"clock\", \"efficiency\") first")
  s1 <- readRDS(s1_file)

  snap_file <- file.path(od, "universe_snapshots.rds")
  if ("clock" %in% steps) {
    cfbd_cache <- file.path(cd, "cfbd")
    kteams <- lst$winner |>
      filter(game_key %in% games$game_key) |>
      transmute(game_key, team_code, team_name = coalesce(yes_sub_title, title), result) |>
      distinct(game_key, team_code, .keep_all = TRUE)
    seasons <- sort(unique(season_of(key_date(games$game_key))))
    cur <- season_of(Sys.Date())
    message("CFBD: games for seasons ", paste(seasons, collapse = ", "), "...")
    cg <- map_dfr(seasons, function(s) map_dfr(c("regular", "postseason"), function(st)
      cfbd_games(s, st, max_age_hours = if (s >= cur) 12 else Inf, cache_dir = cfbd_cache)))
    teams <- cfbd_teams(cache_dir = cfbd_cache)
    m <- match_games(kteams, cg, teams, min_score = cfg2$min_match_score) |>
      left_join(select(games, game_key, ref_team), by = "game_key") |>
      mutate(ref_is_home = case_when(ref_team == home_code ~ TRUE,
                                     ref_team == away_code ~ FALSE, TRUE ~ NA))
    fetch_weeks <- function(wk, cls) map_dfr(seq_len(nrow(wk)), function(i) {
      # a week cached before its last game was played (plus 36 h) is fetched again
      done <- as.numeric(as.POSIXct(wk$last_date[i] + 1, tz = "UTC")) + 36 * 3600
      age_ok <- (as.numeric(Sys.time()) - done) / 3600
      tryCatch(cfbd_plays_week(wk$season[i], wk$week[i], wk$season_type[i], classification = cls,
                               cache_dir = cfbd_cache, max_age_hours = max(age_ok, 0)),
               error = function(e) { message("  week failed: ", conditionMessage(e)); NULL })
    })
    wk <- m |> filter(is.finite(cfbd_id)) |> group_by(season, week, season_type) |>
      summarise(last_date = max(key_date(game_key)), .groups = "drop") |> arrange(season, season_type, week)
    message(sprintf("CFBD: play-by-play for %d weeks...", nrow(wk)))
    plays <- fetch_weeks(wk, "fbs")
    fbs_ids <- unique(plays$game_id)
    # FCS-vs-FCS games aren't in the FBS response
    wk2 <- m |> filter(is.finite(cfbd_id), !cfbd_id %in% fbs_ids) |> group_by(season, week, season_type) |>
      summarise(last_date = max(key_date(game_key)), .groups = "drop") |> arrange(season, season_type, week)
    if (nrow(wk2)) {
      message(sprintf("CFBD: FCS play-by-play for %d weeks...", nrow(wk2)))
      pf <- fetch_weeks(wk2, "fcs")
      if (nrow(pf)) plays <- bind_rows(plays, filter(pf, !game_id %in% fbs_ids))
    }
    m <- m |> mutate(
      division = case_when(
        home_class %in% "fbs" & away_class %in% "fbs" ~ "FBS vs FBS",
        home_class %in% "fbs" | away_class %in% "fbs" ~ "FBS vs FCS",
        !is.na(home_class) | !is.na(away_class)       ~ "FCS vs FCS",
        cfbd_id %in% fbs_ids                         ~ "involves FBS",
        cfbd_id %in% plays$game_id                   ~ "FCS vs FCS",
        TRUE                                         ~ NA_character_))
    by_game <- if (nrow(plays)) split(plays, plays$game_id) else list()
    message("Aligning clocks...")
    s1_by <- split(s1, s1$game_key)
    res <- map(seq_len(nrow(m)), function(i) {
      p <- by_game[[as.character(m$cfbd_id[i])]] %||% plays[0, ]
      .clock_one(m[i, ], s1_by[[m$game_key[i]]] %||% s1[0, ], cfg2, cfbd_cache, plays = p)
    })
    report <- map_dfr(res, "row") |>
      left_join(select(m, game_key, season, division), by = "game_key")
    missing <- setdiff(games$game_key, report$game_key)
    if (length(missing)) report <- bind_rows(report, tibble(game_key = missing, clock_ok = FALSE,
                                                           status = "no Kalshi winner market listed"))
    snap <- bind_rows(map(res, "snap"))
    snap <- bind_rows(snap, s1 |> filter(!game_key %in% snap$game_key) |> mutate(clock_ok = FALSE))
    saveRDS(snap, snap_file)
    write_csv(report, file.path(od, "universe_clock_report.csv"))
    write_csv(universe_coverage(lst, games, report) |> filter(week_of >= since_d),
              file.path(od, "universe_coverage.csv"))
    message(sprintf("Clock joined for %d of %d games (%d aligned to the market, %d wallclock only)",
                    sum(report$clock_ok, na.rm = TRUE), nrow(report), sum(report$clock_src %in% "aligned"),
                    sum(report$clock_src %in% "fallback")))
    st <- sub("^market and scoreboard disagree.*", "market and scoreboard disagree", report$status)
    st <- sub("^too little in-game market data \\(.*", "too little in-game market data", st)
    tb <- sort(table(st), decreasing = TRUE)
    print(data.frame(status = names(tb), games = as.integer(tb)), row.names = FALSE)
    if ("division" %in% names(report)) {
      dv <- report |> group_by(division) |>
        summarise(games = n(), clock_ok = sum(clock_ok %in% TRUE), wallclock_only = sum(clock_src %in% "fallback"),
                  .groups = "drop")
      print(as.data.frame(dv), row.names = FALSE)
    }
  }

  if ("efficiency" %in% steps) {
    snap <- readRDS(snap_file)
    outcomes <- kalshi_outcomes(lst$winner, games)
    vol <- games |> select(game_key, spread_volume, winner_volume)
    rep_file <- file.path(od, "universe_clock_report.csv")
    gi <- if (file.exists(rep_file)) {
      read_csv(rep_file, show_col_types = FALSE) |> select(any_of(c("game_key", "clock_src", "season", "division")))
    } else NULL
    eff <- run_efficiency_universe(snap, outcomes, vol, od, game_info = gi)
    return(invisible(list(games = games, efficiency = eff)))
  }
  invisible(list(games = games))
}
