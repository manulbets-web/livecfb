# history.R
# Historical game states from CFBD drives + closing lines.
#
# For every game: closing spread S (favorite's points, >= 0), final margin M
# (favorite's, includes overtime), whether it went to OT, the regulation
# margin (0 if OT), closing moneylines.
# For every regulation drive start (plus one pregame state per game):
#   tau = share of regulation left, c = favorite's current margin,
#   R   = regulation margin still to come (regulation final margin - c).

suppressPackageStartupMessages({ library(dplyr); library(purrr) })

#' @param drives output of cfbd_drives() for one or more seasons
#' @param lines  output of cfbd_lines() for the same seasons
build_history <- function(drives, lines) {
  g <- lines |>
    filter(is.finite(spread), is.finite(home_score), is.finite(away_score),
           home_score != away_score) |>
    mutate(home_fav = spread <= 0, S = abs(spread),
           M = if_else(home_fav, home_score - away_score, away_score - home_score),
           fav_ml = if_else(home_fav, home_ml, away_ml),
           dog_ml = if_else(home_fav, away_ml, home_ml)) |>
    distinct(cfbd_id, .keep_all = TRUE)

  d <- drives |>
    filter(game_id %in% g$cfbd_id, is.finite(start_period)) |>
    inner_join(select(g, cfbd_id, home_fav), by = c(game_id = "cfbd_id")) |>
    mutate(home_s = if_else(is_home_offense, start_off, start_def),
           away_s = if_else(is_home_offense, start_def, start_off),
           c = if_else(home_fav, home_s - away_s, away_s - home_s),
           rem = if_else(start_period <= 4,
                         (4 - start_period) * 900 + 60 * coalesce(start_min, 0) + coalesce(start_sec, 0), 0),
           tau = pmin(1, pmax(0, rem / 3600))) |>
    arrange(game_id, start_period, desc(rem), drive_number)

  gi <- d |>
    group_by(game_id) |>
    summarise(n_drives = n(),
              ot = any(start_period >= 5),
              ot_start_margin = { i <- which(start_period >= 5); if (length(i)) c[i[1]] else NA_real_ },
              last_reg_c = { i <- which(start_period <= 4 & is.finite(c)); if (length(i)) c[max(i)] else NA_real_ },
              .groups = "drop")

  g <- g |>
    inner_join(gi, by = c(cfbd_id = "game_id")) |>
    mutate(reg_margin = if_else(ot, 0, M),
           ot_margin  = if_else(ot, M, NA_real_),
           # consistency: OT games must start OT tied; the last regulation drive
           # can't move the margin by more than one score (allow 9)
           consistent = n_drives >= 12 & is.finite(last_reg_c) &
             abs(reg_margin - last_reg_c) <= 9 &
             (!ot | coalesce(ot_start_margin, 99) == 0))
  dropped <- sum(!g$consistent)
  g <- filter(g, consistent)

  states <- bind_rows(
    g |> transmute(game_id = cfbd_id, season, S, tau = 1, c = 0, R = reg_margin, pregame = TRUE),
    d |>
      filter(start_period <= 4, is.finite(c), tau < 0.995) |>
      inner_join(select(g, cfbd_id, season, S, reg_margin), by = c(game_id = "cfbd_id")) |>
      transmute(game_id, season, S, tau, c, R = reg_margin - c, pregame = FALSE)
  )
  list(games = g, states = states, n_dropped = dropped)
}

#' Pull drives + lines for a set of seasons (cached) and build the history.
pull_history <- function(years, cache_dir = "cache/cfbd") {
  types <- c("regular", "postseason")
  lines <- map_dfr(years, function(y) map_dfr(types, function(st) cfbd_lines(y, st, cache_dir = cache_dir)))
  drives <- map_dfr(years, function(y) map_dfr(types, function(st) {
    message(sprintf("  drives %d %s", y, st))
    cfbd_drives(y, st, cache_dir = cache_dir)
  }))
  build_history(drives, lines)
}
