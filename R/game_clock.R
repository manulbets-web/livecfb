# game_clock.R
# Join Kalshi minutes to the real game clock.
#   1. match each Kalshi game key to a CFBD game (date + team names/abbreviations),
#      validated against the Kalshi winner-market result
#   2. turn CFBD plays into a (wall time -> game seconds remaining) table and a
#      list of scoring events
#   3. align CFBD wall time to Kalshi time using the market itself: at the right
#      offset, mu_hat jumps by about the points scored at every scoring play
#   4. give every stage-1 snapshot tau, phase, period and the current margin

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(tidyr) })

# ---------------------------------------------------------------------------
# 1. Matching
# ---------------------------------------------------------------------------

.MONTHS <- c(JAN = 1, FEB = 2, MAR = 3, APR = 4, MAY = 5, JUN = 6,
             JUL = 7, AUG = 8, SEP = 9, OCT = 10, NOV = 11, DEC = 12)

#' "26SEP07SMUFSU" -> as.Date("2026-09-07") (Kalshi keys use the US Eastern date)
key_date <- function(game_key) {
  yy <- as.integer(substr(game_key, 1, 2))
  mm <- .MONTHS[substr(game_key, 3, 5)]
  dd <- as.integer(substr(game_key, 6, 7))
  as.Date(sprintf("%04d-%02d-%02d", 2000L + yy, mm, dd))
}

#' College football season of a date (January bowls belong to the prior season).
season_of <- function(d) {
  y <- as.integer(format(d, "%Y")); m <- as.integer(format(d, "%m"))
  ifelse(m >= 7, y, y - 1L)
}

norm_name <- function(x) {
  x <- tolower(ifelse(is.na(x), "", x))
  x <- gsub("&", " and ", x, fixed = TRUE)
  x <- gsub("\\bst\\.?(?=\\s|$|\\))", "state", x, perl = TRUE)
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

name_sim <- function(a, b) {
  if (!nzchar(a) || !nzchar(b)) return(0)
  if (a == b) return(1)
  A <- strsplit(a, " ")[[1]]; B <- strsplit(b, " ")[[1]]
  i <- length(intersect(A, B))
  max(i / length(union(A, B)), 0.9 * i / min(length(A), length(B)))
}

#' Normalized names and abbreviation per school, built once (fast matching at scale).
.team_index <- function(teams) {
  if (!is.null(attr(teams, "team_index"))) return(attr(teams, "team_index"))
  idx <- new.env(hash = TRUE)
  for (i in seq_len(nrow(teams))) {
    s <- teams$school[i]
    if (is.na(s) || exists(s, envir = idx, inherits = FALSE)) next
    assign(s, list(names = unique(norm_name(c(s, unlist(teams$alt_names[[i]])))),
                   abbr = toupper(teams$abbreviation[i])), envir = idx)
  }
  idx
}

#' Similarity of one Kalshi team (name + code) to one CFBD school (0..1).
team_sim <- function(k_name, k_code, school, teams, idx = NULL) {
  if (is.null(idx)) idx <- .team_index(teams)
  e <- if (!is.na(school) && exists(school, envir = idx, inherits = FALSE)) get(school, envir = idx) else
    list(names = norm_name(school), abbr = NA_character_)
  kn <- norm_name(k_name)
  s <- max(vapply(e$names, function(cn) name_sim(kn, cn), numeric(1)), 0)
  abbr_hit <- !is.na(e$abbr) && !is.na(k_code) && e$abbr == toupper(k_code)
  max(s, if (abbr_hit) 1 else 0)
}

#' Match Kalshi games to CFBD games.
#' @param kteams tibble(game_key, team_code, team_name, result) from the winner markets
#' @param cgames output of cfbd_games() (any number of seasons bound together)
#' @return one row per game_key with cfbd_id, home/away codes, match score, result check
match_games <- function(kteams, cgames, teams, min_score = 1.2, min_gap = 0.3) {
  cgames <- cgames |>
    mutate(et_date = as.Date(as.POSIXct(start_ts, origin = "1970-01-01", tz = "UTC"),
                             tz = "America/New_York"))
  idx <- .team_index(teams)
  map_dfr(split(kteams, kteams$game_key), function(kg) {
    gk <- kg$game_key[1]
    d  <- key_date(gk)
    cand <- filter(cgames, abs(as.numeric(et_date - d)) <= 1)
    base <- tibble(game_key = gk, cfbd_id = NA_real_, match_score = 0, match_gap = NA_real_,
                   start_ts = NA_real_, start_tbd = NA,
                   home_team = NA_character_, away_team = NA_character_,
                   home_code = NA_character_, away_code = NA_character_,
                   season = NA_real_, week = NA_real_, season_type = NA_character_,
                   home_points = NA_real_, away_points = NA_real_, result_ok = NA,
                   home_class = NA_character_, away_class = NA_character_)
    if (nrow(cand) == 0 || nrow(kg) == 0) return(base)
    k1 <- kg[1, ]; k2 <- if (nrow(kg) >= 2) kg[2, ] else NULL
    sc <- map_dfr(seq_len(nrow(cand)), function(i) {
      c <- cand[i, ]
      s1h <- team_sim(k1$team_name, k1$team_code, c$home_team, teams, idx)
      s1a <- team_sim(k1$team_name, k1$team_code, c$away_team, teams, idx)
      if (is.null(k2)) {
        return(tibble(i = i, score = max(s1h, s1a), k1_home = s1h >= s1a))
      }
      s2h <- team_sim(k2$team_name, k2$team_code, c$home_team, teams, idx)
      s2a <- team_sim(k2$team_name, k2$team_code, c$away_team, teams, idx)
      tibble(i = i, score = max(s1h + s2a, s1a + s2h), k1_home = (s1h + s2a) >= (s1a + s2h))
    }) |> arrange(desc(score))
    best <- sc[1, ]
    gap  <- if (nrow(sc) > 1) best$score - sc$score[2] else Inf
    if (best$score < min_score || gap < min_gap) {
      return(mutate(base, match_score = best$score, match_gap = gap))
    }
    c <- cand[best$i, ]
    home_code <- if (best$k1_home) k1$team_code else (k2$team_code %||% NA_character_)
    away_code <- if (best$k1_home) (k2$team_code %||% NA_character_) else k1$team_code
    # result check: Kalshi winner market vs CFBD final score
    k_winner <- kg$team_code[which(kg$result == "yes")]
    c_winner <- if (is.finite(c$home_points) && is.finite(c$away_points) && c$home_points != c$away_points) {
      if (c$home_points > c$away_points) home_code else away_code
    } else NA_character_
    result_ok <- if (length(k_winner) == 1 && !is.na(c_winner)) k_winner == c_winner else NA
    tibble(game_key = gk, cfbd_id = c$cfbd_id, match_score = best$score, match_gap = gap,
           start_ts = c$start_ts, start_tbd = c$start_tbd %||% NA,
           home_team = c$home_team, away_team = c$away_team,
           home_code = home_code, away_code = away_code,
           season = c$season, week = c$week, season_type = c$season_type,
           home_points = c$home_points, away_points = c$away_points, result_ok = result_ok,
           home_class = if ("home_class" %in% names(c)) c$home_class else NA_character_,
           away_class = if ("away_class" %in% names(c)) c$away_class else NA_character_)
  })
}

# ---------------------------------------------------------------------------
# 2. Plays -> clock table + scoring events
# ---------------------------------------------------------------------------

#' @param ref_is_home TRUE if the stage-1 reference team is the CFBD home team
build_clock <- function(plays, ref_is_home) {
  empty <- list(clock = tibble(wall = numeric(), rem = numeric(), period = numeric(),
                               ref_margin = numeric()),
                events = tibble(t = numeric(), delta = numeric()),
                coverage = 0, n_plays = nrow(plays))
  if (nrow(plays) == 0) return(empty)
  p <- plays |>
    filter(is.finite(period), period >= 1, period <= 10) |>
    mutate(wall = parse_iso(wallclock),
           rem  = if_else(period <= 4, (4 - period) * 900 + 60 * coalesce(clock_min, 0) +
                            coalesce(clock_sec, 0), 0),
           home_score = if_else(offense == home, offense_score, defense_score),
           away_score = if_else(offense == home, defense_score, offense_score),
           ref_margin = if (ref_is_home) home_score - away_score else away_score - home_score) |>
    arrange(period, desc(rem), coalesce(drive_number, 0), coalesce(play_number, 0), play_id)
  coverage <- mean(is.finite(p$wall))
  # keep plays whose wall time moves forward (drop logging glitches)
  pw <- filter(p, is.finite(wall))
  if (nrow(pw) >= 2) {
    keep <- logical(nrow(pw)); last <- -Inf
    for (i in seq_len(nrow(pw))) {
      if (pw$wall[i] >= last && (is.infinite(last) || pw$wall[i] - last < 3 * 3600)) {
        keep[i] <- TRUE; last <- pw$wall[i]
      }
    }
    pw <- pw[keep, ]
  }
  # scoring events: changes in the reference-team margin. A TD and its PAT /
  # 2-pt try (same team, within 2 minutes) are merged into one event.
  sc <- pw |> filter(is.finite(ref_margin)) |>
    mutate(d = ref_margin - lag(ref_margin)) |> filter(is.finite(d), d != 0)
  ev <- tibble(t = numeric(), delta = numeric())
  if (nrow(sc)) {
    new_grp <- c(TRUE, diff(sc$wall) > 120 | sign(sc$d[-1]) != sign(sc$d[-nrow(sc)]) |
                   abs(sc$d[-1]) > 2)
    ev <- sc |> mutate(g = cumsum(new_grp)) |> group_by(g) |>
      summarise(t = first(wall), delta = sum(d), .groups = "drop") |>
      filter(abs(delta) >= 2) |> select(t, delta)
  }
  list(clock = pw |> select(wall, rem, period, ref_margin),
       events = ev, coverage = coverage, n_plays = nrow(p))
}

# ---------------------------------------------------------------------------
# 3. Alignment: CFBD wall time + offset = Kalshi time
#
# v0.4: CFBD wallclock turned out accurate to a couple of minutes on real
# games (best offsets clustered at -2 min, IQR -3 to -1). Matching single
# scores to mu_hat jumps was the weak link, because the market prices a score
# in during the drive. So:
#   - hour-level timezone errors are caught by comparing the first play with
#     CFBD's scheduled kickoff;
#   - the fine offset is searched only within +-10 min, scoring the whole game:
#     mu_hat should track (current margin + pregame spread x tau).
# ---------------------------------------------------------------------------

#' Whole-hour correction when the first play is hours away from the scheduled kickoff.
tz_correction <- function(first_wall, start_ts, start_tbd = FALSE, tol = 1800) {
  if (!is.finite(first_wall) || !is.finite(start_ts) || isTRUE(start_tbd)) return(0)
  dd <- start_ts - first_wall
  h <- round(dd / 3600)
  if (abs(h) >= 1 && abs(h) <= 6 && abs(dd - h * 3600) < tol) h * 3600 else 0
}

.clock_at <- function(clk, ts, o) {
  cl <- clk$clock
  t <- ts - o
  wu <- cl |> group_by(wall) |> summarise(rem = mean(rem), .groups = "drop")
  rem <- if (nrow(wu) >= 2) approx(wu$wall, wu$rem, xout = t, rule = 2)$y else rep(NA_real_, length(t))
  idx <- findInterval(t, cl$wall)
  list(tau = rem / 3600,
       margin = ifelse(idx > 0, cl$ref_margin[pmax(idx, 1)], 0),
       ingame = t >= min(cl$wall) & t <= max(cl$wall))
}

#' Fine offset (seconds) minimizing RMSE of mu_hat - (margin + mu0 * tau) over the game.
align_clock_rmse <- function(clk, mu_series, bound = 600, step = 30, default = -120, min_rows = 60) {
  out <- list(offset = NA_real_, rmse = NA_real_, rmse_at_0 = NA_real_, n = 0L, at_bound = NA)
  ms <- mu_series |> filter(is.finite(mu)) |> arrange(ts)
  if (nrow(clk$clock) < 20 || nrow(ms) < min_rows) return(out)
  first_w <- min(clk$clock$wall)
  mu0 <- median(ms$mu[ms$ts < first_w - 600])
  if (!is.finite(mu0)) mu0 <- median(head(ms$mu, 30))
  grid <- seq(-bound, bound, by = step)
  r <- vapply(grid, function(o) {
    a <- .clock_at(clk, ms$ts, o); w <- a$ingame & is.finite(a$tau)
    if (sum(w) < min_rows) return(NA_real_)
    sqrt(mean((ms$mu[w] - a$margin[w] - mu0 * a$tau[w])^2))
  }, numeric(1))
  if (all(is.na(r))) return(out)
  i <- which.min(r)
  at_bound <- grid[i] %in% range(grid)
  o <- if (at_bound) default else grid[i]
  list(offset = o, rmse = r[which.min(abs(grid - o))], rmse_at_0 = r[grid == 0],
       n = sum(.clock_at(clk, ms$ts, o)$ingame), at_bound = at_bound)
}

#' Diagnostic only: share of scoring plays matched by a mu_hat move (see align_clock).
score_agreement <- function(events, mu_series, offset, pre = 180, post = 300) {
  ms <- mu_series |> filter(is.finite(mu)) |> arrange(ts)
  ms <- ms[!duplicated(ms$ts), ]
  if (nrow(events) == 0 || nrow(ms) < 10 || !is.finite(offset)) return(c(mean = NA, share = NA, n = 0))
  a <- (.mu_at(ms, events$t + offset + post) - .mu_at(ms, events$t + offset - pre)) / events$delta
  a <- a[is.finite(a)]
  c(mean = if (length(a)) mean(pmin(pmax(a, -1), 2)) else NA, share = if (length(a)) mean(a >= 0.4) else NA,
    n = length(a))
}

.mu_at <- function(ms, t, max_gap = 180) {
  if (nrow(ms) < 2) return(rep(NA_real_, length(t)))
  y <- approx(ms$ts, ms$mu, xout = t, rule = 1, ties = "ordered")$y
  i <- findInterval(t, ms$ts)
  near <- pmin(abs(t - ms$ts[pmax(i, 1)]), abs(ms$ts[pmin(i + 1, nrow(ms))] - t))
  y[!is.finite(near) | near > max_gap] <- NA
  y
}

#' Find the offset (seconds) that best lines up scoring plays with mu_hat jumps.
#' For each event, a = (mu after - mu before) / points scored; ~0.8-1 when aligned.
align_clock <- function(events, mu_series, coarse = c(-6 * 3600, 6 * 3600), pre = 180, post = 300) {
  out <- list(offset = NA_real_, agreement = NA_real_, match_share = NA_real_, n_events = 0L)
  if (nrow(events) < 2 || nrow(mu_series) < 10) return(out)
  # prefer isolated scores: another score inside the window muddies the jump
  gap <- vapply(seq_len(nrow(events)), function(i) min(c(Inf, abs(events$t[-i] - events$t[i]))), 0)
  if (sum(gap > pre + post) >= 3) events <- events[gap > pre + post, ]
  ms <- mu_series |> filter(is.finite(mu)) |> arrange(ts)
  ms <- ms[!duplicated(ms$ts), ]
  agree <- function(o) {
    (.mu_at(ms, events$t + o + post) - .mu_at(ms, events$t + o - pre)) / events$delta
  }
  # every event counts; an event with no market data at this offset scores 0,
  # so offsets that push most scores outside the trading window can't win
  obj <- function(o) {
    a <- agree(o); a <- pmin(pmax(a, -1), 2); a[!is.finite(a)] <- 0
    mean(a)
  }
  grid <- seq(coarse[1], coarse[2], by = 120)
  v <- vapply(grid, obj, numeric(1))
  if (all(v <= 0)) return(out)
  o1 <- grid[which.max(v)]
  fine <- seq(o1 - 600, o1 + 600, by = 15)
  vf <- vapply(fine, obj, numeric(1))
  # the objective is a plateau about as wide as the windows allow; take its middle
  ob <- median(fine[vf >= max(vf) - 0.05 * abs(max(vf))])
  ob <- fine[which.min(abs(fine - ob))]
  a <- agree(ob); a <- a[is.finite(a)]
  list(offset = ob, agreement = max(vf), match_share = if (length(a)) mean(a >= 0.4) else NA_real_,
       n_events = length(a))
}

# ---------------------------------------------------------------------------
# 4. Assign the clock to stage-1 snapshots
# ---------------------------------------------------------------------------

#' @return snapshot rows with game_rem_sec, tau, period, phase, ref_margin_now,
#'   kickoff_ts, near_score
assign_clock <- function(s1g, clk, offset, near_pre = 180, near_post = 300) {
  cl <- clk$clock
  t  <- s1g$ts - offset
  first_w <- min(cl$wall); last_w <- max(cl$wall)
  wu <- cl |> group_by(wall) |> summarise(rem = mean(rem), .groups = "drop")
  rem <- if (nrow(wu) >= 2) approx(wu$wall, wu$rem, xout = t, rule = 2)$y else rep(NA_real_, length(t))
  idx <- findInterval(t, cl$wall)
  period <- ifelse(idx > 0, cl$period[pmax(idx, 1)], 0)
  margin <- ifelse(idx > 0, cl$ref_margin[pmax(idx, 1)], 0)
  # halftime: between the last 2nd-quarter play and the first 3rd-quarter play
  q2_end <- suppressWarnings(max(cl$wall[cl$period == 2]))
  q3_beg <- suppressWarnings(min(cl$wall[cl$period == 3]))
  phase <- case_when(
    t < first_w                          ~ "pregame",
    t > last_w + 120                     ~ "post",
    is.finite(q2_end) & is.finite(q3_beg) & t > q2_end + 60 & t < q3_beg ~ "half",
    period >= 5                          ~ "OT",
    TRUE                                 ~ paste0("Q", pmax(period, 1)))
  rem[phase == "pregame"] <- 3600
  rem[phase %in% c("post", "OT")] <- 0
  ev_t <- clk$events$t
  near <- vapply(t, function(x) any(x >= ev_t - near_pre & x <= ev_t + near_post), logical(1))
  s1g |>
    mutate(game_rem_sec = rem, tau = rem / 3600, period = period, phase = phase,
           ref_margin_now = margin, kickoff_ts = first_w + offset, near_score = near)
}
