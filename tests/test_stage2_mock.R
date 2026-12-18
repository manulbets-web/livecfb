# tests/test_stage2_mock.R
# Stage 2 end to end on simulated games with a real game clock (quarters,
# halftime, scoring plays), Kalshi ladders driven by that clock, and mocked
# CFBD responses in the documented v2 (camelCase) shapes. Built-in traps:
#   game 1: wallclock written 4 h off (timezone bug)  -> offset must be found
#   game 2: no wallclock in play-by-play              -> excluded, reported
#   game 3: CFBD score disagrees with Kalshi result   -> excluded, reported
#   game 4: a decoy CFBD game with a similar name on the same day
#   game 5: kicked off 2 h after the scheduled time (weather delay); must NOT be shifted
#   history: synthetic margins with extra mass on 3 and 7
#   Rscript tests/test_stage2_mock.R

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr) })
for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "simulate_ladders",
            "cfbd_pull", "game_clock", "stage2", "plots_stage2", "pipeline2")) {
  source(file.path("R", paste0(f, ".R")))
}
check <- function(cond, msg) {
  if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE)
  cat("PASS:", msg, "\n")
}
iso <- function(t) format(as.POSIXct(t, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%S.000Z")
MON <- c("JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC")

set.seed(42)
N <- 10
SIG_A <- 13.5; SIG_B <- 0.07; SIG_C <- 1

# ---------------------------------------------------------------------------
# Simulate games
# ---------------------------------------------------------------------------
sim_game <- function(i) {
  d <- as.Date("2026-09-05") + 7 * (i - 1)
  kick <- as.numeric(as.POSIXct(paste(d, "20:00:00"), tz = "UTC")) + sample(-20:20, 1) * 60
  hc <- paste0("AL", LETTERS[i]); ac <- paste0("BE", LETTERS[i])
  key <- sprintf("%s%s%02d%s%s", format(d, "%y"), MON[as.integer(format(d, "%m"))],
                 as.integer(format(d, "%d")), ac, hc)
  # wall schedule (minutes after kickoff): Q1, Q2, halftime, Q3, Q4
  f <- runif(1, 0.9, 1.1)
  qlen <- 49 * f; half <- 20
  bounds <- c(0, qlen, 2 * qlen, 2 * qlen + half, 3 * qlen + half, 4 * qlen + half)
  elapsed_at <- function(wm) {           # game seconds elapsed at wall minute wm
    approx(bounds, c(0, 900, 1800, 1800, 2700, 3600), xout = wm, rule = 2)$y
  }
  # scoring in game time
  delta <- runif(1, -0.4, 0.4)
  rate <- c(TD_h = 1.6 * (1 + delta), TD_a = 1.6 * (1 - delta), FG_h = 1, FG_a = 1)
  ev <- map_dfr(names(rate), function(n) {
    k <- rpois(1, rate[[n]])
    tibble(e = runif(k, 30, 3570), team = if (grepl("_h$", n)) "home" else "away",
           pts = if (grepl("^TD", n)) 7 else 3)
  })
  while (nrow(ev) < 5) {                 # real games have plenty of scores
    ev <- bind_rows(ev, tibble(e = runif(1, 30, 3570), team = sample(c("home", "away"), 1), pts = 7))
  }
  ev <- arrange(ev, e)
  margin_at <- function(e) {
    vapply(e, function(x) sum(ev$pts[ev$e <= x & ev$team == "home"]) -
             sum(ev$pts[ev$e <= x & ev$team == "away"]), numeric(1))
  }
  if (margin_at(3600) == 0) ev <- bind_rows(ev, tibble(e = 3590, team = "home", pts = 3))
  s0 <- 7 * (rate[["TD_h"]] - rate[["TD_a"]])
  sig0 <- SIG_A + SIG_B * abs(s0)
  # Kalshi path, one row per minute
  wmin <- seq(-90, ceiling(4 * qlen + half) + 15)
  e_w  <- elapsed_at(wmin)
  tau  <- 1 - e_w / 3600
  # like the real market: 70% of each score is priced in during the drive
  # (the last 120 game seconds before it), so the jump at the score is small
  signed <- ifelse(ev$team == "home", ev$pts, -ev$pts)
  antic <- function(e) vapply(e, function(x) {
    w <- ev$e > x & ev$e - x < 120
    sum(0.7 * signed[w] * (1 - (ev$e[w] - x) / 120))
  }, numeric(1))
  snaps <- tibble(ts = kick + wmin * 60, tau = tau, e = e_w,
                  mu = margin_at(e_w) + s0 * tau + antic(e_w),
                  sigma = sqrt(sig0^2 * tau + SIG_C^2),
                  half = wmin > 2 * qlen & wmin < 2 * qlen + half)
  raw <- quotes_from_path(key, snaps, mu0 = s0, codes = c(hc, ac), spacing = 1)
  # plays: one every ~45 wall seconds while the clock runs (TD = score + PAT play)
  pw <- sort(c(seq(0, 2 * qlen, by = 0.75), seq(2 * qlen + half, 4 * qlen + half, by = 0.75)))
  pe <- elapsed_at(pw)
  pts_h <- vapply(pe, function(x) sum(ev$pts[ev$e <= x & ev$team == "home"]), numeric(1))
  pts_a <- vapply(pe, function(x) sum(ev$pts[ev$e <= x & ev$team == "away"]), numeric(1))
  per <- pmin(4, floor(pe / 900) + 1)
  rem_q <- pmax(0, 900 * per - pe)
  off_home <- seq_along(pw) %% 2 == 0
  plays <- tibble(id = i * 1e5 + seq_along(pw), gameId = 1000 + i, period = per,
                  minutes = floor(rem_q / 60), seconds = round(rem_q %% 60),
                  offense = if_else(off_home, "home", "away"),
                  offenseScore = if_else(off_home, pts_h, pts_a),
                  defenseScore = if_else(off_home, pts_a, pts_h),
                  wall_true = kick + pw * 60)
  final_h <- sum(ev$pts[ev$team == "home"]); final_a <- sum(ev$pts[ev$team == "away"])
  list(i = i, key = key, date = d, kick = kick, hc = hc, ac = ac,
       home = sprintf("Alpha%s State", LETTERS[i]), away = sprintf("Beta%s Tech", LETTERS[i]),
       raw = raw, truth = snaps |> mutate(game_key = key), plays = plays,
       final_h = final_h, final_a = final_a, week = i)
}
G <- map(seq_len(N), sim_game)

# wallclock offsets: Kalshi ts = CFBD wall + offset
true_off <- c(4 * 3600, NA, round(runif(N - 2, -90, 90)))
for (i in seq_len(N)) G[[i]]$plays$wallclock <-
  if (i == 2) NA_character_ else iso(G[[i]]$plays$wall_true - true_off[i])

# ---------------------------------------------------------------------------
# Stage 1 on the simulated ladders, written where stage 2 expects it
# ---------------------------------------------------------------------------
tmp <- Sys.getenv("MOCK_OUT2", file.path(tempdir(), "mock2"))
unlink(tmp, recursive = TRUE)
od <- file.path(tmp, "out"); cd <- file.path(tmp, "cache")
dir.create(od, recursive = TRUE); dir.create(cd, recursive = TRUE)

raw <- bind_rows(map(G, "raw")) |>
  mutate(series = if_else(kind == "spread", SERIES_SPREAD, SERIES_GAME),
         ticker = paste0(series, "-", sub("^SIM-", "", ticker)), vol = 1,
         window_source = "metadata")
for (g in G) saveRDS(filter(raw, game_key == g$key), file.path(cd, paste0(g$key, ".rds")))
ref <- raw |> filter(kind == "spread") |> count(game_key, team_code) |>
  group_by(game_key) |> slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |> transmute(game_key, ref_team = team_code, n_strikes = n)
write_csv(ref, file.path(od, "games_index.csv"))
s1cfg <- default_cfg()
grid <- to_minute_grid(raw, max_stale_min = s1cfg$max_stale_min)
prep <- prep_ladder(grid, select(ref, game_key, ref_team))
s1 <- run_stage1(prep) |> add_time()
write_csv(s1, file.path(od, "stage1_snapshots.csv"))
cat(sprintf("stage 1 on sims: %d snapshots, %.0f%% ok\n", nrow(s1), 100 * mean(s1$ok)))

# ---------------------------------------------------------------------------
# Mocks
# ---------------------------------------------------------------------------
kalshi_get <- function(path, query = list(), rate_per_sec = 8) {
  if (path == "markets" && query$series_ticker == SERIES_GAME) {
    mk <- unlist(map(G, function(g) {
      hw <- g$final_h > g$final_a
      list(list(ticker = paste0(SERIES_GAME, "-", g$key, "-", g$hc), event_ticker = paste0(SERIES_GAME, "-", g$key),
                yes_sub_title = sprintf("Alpha%s St.", LETTERS[g$i]), result = if (hw) "yes" else "no",
                status = "finalized"),
           list(ticker = paste0(SERIES_GAME, "-", g$key, "-", g$ac), event_ticker = paste0(SERIES_GAME, "-", g$key),
                yes_sub_title = g$away, result = if (hw) "no" else "yes", status = "finalized"))
    }), recursive = FALSE)
    return(list(cursor = "", markets = mk))
  }
  if (path %in% c("markets", "historical/markets")) return(list(cursor = "", markets = list()))
  stop("unmocked Kalshi path: ", path)
}

cfbd_calls <- character()
cfbd_fetch <- function(path, query = list()) {
  cfbd_calls <<- c(cfbd_calls, path)
  if (path == "games") {
    if (query$seasonType != "regular" || query$year != 2026) return(list())
    gl <- map(G, function(g) {
      hp <- g$final_h; ap <- g$final_a
      if (g$i == 3) { tmp <- hp; hp <- ap; ap <- tmp }          # result mismatch trap
      list(id = 1000 + g$i, season = 2026, week = g$week, seasonType = "regular",
           startDate = iso(g$kick - if (g$i == 5) 7200 else 0), completed = TRUE, homeTeam = g$home, awayTeam = g$away,
           homePoints = hp, awayPoints = ap)
    })
    g4 <- G[[4]]                                                # decoy on the same date
    gl <- c(gl, list(list(id = 9004, season = 2026, week = g4$week, seasonType = "regular",
                          startDate = iso(g4$kick + 3 * 3600), completed = TRUE,
                          homeTeam = "AlphaD Tech", awayTeam = "Gamma State",
                          homePoints = 10, awayPoints = 20)))
    return(gl)
  }
  if (path == "teams") {
    tl <- unlist(map(G, function(g) list(
      list(school = g$home, abbreviation = if (g$i %% 2) g$hc else "ZZZ", alternateNames = list(g$home)),
      list(school = g$away, abbreviation = g$ac, alternateNames = list()))), recursive = FALSE)
    return(c(tl, list(list(school = "AlphaD Tech", abbreviation = "ADT", alternateNames = list()),
                      list(school = "Gamma State", abbreviation = "GAM", alternateNames = list()))))
  }
  if (path == "plays") {
    g <- keep(G, ~ .x$week == query$week && .x$home == query$team)
    if (!length(g)) return(list())
    g <- g[[1]]
    return(pmap(g$plays, function(...) {
      r <- list(...)
      off <- if (r$offense == "home") g$home else g$away
      def <- if (r$offense == "home") g$away else g$home
      list(id = r$id, gameId = r$gameId, period = r$period,
           clock = list(minutes = r$minutes, seconds = r$seconds),
           offense = off, defense = def, home = g$home, away = g$away,
           offenseScore = r$offenseScore, defenseScore = r$defenseScore,
           playType = "Rush", wallclock = if (is.na(r$wallclock)) NULL else r$wallclock)
    }))
  }
  if (path == "lines") {
    if (query$seasonType != "regular") return(list())
    set.seed(query$year)
    n <- 2500
    S <- round(abs(rnorm(n, 0, 9)) * 2) / 2
    M <- round(rnorm(n, S, 13.5 + 0.07 * S))
    u <- runif(n); M[u < 0.05] <- 3; M[u >= 0.05 & u < 0.085] <- 7
    M[M == 0] <- sample(c(-3, -1, 1, 3), sum(M == 0), replace = TRUE)
    home_fav <- runif(n) < 0.6
    hs <- 30 + if_else(home_fav, M, -M); as <- 30
    return(map(seq_len(n), function(j) list(
      id = query$year * 1e4 + j, season = query$year, homeTeam = "H", awayTeam = "A",
      homeScore = hs[j], awayScore = as,
      lines = list(list(provider = "consensus", spread = if (home_fav[j]) -S[j] else S[j])))))
  }
  stop("unmocked CFBD path: ", path)
}
Sys.setenv(CFBD_API_KEY = "test")

# ---------------------------------------------------------------------------
# Run
# ---------------------------------------------------------------------------
cfg2 <- default_cfg2()
cfg2$out_dir <- od; cfg2$cache_dir <- cd; cfg2$hist_years <- 2016:2017; cfg2$sigma_boot <- 40
res2 <- run_stage2(cfg2, s1cfg)
keys <- map_chr(G, "key")
rep <- res2$report[match(keys, res2$report$game_key), ]   # row i = simulated game i
print(rep |> mutate(true_off = true_off) |>
        select(game_key, cfbd_id, true_off, offset_sec, tz_shift_sec, clock_rmse, score_agreement, clock_ok, status),
      width = 150)

# matching and exclusions
check(all(rep$cfbd_id == 1000 + seq_len(N)), "every game matched to the right CFBD game (decoy ignored)")
check(rep$status[2] == "no wallclock in play-by-play", "game without wallclock excluded and reported")
check(rep$status[3] == "result mismatch", "game whose CFBD score disagrees with Kalshi excluded and reported")
check(abs(rep$offset_sec[1] - 4 * 3600) <= 180, sprintf("4-hour wallclock error recovered (%.0f s)", rep$offset_sec[1]))
okg <- setdiff(seq_len(N), 2:3)
check(rep$tz_shift_sec[5] == 0 && abs(rep$offset_sec[5] - true_off[5]) <= 180,
      sprintf("2-hour weather delay not mistaken for a timezone error (offset %.0f s)", rep$offset_sec[5]))
check(all(rep$clock_ok[okg]), "clock aligned for every usable game")
check(all(abs(rep$offset_sec[okg[-1]] - true_off[okg[-1]]) <= 180), "small wallclock offsets recovered within 3 min (market anticipation biases ~2 min early)")

# tau and phases
truth <- bind_rows(map(G[okg], "truth"))
ev <- res2$snap |> filter(clock_ok) |> inner_join(truth |> select(game_key, ts, tau_true = tau, half_true = half),
                                                  by = c("game_key", "ts"))
check(median(abs(ev$tau - ev$tau_true)) < 0.01, sprintf("tau within 1%% of regulation (median error %.4f)",
                                                       median(abs(ev$tau - ev$tau_true))))
check(mean(ev$half_true[ev$phase == "half"]) > 0.9, "halftime minutes labelled 'half'")

# sigma(tau)
p <- res2$sigma_fit$params
cat(sprintf("sigma fit: a=%.2f b=%.3f beta=%.2f c=%.2f (truth 13.5, 0.07, 1, 1)\n", p["a"], p["b"], p["beta"], p["c"]))
check(abs(p[["beta"]] - 1) < 0.1, "beta recovered (Brownian)")
check(abs(p[["a"]] + p[["b"]] * 5 - (SIG_A + SIG_B * 5)) < 0.6, "pregame sigma recovered at S = 5")
check(abs(res2$sigma_fit$halftime_ratio - 0.71) < 0.04, "halftime sigma ratio ~ 1/sqrt(2)")

# transfer error: the simulated ladders are exactly normal, so the error is ~0
te <- res2$transfer$rows
by_stage <- te |> group_by(stage) |> summarise(o = mean(err_oracle), m = mean(abs(err_model)))
print(by_stage)
check(all(abs(by_stage$o) < 0.5), "single-line error ~0 with the ladder sigma on normal ladders")
check(all(by_stage$m < 1.5), "single-line error small with the fitted sigma(tau)")

# key numbers
hk <- res2$hist_keys$table; kk <- res2$kalshi_keys
check(hk$excess[hk$k == 3] > 0.03 && hk$excess[hk$k == 7] > 0.02, "historical excess mass on 3 and 7 detected")
check(hk$excess[hk$k == 0] < -0.015, "no-tie hole at 0 detected in history")
check(abs(hk$excess[hk$k == 5]) < 0.015, "no false key number at 5")
check(all(abs(kk$excess[is.finite(kk$excess)]) < 0.005), "normal Kalshi ladders imply no key-number excess")

for (f in c("stage2_snapshots.csv", "stage2_clock_report.csv", "stage2_sigma_fit.csv",
            "stage2_transfer_error.csv", "stage2_keynumbers.csv", "stage2_diagnostics.pdf")) {
  check(file.exists(file.path(od, f)), paste(f, "written"))
}
cat(sprintf("\nCFBD calls: %s\n", paste(names(table(cfbd_calls)), table(cfbd_calls), collapse = ", ")))
cat("All stage 2 checks passed.\n")
