# tests/test_stage3_mock.R
# Stage 3 on a synthetic history from a drive-level game simulator (TDs worth
# 7/6/8, FGs worth 3, alternating possessions, overtime), served through a
# mocked CFBD API in the documented v2 shapes. Truth for the transfer function
# comes from brute-force simulation of the same games.
#   Rscript tests/test_stage3_mock.R
# Also runs the stage-2 mock first so the Kalshi check is exercised end to end.

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr) })
for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "cfbd_pull", "game_clock",
            "stage2", "plots_stage2", "pipeline2", "history", "empirical_transfer", "stage3",
            "plots_stage3", "pipeline3")) source(file.path("R", paste0(f, ".R")))
check <- function(cond, msg) { if (!isTRUE(cond)) stop("FAIL: ", msg, call. = FALSE); cat("PASS:", msg, "\n") }

# ---------------------------------------------------------------------------
# Drive-level simulator
# ---------------------------------------------------------------------------
K <- 0.0053; P_FG <- 0.13   # tuned so simulated closing lines are ~50/50
sim_drives <- function(S_true, t0 = 0, sc0 = c(fav = 0, dog = 0), off0 = NULL, record = FALSE) {
  pTD <- c(fav = 0.28 + K * S_true, dog = 0.28 - K * S_true)
  t <- t0; sc <- sc0; off <- off0 %||% sample(c("fav", "dog"), 1); rec <- list()
  while (t < 3600) {
    if (record) rec[[length(rec) + 1]] <- list(t = t, fav_off = off == "fav", f = sc[["fav"]], d = sc[["dog"]])
    u <- runif(1)
    pts <- if (u < pTD[[off]]) sample(c(7, 6, 8), 1, prob = c(.94, .03, .03)) else if (u < pTD[[off]] + P_FG) 3 else 0
    sc[[off]] <- sc[[off]] + pts
    t <- t + rexp(1, 1 / 150)
    off <- if (off == "fav") "dog" else "fav"
  }
  reg <- sc; ot_rec <- list(); per <- 5
  while (sc[["fav"]] == sc[["dog"]] && per <= 8) {
    for (o in sample(c("fav", "dog"))) {
      if (record) ot_rec[[length(ot_rec) + 1]] <- list(per = per, fav_off = o == "fav", f = sc[["fav"]], d = sc[["dog"]])
      u <- runif(1)
      pts <- if (u < 0.45 + K * S_true * (if (o == "fav") 1 else -1)) 7 else if (u < 0.80) 3 else 0
      sc[[o]] <- sc[[o]] + pts
    }
    per <- per + 1
  }
  if (sc[["fav"]] == sc[["dog"]]) sc[["fav"]] <- sc[["fav"]] + 3
  list(reg = reg, final = sc, rec = rec, ot_rec = ot_rec)
}

# ---------------------------------------------------------------------------
# Synthetic history served as CFBD drives + lines
# ---------------------------------------------------------------------------
set.seed(7)
YEARS <- 2010:2013; N_PER <- 1250
hist_sim <- map(YEARS, function(y) map(seq_len(N_PER), function(i) {
  S_true <- abs(rnorm(1, 0, 10)); gs <- sim_drives(S_true, record = TRUE)
  list(id = y * 1e5 + i, season = y, S_true = S_true, S_line = round(S_true * 2) / 2,
       home_fav = runif(1) < 0.6, sim = gs)
}))
names(hist_sim) <- YEARS

drive_json <- function(g) {
  hf <- g$home_fav
  reg <- imap(g$sim$rec, function(r, j) {
    per <- min(4, floor(r$t / 900) + 1); rq <- 900 * per - r$t
    list(gameId = g$id, driveNumber = j, isHomeOffense = (r$fav_off == hf), startPeriod = per,
         startTime = list(minutes = floor(rq / 60), seconds = floor(rq %% 60)),
         startOffenseScore = if (r$fav_off) r$f else r$d, startDefenseScore = if (r$fav_off) r$d else r$f,
         driveResult = "X")
  })
  n0 <- length(reg)
  ot <- imap(g$sim$ot_rec, function(r, j) {
    list(gameId = g$id, driveNumber = n0 + j, isHomeOffense = (r$fav_off == hf), startPeriod = r$per,
         startTime = list(minutes = 0, seconds = 0),
         startOffenseScore = if (r$fav_off) r$f else r$d, startDefenseScore = if (r$fav_off) r$d else r$f,
         driveResult = "X")
  })
  c(reg, ot)
}
book_ml <- function(S) {              # a "book" that prices moneylines off a normal, 4.5% vig
  p <- pnorm(S / 19); c(fav = prob_to_american(min(0.99, p * 1.0225)), dog = prob_to_american(min(0.99, (1 - p) * 1.0225)))
}
line_json <- function(g) {
  f <- g$sim$final; hs <- if (g$home_fav) f[["fav"]] else f[["dog"]]; as <- if (g$home_fav) f[["dog"]] else f[["fav"]]
  ml <- book_ml(g$S_line)
  list(id = g$id, season = g$season, homeTeam = "H", awayTeam = "A", homeScore = hs, awayScore = as,
       lines = list(list(provider = "consensus", spread = if (g$home_fav) -g$S_line else g$S_line,
                         homeMoneyline = if (g$home_fav) ml[["fav"]] else ml[["dog"]],
                         awayMoneyline = if (g$home_fav) ml[["dog"]] else ml[["fav"]])))
}
cfbd_fetch <- function(path, query = list()) {
  y <- as.character(query$year)
  if (!y %in% names(hist_sim) || query$seasonType != "regular") return(list())
  if (path == "drives") return(unlist(map(hist_sim[[y]], drive_json), recursive = FALSE))
  if (path == "lines") return(map(hist_sim[[y]], line_json))
  stop("unmocked CFBD path: ", path)
}
Sys.setenv(CFBD_API_KEY = "test")

# ---------------------------------------------------------------------------
# Stage-2 outputs for the Kalshi check (runs the stage-2 mock into the same folder)
# ---------------------------------------------------------------------------
tmp <- Sys.getenv("MOCK_OUT3", file.path(tempdir(), "mock3"))
unlink(tmp, recursive = TRUE)
st2 <- system2("Rscript", "tests/test_stage2_mock.R", env = paste0("MOCK_OUT2=", tmp), stdout = TRUE, stderr = TRUE)
check(any(grepl("All stage 2 checks passed", st2)), "stage-2 mock ran first (Kalshi inputs ready)")

cfg3 <- default_cfg3()
cfg3$out_dir <- file.path(tmp, "out"); cfg3$cache_dir <- file.path(tmp, "cache"); cfg3$hist_years <- YEARS
res3 <- run_stage3(cfg3)
tab <- res3$model

# ---------------------------------------------------------------------------
# Checks
# ---------------------------------------------------------------------------
n_sim <- length(YEARS) * N_PER
ot_sim <- mean(unlist(map(hist_sim, function(s) map_lgl(s, ~ .x$sim$reg[["fav"]] == .x$sim$reg[["dog"]]))))
check(nrow(res3$hist$games) + res3$hist$n_dropped == n_sim && res3$hist$n_dropped <= 0.005 * n_sim,
      sprintf("every simulated game parsed; %d very short games dropped by consistency checks", res3$hist$n_dropped))
check(abs(mean(res3$hist$games$ot) - ot_sim) < 0.003, sprintf("overtime games identified (%.1f%%)", 100 * ot_sim))

P1 <- .slice(tab, 1); j <- which.min(abs(tab$m_grid - 3.5)); p <- setNames(P1[, j], tab$r_grid)
check(p[["3"]] > 1.3 * mean(c(p[["2"]], p[["4"]])) && p[["7"]] > 1.3 * mean(c(p[["6"]], p[["8"]])),
      "empirical distribution has key-number lumps at 3 and 7")

# symmetry: team and opponent views add to 1 at half-point lines
qs <- runif(50, 0.2, 0.8); Ls <- sample(seq(-10.5, 10.5, by = 1), 50, replace = TRUE)
ts <- sample(c(1, 0.6, 0.3, 0.1), 50, replace = TRUE); cs <- sample(-7:7, 50, replace = TRUE)
ta <- transfer(tab, Ls, qs, ts, cs); tb <- transfer(tab, -Ls, 1 - qs, ts, -cs)
feas <- !ta$clamped & !tb$clamped          # drop prices that are impossible given the score and time
gap <- abs(ta$W + tb$W - 1)[feas]
check(sum(feas) >= 30 && max(gap) < 0.01, sprintf("team + opponent win probabilities sum to 1 (%d feasible queries, max gap %.4f)", sum(feas), max(gap)))

w_q <- transfer(tab, 3.5, seq(0.3, 0.7, by = 0.05), 0.5, 0)$W
w_L <- transfer(tab, seq(0.5, 10.5, by = 1), 0.5, 1, 0)$W
check(all(diff(w_q) > 0) && all(diff(w_L) > 0), "win probability rises with cover probability, and with the line at a fixed 50/50 price")

lk <- res3$lookup |> arrange(tau, desc(spread))
mono <- lk |> group_by(tau) |>
  summarise(ok = { w <- win_prob[!is.na(win_prob)]; all(diff(w) >= -1e-9) }, .groups = "drop")
check(all(mono$ok), "lookup: win probability never falls as the line grows, at every tau")
check(any(!lk$feasible & lk$tau <= 0.1) && all(is.na(lk$win_prob[!lk$feasible])),
      "lookup: lines impossible late in a tied game are left blank, not clamped")

# truth from brute-force simulation of the same games
truth_case <- function(S_true, L, tau = 1, c = 0, n = 8000) {
  t0 <- 3600 * (1 - tau); sc0 <- c(fav = 10 + max(c, 0), dog = 10 + max(-c, 0))
  r <- replicate(n, { g <- sim_drives(S_true, t0 = t0, sc0 = sc0); g$final[["fav"]] - g$final[["dog"]] })
  q <- mean(r > L) / (mean(r > L) + mean(r < L))
  tibble(S_true, L, tau, c, q_true = q, W_true = mean(r > 0))
}
set.seed(11)
cases <- bind_rows(truth_case(3.2, 3.5), truth_case(3.2, 2.5), truth_case(7, 7.5), truth_case(7, 6.5),
                   truth_case(10, 10.5), truth_case(7, 6.5, tau = 0.5, c = 3), truth_case(3, -1.5, tau = 0.1, c = -2),
                   truth_case(14, 3.5, tau = 0.25, c = 7))
cases <- cases |>
  mutate(W_model = transfer(tab, L, q_true, tau, c, S_team = S_true)$W,
         mu_norm = L + 13.5 * sqrt(tau) * qnorm(q_true),   # a normal on the final margin, for reference
         W_norm = pnorm(mu_norm / (sqrt(tau) * 19)),
         err_model = 100 * (W_model - W_true), err_norm = 100 * (W_norm - W_true))
print(cases |> mutate(across(where(is.double), ~ round(.x, 3))), width = 200)
check(all(abs(cases$err_model) < 2), sprintf("transfer matches simulated truth within 2 pts (max %.2f)", max(abs(cases$err_model))))

# out-of-sample calibration on the synthetic history
vs <- res3$validation |> filter(is.finite(W_emp))
cal <- vs |> mutate(b = .line_bucket(S)) |> group_by(b) |>
  summarise(n = n(), gap = mean(win - W_emp), se = sd(win) / sqrt(n()), .groups = "drop")
print(cal)
check(all(abs(cal$gap) < 3 * cal$se + 0.01), "pregame win probabilities calibrated in every line bucket (leave-one-season-out)")
check(.logloss(vs$W_emp, vs$win) <= .logloss(vs$W_norm, vs$win) + 0.002, "empirical log loss no worse than the normal's")

# Kalshi check ran and both methods produced errors
kt <- res3$kalshi$table
check(!is.null(kt) && all(c("normal", "empirical") %in% kt$method) && any(is.finite(kt$err)),
      "Kalshi comparison table produced for both methods")

# API
fm <- fair_moneyline(tab, spread = c(-3.5, -7, 3.5), price = c(-110, -105, -110), price_opp = c(-110, -115, -110))
print(fm)
check(fm$win_prob[1] > 0.5 && fm$win_prob[3] < 0.5 && abs(fm$win_prob[1] + fm$win_prob[3] - 1) < 0.01,
      "fair_moneyline: favorite and dog at the same line mirror each other")
check(nrow(res3$dispersion) == length(YEARS) && all(res3$dispersion$sd_resid > 10),
      "per-season dispersion table produced")
check(!is.null(res3$dispersion_vs_kalshi) && all(is.finite(res3$dispersion_vs_kalshi$ratio)),
      "history-vs-Kalshi dispersion table produced")
for (f in c("transfer_model.rds", "stage3_transfer_lookup.csv", "stage3_history_validation.csv",
            "stage3_history_dispersion.csv", "stage3_dispersion_vs_kalshi.csv",
            "stage3_history_by_line.csv", "stage3_transfer_error.csv", "stage3_diagnostics.pdf")) {
  check(file.exists(file.path(cfg3$out_dir, f)), paste(f, "written"))
}
cat("All stage 3 checks passed.\n")
