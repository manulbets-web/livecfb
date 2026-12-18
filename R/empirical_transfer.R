# empirical_transfer.R
# Empirical spread -> moneyline transfer function. No normal distribution.
#
# R = regulation margin still to come, for one team. Its distribution is
# estimated from history, conditional on
#   tau = share of regulation left, and
#   m   = expected margin still to come (history: closing spread x tau).
# P(R = r | tau, m) is a kernel-smoothed histogram, symmetrized (team and
# opponent views), so key numbers, the shrinking spread over the game and
# end-of-game behavior all come straight from the data.
#
# Final margin = c + R (c = current margin). A regulation tie goes to OT, with
# the empirical OT margin distribution and an OT win probability that tilts
# with pregame strength.
#
# Transfer: given a line L (team covers if final margin > L), the devigged
# cover probability q, tau and c, find the m whose distribution gives
# P(cover) = q, then W = P(final margin > 0).

suppressPackageStartupMessages({ library(dplyr); library(purrr) })

# ---------------------------------------------------------------------------
# Model
# ---------------------------------------------------------------------------

#' Build the conditional PMF table.
#' @param states   build_history()$states
#' @param games    build_history()$games (for the OT model)
#' @param pregame_only only the tau = 1 slice (fast; used in cross-validation)
build_transfer_table <- function(states, games, tau_grid = seq(0, 1, by = 0.02),
                                 m_grid = seq(-45, 45, by = 0.5), r_grid = -70:70,
                                 bw_tau = 0.03, bw_m = 1.5, prior_n = 1, n_min = 300,
                                 pregame_only = FALSE) {
  if (pregame_only) tau_grid <- 1
  nt <- length(tau_grid); nm <- length(m_grid); nr <- length(r_grid)
  st <- states |> mutate(m = S * tau)
  if (pregame_only) st <- filter(st, pregame)
  st <- bind_rows(st, mutate(st, m = -m, R = -R))                   # symmetrize
  dm <- diff(m_grid[1:2])
  ti <- if (nt == 1) rep(1L, nrow(st)) else
    ifelse(st$pregame, nt, pmin(nt - 1L, as.integer(round(st$tau / diff(tau_grid[1:2]))) + 1L))
  mi <- pmin(nm, pmax(1L, as.integer(round((st$m - m_grid[1]) / dm)) + 1L))
  ri <- pmin(nr, pmax(1L, as.integer(round(st$R)) - r_grid[1] + 1L))
  cnt <- tabulate(ri + (mi - 1L) * nr + (ti - 1L) * nr * nm, nbins = nr * nm * nt)
  A <- array(as.numeric(cnt), c(nr, nm, nt))

  # smooth along m (every slice) and along tau (in-game slices only)
  Km <- outer(m_grid, m_grid, function(a, b) exp(-0.5 * ((a - b) / bw_m)^2))
  for (t in seq_len(nt)) A[, , t] <- A[, , t] %*% Km
  if (nt > 2) {
    ig <- seq_len(nt - 1)
    Kt <- outer(tau_grid[ig], tau_grid[ig], function(a, b) exp(-0.5 * ((a - b) / bw_tau)^2))
    M2 <- matrix(A[, , ig], nrow = nr * nm)
    A[, , ig] <- array(M2 %*% Kt, c(nr, nm, length(ig)))
  }

  # weak prior (discretized normal) so sparse cells stay sane
  P <- A; N <- matrix(0, nm, nt)
  for (t in seq_len(nt)) {
    sd_t <- sqrt(13.5^2 * tau_grid[t] + 1)
    for (j in seq_len(nm)) {
      pr <- diff(pnorm(c(r_grid - 0.5, max(r_grid) + 0.5), m_grid[j] * 1, sd_t))
      pr <- pr / sum(pr)
      n <- sum(A[, j, t]); N[j, t] <- n
      P[, j, t] <- (A[, j, t] + prior_n * pr) / (n + prior_n)
    }
  }

  # Thin cells (fewer than n_min nearby states): take the nearest well-supported
  # cell's shape and exponentially tilt it to the right mean. Tilting moves
  # probability toward larger margins without moving the key-number lumps.
  for (t in seq_len(nt)) {
    okj <- which(N[, t] >= n_min)
    if (length(okj) < 2) next
    means <- colSums(P[, okj, t, drop = FALSE] * r_grid)
    slope <- unname(coef(lm(means ~ m_grid[okj], weights = N[okj, t]))[2])
    if (!is.finite(slope) || slope <= 0) slope <- 1
    for (j in setdiff(seq_len(nm), okj)) {
      j0 <- okj[which.min(abs(m_grid[okj] - m_grid[j]))]
      base <- P[, j0, t]
      P[, j, t] <- .tilt_to_mean(base, r_grid, sum(base * r_grid) + slope * (m_grid[j] - m_grid[j0]))
    }
  }

  # OT: margin magnitudes and favorite's OT win probability vs pregame spread
  og <- games |> filter(ot, is.finite(ot_margin))
  mag <- tabulate(pmin(30, abs(og$ot_margin)), nbins = 30) + 0.5   # light smoothing
  b <- if (nrow(og) >= 20) {
    tryCatch(unname(coef(glm(I(ot_margin > 0) ~ 0 + S, family = binomial, data = og))), error = function(e) 0)
  } else 0
  list(P = P, N = N, tau_grid = tau_grid, m_grid = m_grid, r_grid = r_grid,
       ot_mag = mag / sum(mag), ot_b = b, n_games = nrow(games), n_states = nrow(states),
       p_ot = mean(games$ot),
       settings = list(bw_tau = bw_tau, bw_m = bw_m, prior_n = prior_n, n_min = n_min))
}

#' Exponential tilt of a PMF p over r so its mean equals target.
.tilt_to_mean <- function(p, r, target) {
  lp <- log(pmax(p, 0))
  mean_at <- function(l) { lw <- lp + l * r; w <- exp(lw - max(lw)); sum(w * r) / sum(w) }
  lo <- -3; hi <- 3
  target <- min(max(target, mean_at(lo)), mean_at(hi))
  l <- uniroot(function(l) mean_at(l) - target, c(lo, hi), tol = 1e-8)$root
  lw <- lp + l * r; w <- exp(lw - max(lw)); w / sum(w)
}

#' Effective number of historical states behind a (tau, m) cell.
.support <- function(tab, tau, m) {
  tg <- tab$tau_grid
  ti <- if (length(tg) == 1) 1 else which.min(abs(tg - tau))
  approx(tab$m_grid, tab$N[, ti], xout = m, rule = 2)$y
}

#' PMF matrix (r x m) at tau, interpolating between tau slices.
.slice <- function(tab, tau) {
  tg <- tab$tau_grid
  if (length(tg) == 1) return(tab$P[, , 1])
  tau <- min(max(tau, 0), 1)
  i <- findInterval(tau, tg, rightmost.closed = TRUE); i <- min(max(i, 1), length(tg) - 1)
  w <- (tau - tg[i]) / (tg[i + 1] - tg[i])
  (1 - w) * tab$P[, , i] + w * tab$P[, , i + 1]
}

.ot_gt <- function(tab, L, theta) {                       # P(OT margin > L), team view
  mag <- tab$ot_mag; k <- seq_along(mag)
  ifelse(L >= 0, theta * vapply(L, function(l) sum(mag[k > l]), 0),
         theta + (1 - theta) * vapply(L, function(l) sum(mag[k < -l]), 0))
}
.ot_eq <- function(tab, L, theta) {                       # P(OT margin == L)
  mag <- tab$ot_mag
  out <- numeric(length(L)); li <- abs(L)
  ok <- L != 0 & L == round(L) & li <= length(mag)
  out[ok] <- ifelse(L[ok] > 0, theta[ok] * mag[li[ok]], (1 - theta[ok]) * mag[li[ok]])
  out
}

ot_theta <- function(tab, S_team) ifelse(is.finite(S_team), plogis(tab$ot_b * S_team), 0.5)

#' Vectorized transfer. All arguments are in the team's view.
#' @param L line: the team covers if its final margin > L (sportsbook spread s -> L = -s)
#' @param q devigged probability the team covers (push excluded)
#' @param tau share of regulation left (1 = pregame)
#' @param c the team's current margin
#' @param S_team pregame expected margin for the team (optional; tilts OT)
#' @return tibble: W (win prob), m (implied expected margin to come), p_tie, clamped
transfer <- function(tab, L, q, tau = 1, c = 0, S_team = NA_real_) {
  n <- max(length(L), length(q), length(tau), length(c), length(S_team))
  L <- rep_len(L, n); q <- rep_len(q, n); tau <- rep_len(tau, n); c <- rep_len(c, n)
  S_team <- rep_len(S_team, n)
  out <- tibble(W = rep(NA_real_, n), m = NA_real_, p_tie = NA_real_, clamped = NA)
  r <- tab$r_grid; rmin <- r[1]; nr <- length(r)
  key <- round(tau, 3)
  for (tk in unique(key[is.finite(key)])) {
    idx <- which(key == tk)
    Pm <- .slice(tab, tk)                                  # r x m
    TC <- apply(Pm, 2, function(col) rev(cumsum(rev(col))))  # P(R >= r_k)
    tail_ge <- function(x) {                               # P(R >= x) over m, integer x
      k <- x - rmin + 1
      if (k <= 1) return(rep(1, ncol(TC))); if (k > nr) return(rep(0, ncol(TC)))
      TC[k, ]
    }
    pmf_at <- function(x) { k <- x - rmin + 1; if (k < 1 || k > nr) rep(0, ncol(Pm)) else Pm[k, ] }
    for (i in idx) {
      th  <- ot_theta(tab, S_team[i])
      tie <- pmf_at(-c[i])
      gt  <- tail_ge(floor(L[i] - c[i]) + 1)               # P(c + R > L)
      ge  <- tail_ge(ceiling(L[i] - c[i]))                 # P(c + R >= L)
      p_gt <- gt - tie * (0 > L[i]) + tie * .ot_gt(tab, L[i], th)
      p_lt <- (1 - ge) - tie * (0 < L[i]) + tie * (1 - .ot_gt(tab, L[i], th) - .ot_eq(tab, L[i], th))
      qr <- p_gt / pmax(p_gt + p_lt, 1e-12)
      qv <- (cummax(qr) + rev(cummin(rev(qr)))) / 2         # monotone in m, symmetric under mirroring
      Wr <- tail_ge(-c[i] + 1) + th * tie
      Wv <- (cummax(Wr) + rev(cummin(rev(Wr)))) / 2          # win prob monotone in m too
      if (!is.finite(q[i])) next
      if (q[i] <= qv[1]) { j <- 1; w <- 0; cl <- TRUE } else if (q[i] >= qv[length(qv)]) {
        j <- length(qv) - 1; w <- 1; cl <- TRUE
      } else {
        j <- max(which(qv <= q[i])); j <- min(j, length(qv) - 1)
        w <- if (qv[j + 1] > qv[j]) (q[i] - qv[j]) / (qv[j + 1] - qv[j]) else 0; cl <- FALSE
      }
      out$W[i] <- (1 - w) * Wv[j] + w * Wv[j + 1]
      out$m[i] <- (1 - w) * tab$m_grid[j] + w * tab$m_grid[j + 1]
      out$p_tie[i] <- (1 - w) * tie[j] + w * tie[j + 1]
      out$clamped[i] <- cl
    }
  }
  out$support <- mapply(function(t, m) if (is.finite(m)) .support(tab, t, m) else NA_real_, tau, out$m)
  out
}

# ---------------------------------------------------------------------------
# Sportsbook-facing API
# ---------------------------------------------------------------------------

american_to_prob <- function(a) ifelse(a < 0, -a / (-a + 100), 100 / (a + 100))
prob_to_american <- function(p) ifelse(p >= 0.5, -100 * p / (1 - p), 100 * (1 - p) / p)
devig <- function(price, price_opp) {
  p1 <- american_to_prob(price); p2 <- american_to_prob(price_opp); p1 / (p1 + p2)
}

#' Fair moneyline from a spread, in sportsbook conventions.
#' @param spread the team's spread (-3.5 = team lays 3.5)
#' @param price,price_opp American odds on the team's and the opponent's side of that spread
#' @param tau share of regulation left (1 = pregame)
#' @param margin_now the team's current margin
#' @param pregame_spread the team's closing pregame spread (optional; only tilts OT)
fair_moneyline <- function(tab, spread, price = -110, price_opp = -110, tau = 1,
                           margin_now = 0, pregame_spread = NA_real_) {
  q <- devig(price, price_opp)
  tr <- transfer(tab, L = -spread, q = q, tau = tau, c = margin_now, S_team = -pregame_spread)
  tibble(spread = spread, cover_prob = q, tau = tau, margin_now = margin_now,
         win_prob = tr$W, fair_ml = round(prob_to_american(tr$W)),
         fair_ml_opp = round(prob_to_american(1 - tr$W)),
         implied_margin_to_come = tr$m, p_regulation_tie = tr$p_tie, clamped = tr$clamped,
         support = round(tr$support), thin = tr$support < tab$settings$n_min)
}

#' Lookup table at -110/-110 for a grid of lines and times (current margin 0).
transfer_lookup <- function(tab, lines = seq(0.5, 24.5, by = 0.5),
                            taus = c(1, 0.75, 0.5, 0.25, 0.1, 0.05)) {
  g <- expand.grid(spread = -lines, tau = taus)
  # A -110 line that is impossible given the time left and a tied score (e.g. -14
  # with 6 minutes left) can't be priced; those cells are left blank.
  fair_moneyline(tab, g$spread, tau = g$tau) |>
    mutate(feasible = !clamped,
           across(c(win_prob, fair_ml, fair_ml_opp, p_regulation_tie), ~ if_else(clamped, NA_real_, .x))) |>
    select(spread, tau, feasible, win_prob, fair_ml, fair_ml_opp, p_regulation_tie, support, thin)
}
