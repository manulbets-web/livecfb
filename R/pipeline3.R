# pipeline3.R
# Stage 3: empirical transfer function. Builds the model from CFBD history,
# validates it out of sample on history and against the Kalshi winner market,
# and saves it for use (out/transfer_model.rds + fair_moneyline()).

suppressPackageStartupMessages({ library(dplyr); library(purrr); library(readr); library(ggplot2) })

default_cfg3 <- function() list(
  out_dir    = "out",
  cache_dir  = "cache",
  hist_years = 2016:2025,
  bw_m       = 1.5,             # smoothing over expected margin (points)
  bw_tau     = 0.03,            # smoothing over share of game left
  p_band     = c(0.35, 0.65),   # Kalshi strikes used as stand-in main lines
  max_wba    = 0.04             # max winner-market bid-ask for the Kalshi check
)

.rebuild_prep <- function(od, cd, s1cfg) {
  games <- read_csv(file.path(od, "games_index.csv"), show_col_types = FALSE)
  raw <- map_dfr(games$game_key, function(gk) {
    f <- file.path(cd, paste0(gk, ".rds")); if (file.exists(f)) readRDS(f) else NULL
  })
  grid <- to_minute_grid(raw, max_stale_min = s1cfg$max_stale_min)
  prep_ladder(grid, select(games, game_key, ref_team), max_ba = s1cfg$max_ba,
              p_lo = s1cfg$p_range[1], p_hi = s1cfg$p_range[2])
}

run_stage3 <- function(cfg3 = default_cfg3(), s1cfg = default_cfg()) {
  od <- cfg3$out_dir; cd <- cfg3$cache_dir
  dir.create(od, showWarnings = FALSE, recursive = TRUE)

  message("CFBD: drives and closing lines ", min(cfg3$hist_years), "-", max(cfg3$hist_years), "...")
  hist <- pull_history(cfg3$hist_years, cache_dir = file.path(cd, "cfbd"))
  message(sprintf("  %d games, %d states (%d games dropped by consistency checks)",
                  nrow(hist$games), nrow(hist$states), hist$n_dropped))

  message("Building the transfer model...")
  tab <- build_transfer_table(hist$states, hist$games, bw_m = cfg3$bw_m, bw_tau = cfg3$bw_tau)
  saveRDS(tab, file.path(od, "transfer_model.rds"))
  lookup <- transfer_lookup(tab)
  write_csv(lookup, file.path(od, "stage3_transfer_lookup.csv"))

  message("Validating on history (leave one season out)...")
  v  <- validate_history(hist, bw_m = cfg3$bw_m)
  vs <- summarise_history_validation(v)
  bl <- history_by_line(v)
  write_csv(vs, file.path(od, "stage3_history_validation.csv"))
  write_csv(bl, file.path(od, "stage3_history_by_line.csv"))

  disp <- history_dispersion(hist$games)
  write_csv(disp, file.path(od, "stage3_history_dispersion.csv"))
  dk <- NULL

  te <- NULL
  if (file.exists(file.path(od, "stage2_snapshots.csv")) && file.exists(file.path(od, "stage2_sigma_fit.csv"))) {
    message("Validating against the Kalshi winner market...")
    snap <- read_csv(file.path(od, "stage2_snapshots.csv"), show_col_types = FALSE) |>
      mutate(near_score = coalesce(near_score, FALSE), clock_ok = coalesce(clock_ok, FALSE))
    sfit <- read_csv(file.path(od, "stage2_sigma_fit.csv"), show_col_types = FALSE)
    sig <- setNames(sfit$estimate, sfit$param)
    prep <- .rebuild_prep(od, cd, s1cfg)
    te <- transfer_error_compare(prep, snap, tab, sig, p_band = cfg3$p_band, max_wba = cfg3$max_wba)
    write_csv(te$table, file.path(od, "stage3_transfer_error.csv"))
    dk <- dispersion_vs_kalshi(tab, sig)
    write_csv(dk, file.path(od, "stage3_dispersion_vs_kalshi.csv"))
  } else {
    message("  (no stage-2 outputs in ", od, "; skipping the Kalshi check)")
  }

  pdf(file.path(od, "stage3_diagnostics.pdf"), width = 10, height = 7)
  print(plot_pmf_examples(tab))
  print(plot_transfer_curves(tab))
  print(plot_history_by_line(bl))
  if (!is.null(te)) print(plot_transfer_compare(te))
  invisible(dev.off())

  print_stage3(hist, vs, te, lookup, disp, dk)
  message("Wrote transfer_model.rds, stage3_*.csv and stage3_diagnostics.pdf to ", od)
  invisible(list(hist = hist, model = tab, validation = v, by_line = bl, kalshi = te, lookup = lookup,
                 dispersion = disp, dispersion_vs_kalshi = dk))
}

print_stage3 <- function(hist, vs, te, lookup, disp = NULL, dk = NULL) {
  cat("\n== Stage 3 summary ==\n")
  cat(sprintf("History: %d games, %.1f%% to overtime\n", nrow(hist$games), 100 * mean(hist$games$ot)))
  cat("\nPregame, out of sample (log loss; lower is better):\n")
  print(vs |> mutate(across(where(is.double), ~ round(.x, 4))), width = 200)
  if (!is.null(te)) {
    cat("\nKalshi single-line error, mean absolute (points of win prob):\n")
    print(te$rows |> group_by(stage) |>
            summarise(normal = mean(abs(err_norm), na.rm = TRUE),
                      empirical = mean(abs(err_emp), na.rm = TRUE),
                      bias_empirical = mean(err_emp, na.rm = TRUE),
                      clamped_share = mean(clamped, na.rm = TRUE), .groups = "drop"))
    cat("\nAt key lines (points of win prob, + = overprices favorite):\n")
    print(te$table |> filter(L %in% c(1.5, 2.5, 3.5, 6.5, 7.5, 10.5, 14.5)) |>
            select(stage, method, L, err, n_games) |>
            pivot_wider(names_from = method, values_from = err) |>
            mutate(across(c(normal, empirical), ~ round(.x, 2))), n = 40)
  }
  if (!is.null(disp)) {
    cat("\nFinal margin around the closing line, by season (era check):\n")
    print(disp |> mutate(across(where(is.double), ~ round(.x, 2))), n = 30)
  }
  if (!is.null(dk)) {
    cat("\nSpread of the margin still to come: history vs Kalshi ladder (ratio > 1 = history wider):\n")
    print(dk |> mutate(across(where(is.double), ~ round(.x, 2))), n = 30)
  }
  cat("\nFair moneylines at -110/-110, score tied (favorite / dog):\n")
  print(lookup |> filter(spread %in% c(-2.5, -3, -3.5, -6.5, -7, -7.5, -10, -14), tau %in% c(1, 0.5)) |>
          transmute(spread, tau, win_prob = round(win_prob, 3), fair_ml, fair_ml_opp), n = 20)
}
