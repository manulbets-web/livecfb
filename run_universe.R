# run_universe.R
# Spread ladder vs moneyline efficiency on EVERY Kalshi CFB game with a ladder.
#
# Steps (all resumable; rerun the same file after an interruption):
#   pull        Kalshi listing + minute candles + per-game fits   (~1,600 games took ~2.5 h)
#   clock       CFBD games + play-by-play by WEEK + clock join    (~25-40 CFBD calls)
#   efficiency  price discovery, lead-lag, accuracy, encompassing, calibration, liquidity
#
# Needs the CFBD key (see run_stage2.R). Outputs go to out_universe/, so your
# 40-game out/ folder is untouched; the candle cache in cache/ is shared.

for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "cfbd_pull", "game_clock",
            "stage2", "plots_stage2", "pipeline2", "efficiency", "universe")) {
  source(file.path("R", paste0(f, ".R")))
}

cfg <- default_cfg_u()
# cfg$max_games <- 200        # optional: a quicker first pass on the 200 highest-volume games
# cfg$kalshi_rate <- 10       # lower this if Kalshi returns rate-limit errors

# The pull is incremental: games already in cache/fits_v1 are read from disk, so
# a rerun only pulls games that are new to the listing.
res_u <- run_universe(cfg)

# To redo only the clock join and the efficiency tests (no Kalshi calls at all):
# res_u <- run_universe(cfg, steps = c("clock", "efficiency"))
