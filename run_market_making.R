# run_market_making.R
# Price every spread-ladder strike off the Kalshi moneyline and backtest taking
# and making markets on the ladder at those prices, after Kalshi's fees.
#
# Needs the full-sample run (run_universe.R: out_universe/ and cache/). The
# "history" fair value also needs out/transfer_model.rds from run_stage3.R.
#
# Steps:
#   ohlc      re-pull minute candles for the strikes that matter, now with each
#             minute's lowest ask, highest bid and traded range, which a fill model
#             needs (~1 h, resumable; Kalshi only, no CFBD calls)
#   backtest  ~10-15 min, no API calls
#
# Outputs (out_universe/): mm_fair_value.csv, mm_information.csv,
# mm_disagreement.csv, mm_pnl.csv, mm_pnl_by_segment.csv, mm_pnl_by_liquidity.csv

for (f in c("kalshi_pull", "stage1_probit", "pipeline", "empirical_transfer", "efficiency", "universe",
            "market_making")) {
  source(file.path("R", paste0(f, ".R")))
}

cfg <- default_cfg_mm()
# cfg$maker_fee <- 0          # if the spread series turns out to charge no maker fee
# cfg$kalshi_rate <- 10       # lower this if Kalshi returns rate-limit errors

res_mm <- run_market_making(cfg)

# Quick first look on closing quotes only (no new pull; maker fills are then pessimistic):
# res_mm <- run_market_making(cfg, steps = "backtest")
