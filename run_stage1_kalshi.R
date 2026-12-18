# run_stage1_kalshi.R
# Stage 1 on real Kalshi CFB data. Run from the project root:
#   Rscript run_stage1_kalshi.R
# Public market data only (no API key). Raw candles are cached per game in
# cache/, so reruns only fetch new games. Outputs land in out/.

source("R/kalshi_pull.R")
source("R/stage1_probit.R")
source("R/plots_stage1.R")
source("R/pipeline.R")

cfg <- default_cfg()
cfg$max_games <- 40          # start small; raise once the diagnostics look sane
# cfg$kickoffs_csv <- "kickoffs.csv"   # game_key, kickoff_utc — enables tau_proxy

res <- run_pipeline(cfg)
