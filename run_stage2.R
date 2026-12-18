# run_stage2.R
# Stage 2: join every Kalshi minute to the real game clock (CFBD play-by-play),
# fit sigma(tau), measure the single-line spread -> moneyline error, and
# compare Kalshi's key-number pricing with realized margins.
#
# Needs stage 1 first (out/games_index.csv, out/stage1_snapshots.csv, cache/).
# CFBD key: put CFBD_API_KEY=<key> in ~/.Renviron (then restart R), or run
#   Sys.setenv(CFBD_API_KEY = "<key>")
# before sourcing this file.

source("R/kalshi_pull.R")
source("R/stage1_probit.R")
source("R/plots_stage1.R")
source("R/pipeline.R")
source("R/cfbd_pull.R")
source("R/game_clock.R")
source("R/stage2.R")
source("R/plots_stage2.R")
source("R/pipeline2.R")

cfg2 <- default_cfg2()
# cfg2$hist_years <- 2023:2025   # e.g. only seasons under the current clock rules

res2 <- run_stage2(cfg2)
