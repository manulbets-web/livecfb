# run_efficiency.R
# Which market is more efficient on Kalshi: the spread ladder or the moneyline?
# Needs stage 2 outputs (out/stage2_snapshots.csv). No API calls.
source("R/efficiency.R")
eff <- run_efficiency("out")
