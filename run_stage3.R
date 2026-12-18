# run_stage3.R
# Stage 3: empirical spread -> moneyline transfer function (no normal).
# Needs the CFBD key (see run_stage2.R). Stage 1/2 outputs in out/ are used
# for the Kalshi check if present; the model itself only needs CFBD history.
# First run: ~20 CFBD drive calls (lines are already cached from stage 2).
#
# After it runs, price anything with:
#   tab <- readRDS("out/transfer_model.rds")
#   fair_moneyline(tab, spread = -3.5, price = -110, price_opp = -110)            # pregame
#   fair_moneyline(tab, spread = -3.5, price = -120, price_opp = +100,
#                  tau = 0.4, margin_now = 3)                                     # live: 24 min left, up 3

for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "cfbd_pull", "game_clock",
            "stage2", "plots_stage2", "pipeline2", "history", "empirical_transfer", "stage3",
            "plots_stage3", "pipeline3")) {
  source(file.path("R", paste0(f, ".R")))
}

cfg3 <- default_cfg3()
res3 <- run_stage3(cfg3)
