# run_update.R
# One command to bring everything up to date:
#   1. refresh the Kalshi listing and pull every game that isn't cached yet
#      (new games since the last run, plus games whose winner market was dated a
#      day off and so was skipped before)
#   2. redo the clock join (CFBD play-by-play by week) and the efficiency tests
#   3. run the timing tests: which market moves first
# Needs CFBD_API_KEY in the environment. Resumable: rerun it if it stops.

for (f in c("kalshi_pull", "stage1_probit", "plots_stage1", "pipeline", "cfbd_pull", "game_clock",
            "stage2", "plots_stage2", "pipeline2", "efficiency", "universe", "leadership")) {
  source(file.path("R", paste0(f, ".R")))
}
if (!nzchar(Sys.getenv("CFBD_API_KEY"))) stop("Set CFBD_API_KEY first: Sys.setenv(CFBD_API_KEY = \"...\")")

cfg <- default_cfg_u()
# cfg$kalshi_rate <- 10       # lower this if Kalshi returns rate-limit errors
res_u <- run_universe(cfg)
res_lead <- run_leadership(cfg$out_dir)
