# run_leadership.R
# Which Kalshi market moves first in-game, the moneyline or the spread ladder?
# Needs out_universe/ from run_universe.R. No API calls; takes a minute or two.
#
# Outputs (out_universe/): leadership_summary.png, leadership_message.txt,
# leadership_{cross_lag,solo_moves,score_reaction,granger,by_sample}_{local,fit}.csv

source(file.path("R", "efficiency.R"))
source(file.path("R", "leadership.R"))
res_lead <- run_leadership("out_universe")
