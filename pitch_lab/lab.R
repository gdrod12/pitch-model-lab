# ============================================================================
# PITCH MODEL LAB
# ============================================================================
# Start every session here:
#
#     source("lab.R")
#
# It loads the lab's code and the experiments, then prints where things stand:
# which seasons of data you have, which experiments have been run, and the
# current leaderboard. The everyday commands:
#
#     run_experiment("all_seasons_20_folds_blind", mode = "full")   # build one model
#     run_pending("quick")       # build every experiment not yet run
#     build_reports()            # rebuild the HTML reports in reports/
#     build_pitcher_leaderboard()  # every pitcher-season, every grade, one sortable page
#     leaderboard()              # every run, ranked
#     show_options()             # every choice an experiment can make
#
# README.md tells the story of the project and explains every file.

library(tidyverse)
library(xgboost)

# The lab's machinery, in order (settings first, SHAP last)
for (file in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) {
  source(file)
}

# Your custom tests (optional) and the experiments
if (file.exists("my_tests.R")) source("my_tests.R")
source("experiments.R")

status()
