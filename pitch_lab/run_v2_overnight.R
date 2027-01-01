# Overnight: the rest of the v2 lab runs, one after another (~2 hours each).
#
# Run it as an RStudio Background Job so the console stays free:
#   Background Jobs tab > Start Background Job > pick this file,
#   working directory = this pitch_lab folder.
# Keep `caffeinate -dims` running in a Terminal tab so the Mac stays awake.
#
# A run that fails is reported and skipped; the rest still go. Finished runs
# are skipped if you start it again.

source("lab.R")

overnight <- c(
  "all_seasons_20_folds_v2",           # full model (Pitching+ comparison)
  "era_2015_2019_20_folds_blind_v2",   # 2015-2019 era, no location
  "era_2015_2019_20_folds_v2",         # 2015-2019 era, full
  "leaky_blind_season_folds_v2",       # leak tests
  "leaky_chain_season_folds_v2",
  "all_seasons_in_sample_blind_v2",
  "all_seasons_in_sample_v2"
)

for (name in overnight) {
  cat("\n\n######## ", name, " — started ", format(Sys.time(), "%a %H:%M"), " ########\n", sep = "")
  tryCatch(run_experiment(name, "full"),
           error = function(e) cat("!!!! ", name, " FAILED: ", conditionMessage(e), "\n", sep = ""))
}
cat("\n\nAll done at ", format(Sys.time(), "%a %H:%M"), "\n", sep = "")
