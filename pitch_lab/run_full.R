# ============================================================================
# RUN THE KEY MODELS IN FULL MODE, THEN REBUILD THE REPORTS
# ============================================================================
# Full mode trains on every pitch (no 300k sample). Best run from a Terminal,
# in the pitch_lab folder, so the Mac stays awake:
#
#     caffeinate -i Rscript run_full.R
#
# or in RStudio: open this file, then "Source as Background Job".
#
# Finished runs are skipped, so it's safe to stop and restart any time (a
# half-finished run starts over). Each run prints its time when it's done.

source("lab.R")

full_mode_runs <- c(
  # The honest grades (chapter 3 of experiments.R)
  "all_seasons_20_folds_blind",          # no-location model, vs. Stuff+
  "all_seasons_20_folds",                # full model, vs. Pitching+
  "pure_stuff_20_folds",                 # pitch physics only
  "all_seasons_20_folds_direct",         # run-value target
  "all_seasons_20_folds_direct_blind",
  "all_seasons_20_folds_edges_z",

  # Cheat 1: saw the pitcher's other seasons (chapter 5)
  "leaky_chain_season_folds",
  "leaky_blind_season_folds",
  "leaky_pure_stuff_season_folds",
  "leaky_direct_season_folds",
  "leaky_direct_blind_season_folds",

  # Cheat 2: saw everything, the graded season included (chapter 5)
  "all_seasons_in_sample",
  "all_seasons_in_sample_blind",
  "all_seasons_in_sample_direct",
  "all_seasons_in_sample_direct_blind"
)

for (name in full_mode_runs) {
  started <- Sys.time()
  tryCatch(
    run_experiment(name, mode = "full"),
    error = function(e) message("\n!! ", name, " failed: ", conditionMessage(e), "\n")
  )
  message(sprintf("== %s finished at %s (%.0f min) ==", name, format(Sys.time(), "%a %H:%M"),
                  as.numeric(difftime(Sys.time(), started, units = "mins"))))
}

build_reports(open = FALSE)
message("Done. The reports are in the reports/ folder.")
