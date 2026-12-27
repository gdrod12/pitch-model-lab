# ============================================================================
# DEEPER TREES IN FULL MODE: max_depth 10, 8 and 12 with the pitcher rule on
# (each pitcher counts for at most 7,000 pitches, every leaf needs 2 pitchers' worth),
# then rebuild the reports
# ============================================================================
# In RStudio:  source("run_depth.R")
# Each full 20-fold run takes a few hours (deeper = slower), so this is an
# overnight job. Finished runs are skipped, so it's safe to stop and restart.
# Results: reports/fangraphs_comparison.html, rows "No-location model, pitcher rule, depth N".

source("lab.R")

for (name in c("all_seasons_20_folds_blind_depth10",   # most likely to help, first
               "all_seasons_20_folds_blind_depth8",
               "all_seasons_20_folds_blind_depth12")) {
  started <- Sys.time()
  tryCatch(run_experiment(name, mode = "full"),
           error = function(e) message("\n!! ", name, " failed: ", conditionMessage(e), "\n"))
  message(sprintf("== %s finished at %s (%.0f min) ==", name, format(Sys.time(), "%a %H:%M"),
                  as.numeric(difftime(Sys.time(), started, units = "mins"))))
}

build_reports(open = FALSE)
message("Done. Open reports/fangraphs_comparison.html, section 4.")
