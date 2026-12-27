# ============================================================================
# TUNING ROUND 1: max_depth x pitcher_cap x pitchers_per_leaf
# ============================================================================
# Overnight, from a Terminal in the pitch_lab folder (keeps the Mac awake):
#
#     caffeinate -i Rscript run_tuning.R
#
# or in RStudio: open this file, then "Source as Background Job".
#
# What it does:
#   1. Leaf check on your current honest no-location model: how often a leaf
#      is mostly one pitcher (a few minutes)
#   2. The search: 80 settings + your preset, for each of the 5 models, each
#      scored on pitchers the model never trained on; then 20 honest folds
#      with each model's winner (quick mode, many hours)
#   3. Saves the results in reports/:
#        tuning_leaf_check.csv   step 1
#        tuning_results.csv      every setting tried, best first
#        tuning_winners.csv      the winning setting per model
#        tuning_heatmap.png      where each model bottoms out

source("lab.R")

# ---- 1. Leaf check on the current model ----------------------------------------------
before <- map(c("swing", "called_strike", "whiff", "in_play", "xwoba"), function(component) {
  tryCatch(leaf_check("all_seasons_20_folds_blind", mode = "full", component = component)$summary,
           error = function(e) { message("!! leaf check ", component, ": ", conditionMessage(e)); NULL })
}) |> list_rbind()
write_csv(before, file.path(lab$reports_folder, "tuning_leaf_check.csv"))
print(before)

# ---- 2. The search, then 20 honest folds with the winners ----------------------------
run_experiment("tune_blind_pitcher_rule", mode = "quick")

# ---- 3. Results -----------------------------------------------------------------------
write_csv(tuning_results("tune_blind_pitcher_rule"),
          file.path(lab$reports_folder, "tuning_results.csv"))
write_csv(tuning_winners("tune_blind_pitcher_rule"),
          file.path(lab$reports_folder, "tuning_winners.csv"))
ggsave(file.path(lab$reports_folder, "tuning_heatmap.png"),
       plot_tuning("tune_blind_pitcher_rule"), width = 14, height = 10)

print(tuning_winners("tune_blind_pitcher_rule"))
message("Done. Results are in reports/ (tuning_*.csv and tuning_heatmap.png).")
