# Re-run the preview with the Dec 30 fixes (opponent lineup instead of the
# batters he faced, early-season team lineups pulled toward last season,
# bigger leaves). Same 2020-2026 / test 2022-2026 setup as tonight_preview.R;
# the grades are already in the package, so that step is skipped.
#
# In the preview window (Session > Restart R first), from pitch_lab:
#   source("tonight_rerun.R")

source("lab.R")
lab$n_threads <- 3
forecast_settings$seasons <- 2020:2026
forecast_model_settings$test_seasons <- 2022:2026
usage_model_settings$test_seasons <- 2022:2026

step <- function(label, expr) {
  started <- Sys.time()
  cat("\n######## ", label, " (", format(started, "%H:%M"), ")\n", sep = "")
  out <- force(expr)
  cat(sprintf("######## %s done in %.0f min\n", label,
              as.numeric(difftime(Sys.time(), started, units = "mins"))))
  invisible(out)
}

# The first preview's results, kept but out of the way (the models skip
# anything already done, so they have to move)
for (f in c("models", "usage")) {
  old <- file.path("extra_data/forecast", f)
  if (dir.exists(old)) file.rename(old, paste0(old, "_preview1_", format(Sys.time(), "%H%M")))
}

step("lineups", build_lineup_strength())
step("outings", build_outings())
step("forecast inputs", build_forecast_inputs())
step("baselines", run_baselines())
step("time series", run_time_series())
step("xgboost", run_xgboost())
step("what helps", run_what_helps())
step("stuff vs results", run_stuff_vs_results())
step("ceilings", run_ceilings())
step("future bar", run_future_bar())
step("grade translation", run_grade_translation())
step("windows", run_windows())
step("pitcher days", build_pitcher_days())
step("day inputs", build_day_inputs())
step("day forecasts", run_day_forecasts())
step("usage models", run_usage_models())
step("explorer", build_forecast_explorer())

sink("reports/tonight_rerun_scoreboards.txt", split = TRUE)
forecast_scoreboard()
usage_scoreboard()
sink()

step("percentiles", run_ranges())
step("explorer again, with ranges", build_forecast_explorer())
sink("reports/tonight_rerun_percentiles.txt", split = TRUE)
forecast_calibration()
sink()
cat("\nAll done. Refresh reports/forecast_explorer.html\n")
