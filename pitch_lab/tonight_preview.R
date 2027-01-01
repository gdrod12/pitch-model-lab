# Tonight's preview: everything after the pitch models, run with what's
# already finished, while run_v2_overnight.R keeps going in the other window.
#
# How it differs from the real thing (redo with the real thing once the
# overnight runs finish; that's run list steps 1-3):
#   - Stuff grades: the new v2 no-location run (finished today).
#   - Pitching grades: the OLD full run (the v2 one is still training).
#   - Seasons 2020-2026 only, testing 2022-2026 (the 2015-2019 grades
#     aren't trained yet).
# Everything else is the new code: gap park factor and ERA-, no ridge,
# full percentiles, leverage index, run value forecasts every pitcher-day,
# scaling last, both starter innings forecasts.
#
# Run it in a NEW R session (Session > New Session), from this pitch_lab folder:
#   source("tonight_preview.R")
# Uses 3 threads so the overnight run keeps most of the Mac. Each step
# prints how long it took. Roughly 2-3 hours in all; the percentiles step
# is the long one and runs last, after the scoreboards are already printed.

devtools::install("~/R Projects/GavinStuffGrades", upgrade = FALSE, quiet = TRUE)
library(GavinStuffGrades)
source("lab.R")
lab$n_threads <- 3

step <- function(label, expr) {
  started <- Sys.time()
  cat("\n######## ", label, " (", format(started, "%H:%M"), ")\n", sep = "")
  out <- force(expr)
  cat(sprintf("######## %s done in %.0f min\n", label,
              as.numeric(difftime(Sys.time(), started, units = "mins"))))
  invisible(out)
}

# ---- 1. Grades into the package (v2 stuff + old pitching, 2020-2026) ----
step("import grades", import_lab_history(
  getwd(), seasons = 2020:2026,
  runs = list(modern = c(stuff    = "all_seasons_20_folds_blind_v2__full__515f098e",
                         pitching = "all_seasons_20_folds__full__48e6efdb"))))

# ---- 2. Forecasts (new code, 2020-2026, test 2022-2026) ----
forecast_settings$seasons <- 2020:2026
forecast_model_settings$test_seasons <- 2022:2026
usage_model_settings$test_seasons <- 2022:2026

# Keep the old results, out of the way (only the first time)
for (f in c("models", "usage")) {
  old <- file.path("extra_data/forecast", f)
  if (dir.exists(old) && !dir.exists(paste0(old, "_v1"))) file.rename(old, paste0(old, "_v1"))
}

step("park factors", build_park_factors())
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

# ---- 3. Usage ----
step("pitcher days", build_pitcher_days())
step("day inputs", build_day_inputs())
step("day forecasts", run_day_forecasts())
step("usage models", run_usage_models())

# ---- The scoreboards (also saved to a text file to send to Claude) ----
sink("reports/tonight_preview_scoreboards.txt", split = TRUE)
forecast_scoreboard()
usage_scoreboard()
print(usage_today("STL", "2024-06-05"))
sink()

# ---- 4. Last, the long one: percentiles (about 2 hours) ----
step("percentiles", run_ranges())
sink("reports/tonight_preview_percentiles.txt", split = TRUE)
forecast_calibration()
sink()
cat("\nAll done. Scoreboards: reports/tonight_preview_scoreboards.txt\n")
