# The real run: everything after the pitch models, with all v2 grades,
# every season from 2015, tests from 2019. (tonight_rerun.R was the
# 2020-2026 preview.)
#
# Restart R (Session > Restart R), then from this pitch_lab folder:
#   source("final_run.R")
# Keep `caffeinate -dims` running. Roughly 6-8 hours in all; the scoreboards
# and the explorer come first, the percentiles last.

devtools::install("~/R Projects/GavinStuffGrades", upgrade = FALSE, quiet = TRUE)
library(GavinStuffGrades)
source("lab.R")

step <- function(label, expr) {
  started <- Sys.time()
  cat("\n######## ", label, " (", format(started, "%a %H:%M"), ")\n", sep = "")
  out <- force(expr)
  cat(sprintf("######## %s done in %.0f min\n", label,
              as.numeric(difftime(Sys.time(), started, units = "mins"))))
  invisible(out)
}

# ---- 1. The honest grades into the package: v2 for 2020-2026, the era
#         models for 2015-2019 (newest full-mode runs of each) ----
step("import grades", import_lab_history(getwd(), seasons = 2015:2026))

# ---- 2. Forecasts: the settings' own seasons (2015-2026) and tests (2019-2026) ----
cat("Forecast seasons:", paste(range(forecast_settings$seasons), collapse = "-"),
    "  test seasons:", paste(range(forecast_model_settings$test_seasons), collapse = "-"), "\n")

# The preview's results, kept but out of the way
for (f in c("models", "usage")) {
  old <- file.path("extra_data/forecast", f)
  if (dir.exists(old)) file.rename(old, paste0(old, "_preview_", format(Sys.time(), "%m%d_%H%M")))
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

# ---- 3. Usage (rosters start in 2020, so 2020-2026, tests 2022-2026) ----
step("pitcher days", build_pitcher_days())
step("day inputs", build_day_inputs())
step("day forecasts", run_day_forecasts())
step("usage models", run_usage_models())
step("explorer", build_forecast_explorer())

sink("reports/final_scoreboards.txt", split = TRUE)
forecast_scoreboard()
usage_scoreboard()
sink()

# ---- 4. Last, the long one ----
step("percentiles", run_ranges())
step("explorer again, with ranges", build_forecast_explorer())
sink("reports/final_percentiles.txt", split = TRUE)
forecast_calibration()
sink()
cat("\nAll done at", format(Sys.time(), "%a %H:%M"), "\n")
