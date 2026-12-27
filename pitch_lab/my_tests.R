# ============================================================================
# YOUR OWN TESTS
# ============================================================================
# Add tests here with register_test(). Each takes a finished `run` and returns
# a table with at least `metric` and `value` columns (see R/05_tests.R for
# what's inside `run` and for the helper functions you can use).
#
# After adding one, either list its name in an experiment's `tests`, or
# compute it for every saved run at once (no retraining):
#     source("lab.R"); run_tests(tests = "whiff_rate_by_pitch_type")

# Example: how close is the average predicted whiff rate to the real one,
# for each pitch type? (A per-pitch-type calibration check.)
register_test(
  "whiff_rate_by_pitch_type",
  "Predicted minus actual whiff rate, worst pitch type",
  function(run) {
    if (!"whiff" %in% pipelines[[run$config$pipeline]]) {
      return(skip_test("this pipeline has no whiff model"))
    }
    by_type <- run$predictions |>
      filter(swing == 1, !is.na(pred_whiff)) |>
      summarise(gap = mean(pred_whiff) - mean(whiff), n = n(), .by = pitch_type) |>
      filter(n >= 200)

    tibble(
      metric = c("largest_gap", "mean_abs_gap"),
      value  = c(by_type$gap[which.max(abs(by_type$gap))], mean(abs(by_type$gap)))
    )
  }
)
