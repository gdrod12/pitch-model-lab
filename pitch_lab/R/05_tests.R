# ============================================================================
# 05  TESTS: how runs are judged (and how to add your own)
# ============================================================================
# A test is a function that takes a finished run and returns a small table:
#
#     metric | value | (optional) component | (optional) se | (optional) n
#
# Register it with register_test() and it's available everywhere: add its
# name to an experiment's `tests`, or run it on every saved run with
#     run_tests(tests = "my_test")
# Saved models and predictions are reused, so nothing is retrained.
#
# Inside a test, `run` has:
#   run$config       the experiment settings (run$config$mode, $test_seasons, ...)
#   run$info         sizes, timings, and run$info$models (one row per model)
#   run$predictions  every test pitch: outcomes, pred_<component> columns, xrv
#   run$importance   feature importance per model
#   run$run_values   the run value tables used for the grade
#
# Return skip_test("reason") when a test can't run (e.g. missing data).

test_registry <- list()

register_test <- function(name, description, fn) {
  test_registry[[name]] <<- list(description = description, fn = fn)
  invisible(name)
}

skip_test <- function(reason) {
  structure(list(reason = reason), class = "skipped_test")
}


# ---- Helpers tests can use ------------------------------------------------------

log_loss <- function(y, p, eps = 1e-15) {
  p <- pmin(pmax(p, eps), 1 - eps)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
auc <- function(y, p) {
  r  <- rank(p)
  n1 <- as.numeric(sum(y == 1))   # as.numeric: counts this big overflow integer math
  n0 <- as.numeric(sum(y == 0))
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
brier <- function(y, p) mean((p - y)^2)
rmse  <- function(y, p) sqrt(mean((y - p)^2))

# Expected calibration error: average gap between predicted and observed
# rates across 20 bins of predicted probability
ece <- function(y, p, n_bins = 20) {
  tibble(y, p) |>
    mutate(bin = ntile(p, n_bins)) |>
    summarise(gap = abs(mean(p) - mean(y)), n = n(), .by = bin) |>
    summarise(sum(gap * n) / sum(n)) |>
    pull()
}

# Standard error by resampling PITCHERS (not pitches). A pitcher's pitches
# move together, so resampling individual pitches would make the model look
# more certain than it is. `per_pitch` is a value per pitch (e.g. its loss);
# `finish` turns the resampled average into the metric (e.g. sqrt for RMSE).
pitcher_bootstrap_se <- function(per_pitch, pitcher, reps, finish = identity) {
  totals <- tibble(pitcher, per_pitch) |>
    summarise(total = sum(per_pitch), n = n(), .by = pitcher)
  resampled <- replicate(reps, {
    pick <- sample(nrow(totals), replace = TRUE)
    finish(sum(totals$total[pick]) / sum(totals$n[pick]))
  })
  sd(resampled)
}

# The training base rate (or mean) of a component, across its segments
training_base_rate <- function(run, component) {
  models <- filter(run$info$models, component == !!component)
  weighted.mean(models$base_rate, models$train_rows)
}

# A pitch-grade table: mean xRV and actual run value per group
grade_table <- function(predictions, groups) {
  predictions |>
    filter(!is.na(xrv), !is.na(delta_run_exp)) |>
    summarise(n = n(), xrv = mean(xrv), actual = mean(delta_run_exp), .by = all_of(groups))
}


# ============================================================================
# BUILT-IN TESTS
# ============================================================================

register_test(
  "component_metrics",
  "Held-out log loss / AUC / Brier / skill (RMSE / R² for regression), with pitcher-bootstrap SEs",
  function(run) {
    reps <- lab$modes[[run$config$mode]]$bootstrap_reps

    map(pipelines[[run$config$pipeline]], function(component) {
      spec <- components[[component]]
      pred_column <- paste0("pred_", component)
      rows <- spec$rows(run$predictions) |> filter(!is.na(.data[[pred_column]]))
      y    <- rows[[spec$label]]
      pred <- rows[[pred_column]]
      base <- training_base_rate(run, component)

      if (spec$objective == "binary:logistic") {
        p <- pmin(pmax(pred, 1e-15), 1 - 1e-15)
        per_pitch_loss <- -(y * log(p) + (1 - y) * log(1 - p))
        tibble(
          component = component,
          metric = c("log_loss", "auc", "brier", "skill"),
          value  = c(mean(per_pitch_loss), auc(y, pred), brier(y, pred),
                     1 - mean(per_pitch_loss) / log_loss(y, rep(base, length(y)))),
          se     = c(pitcher_bootstrap_se(per_pitch_loss, rows$pitcher, reps), NA, NA, NA),
          n      = length(y)
        )
      } else {
        squared_error <- (y - pred)^2
        tibble(
          component = component,
          metric = c("rmse", "r2"),
          value  = c(sqrt(mean(squared_error)),
                     1 - sum(squared_error) / sum((y - base)^2)),
          se     = c(pitcher_bootstrap_se(squared_error, rows$pitcher, reps, finish = sqrt), NA),
          n      = length(y)
        )
      }
    }) |>
      list_rbind()
  }
)

register_test(
  "calibration",
  "Expected calibration error (ECE) and calibration slope (1 = perfect) for each probability model",
  function(run) {
    binary <- keep(pipelines[[run$config$pipeline]],
                   function(c) components[[c]]$objective == "binary:logistic")
    if (length(binary) == 0) return(skip_test("no probability models in this pipeline"))

    map(binary, function(component) {
      spec <- components[[component]]
      pred_column <- paste0("pred_", component)
      rows <- spec$rows(run$predictions) |> filter(!is.na(.data[[pred_column]]))
      y <- rows[[spec$label]]
      p <- pmin(pmax(rows[[pred_column]], 1e-6), 1 - 1e-6)
      slope <- coef(glm(y ~ qlogis(p), family = binomial))[[2]]
      tibble(component = component, metric = c("ece", "calibration_slope"),
             value = c(ece(y, p), slope), n = length(y))
    }) |>
      list_rbind()
  }
)

register_test(
  "grade_split_half",
  "Split each test season's games in two: is xRV stable, and does it predict actual run value in the other half?",
  function(run) {
    halves <- run$predictions |>
      mutate(half = if_else(dense_rank(game_pk) %% 2 == 1, "A", "B"),
             .by = c(game_year, pitcher)) |>
      grade_table(c("game_year", "pitcher", "pitch_type", "half")) |>
      filter(n >= 50) |>
      pivot_wider(names_from = half, values_from = c(n, xrv, actual)) |>
      drop_na()

    if (nrow(halves) < 10) return(skip_test("too few pitcher-pitch types with 50+ pitches in both halves"))

    tibble(
      metric = c("stability_r", "predicts_other_half_r", "actual_predicts_other_half_r", "groups"),
      value  = c(
        cor(halves$xrv_A, halves$xrv_B),
        mean(c(cor(halves$xrv_A, halves$actual_B), cor(halves$xrv_B, halves$actual_A))),
        cor(halves$actual_A, halves$actual_B),
        nrow(halves)
      )
    )
  }
)

register_test(
  "grade_next_season",
  "Does a pitcher's xRV in the test season predict his actual run value per pitch the next season?",
  function(run) {
    results <- map(run$config$test_seasons, function(year) {
      if (!(year + 1) %in% available_seasons()) return(NULL)

      this_season <- run$predictions |>
        filter(game_year == year) |>
        grade_table("pitcher") |>
        filter(n >= 300)

      next_season <- load_seasons(year + 1) |>
        filter(is_tested_pitcher(pitcher, run$config)) |>
        summarise(n_next = n(), actual_next = mean(delta_run_exp, na.rm = TRUE), .by = pitcher) |>
        filter(n_next >= 300)

      both <- inner_join(this_season, next_season, by = "pitcher")
      if (nrow(both) < 10) return(NULL)

      tibble(
        metric = c("predicts_next_season_r", "actual_predicts_next_season_r", "pitchers"),
        value  = c(cor(both$xrv, both$actual_next), cor(both$actual, both$actual_next), nrow(both)),
        season = year
      )
    }) |>
      list_rbind()

    if (nrow(results) == 0) return(skip_test("no following season available for the test season(s)"))
    results |>
      summarise(value = mean(value), .by = metric)   # average over test seasons
  }
)

register_test(
  "grade_vs_era_fip",
  "Correlation of pitcher xRV with ERA and FIP (same and next season). Needs extra_data/pitcher_season_stats.csv",
  function(run) {
    stats_file <- file.path(lab$extra_folder, "pitcher_season_stats.csv")
    if (!file.exists(stats_file)) {
      return(skip_test(paste("add", stats_file, "with columns pitcher, season, ip, era, fip")))
    }
    stats <- read_csv(stats_file, show_col_types = FALSE) |> filter(ip >= 20)

    pitchers <- run$predictions |>
      grade_table(c("game_year", "pitcher")) |>
      filter(n >= 300) |>
      left_join(stats, by = c("pitcher", "game_year" = "season")) |>
      left_join(rename(stats, era_next = era, fip_next = fip, ip_next = ip) |>
                  mutate(season = season - 1),
                by = c("pitcher", "game_year" = "season"))

    safe_cor <- function(x, y) {
      ok <- !is.na(x) & !is.na(y)
      if (sum(ok) < 10) NA_real_ else cor(x[ok], y[ok])
    }

    # Higher xRV = worse for the pitcher, like higher ERA, so positive r is good
    tibble(
      metric = c("r_with_era", "r_with_fip", "r_with_next_era", "r_with_next_fip",
                 "actual_rv_r_with_next_era", "pitchers"),
      value  = c(safe_cor(pitchers$xrv, pitchers$era), safe_cor(pitchers$xrv, pitchers$fip),
                 safe_cor(pitchers$xrv, pitchers$era_next), safe_cor(pitchers$xrv, pitchers$fip_next),
                 safe_cor(pitchers$actual, pitchers$era_next), sum(!is.na(pitchers$era)))
    )
  }
)


# ============================================================================
# RUNNING TESTS
# ============================================================================

all_run_ids <- function() {
  folders <- list.dirs(lab$runs_folder, full.names = FALSE, recursive = FALSE)
  folders[map_lgl(folders, run_is_complete)]
}

load_run <- function(run_id) {
  folder <- run_folder(run_id)
  list(
    run_id      = run_id,
    config      = readRDS(file.path(folder, "config.rds")),
    info        = readRDS(file.path(folder, "info.rds")),
    predictions = readRDS(file.path(folder, "predictions.rds")),
    importance  = readRDS(file.path(folder, "importance.rds")),
    run_values  = readRDS(file.path(folder, "run_values.rds"))
  )
}

# Which tests a run should have: the ones its experiment lists now (if the
# experiment still has the same configuration) plus the ones it was run with
tests_wanted <- function(run_id) {
  config <- readRDS(file.path(run_folder(run_id), "config.rds"))
  wanted <- config$tests
  if (config$name %in% names(experiments) &&
      run_id_for(config$name, config$mode) == run_id) {
    wanted <- union(wanted, experiments[[config$name]]$tests)
  }
  wanted
}

test_file <- function(run_id, test) {
  file.path(run_folder(run_id), "tests", paste0(test, ".rds"))
}

# A test is done if it has a saved result that wasn't "skipped". Skipped
# tests are tried again, because what they needed (like next season's data)
# may exist now.
test_is_done <- function(run_id, test) {
  file <- test_file(run_id, test)
  file.exists(file) && readRDS(file)$status[1] != "skipped"
}

tests_missing <- function(run_id) {
  wanted <- tests_wanted(run_id)
  wanted[!file.exists(test_file(run_id, wanted))]
}

# Run tests on saved runs. By default: every run, every test it's missing
# (including ones skipped before, e.g. next-season tests once that season exists).
#   run_tests()                                   fill in anything missing
#   run_tests(tests = "grade_vs_era_fip")         add one test to every run
#   run_tests(tests = "calibration", force = TRUE)   recompute one test everywhere
#   run_tests("baseline__quick__1a2b3c4d", force = TRUE)   recompute one run
run_tests <- function(run_ids = all_run_ids(), tests = NULL, force = FALSE) {
  for (run_id in run_ids) {
    # The tests you named, or (by default) every test this run should have
    to_run <- if (is.null(tests)) tests_wanted(run_id) else tests
    if (!force) to_run <- to_run[!map_lgl(to_run, function(t) test_is_done(run_id, t))]
    if (length(to_run) == 0) next

    run <- load_run(run_id)
    dir.create(file.path(run_folder(run_id), "tests"), showWarnings = FALSE)

    for (test in to_run) {
      if (!test %in% names(test_registry)) {
        message("  unknown test '", test, "' (skipped)")
        next
      }
      outcome <- tryCatch(test_registry[[test]]$fn(run),
                          error = function(e) e)

      result <- if (inherits(outcome, "error")) {
        tibble(status = "error", note = conditionMessage(outcome))
      } else if (inherits(outcome, "skipped_test")) {
        tibble(status = "skipped", note = outcome$reason)
      } else {
        mutate(outcome, status = "ok", note = NA_character_)
      }

      result <- result |>
        mutate(run_id = run_id, test = test, computed = Sys.time(), .before = 1)
      saveRDS(result, test_file(run_id, test))
      message(sprintf("  test %-20s %s", test, result$status[1]))
    }
  }
  invisible(NULL)
}
