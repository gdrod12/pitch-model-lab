# ============================================================================
# 06  RESULTS: status, leaderboards, comparing runs
# ============================================================================
# An "arena" is a mode + test seasons + which pitchers were scored (every
# pitcher for cross-fit runs, whatever the fold count; or a fixed holdout). Only runs in the
# same arena were tested on the same pitches, so leaderboards rank runs
# within an arena and never across them.


# ---- One row per saved run ------------------------------------------------------

describe_seasons <- function(years) {
  years <- sort(years)
  if (length(years) > 1 && all(diff(years) == 1)) paste0(min(years), "-", max(years))
  else paste(years, collapse = ",")
}

# "5 pitcher folds" or "holdout 0.2"
describe_pitcher_split <- function(config) {
  if (folds_of(config) > 1) paste(folds_of(config), "pitcher folds")
  else paste("holdout", config$pitcher_holdout)
}

# Which pitches a run was scored on. Every cross-fit run scores EVERY pitcher
# in its test seasons, whatever the number of folds, so 5-fold and 10-fold
# runs share an arena and can be compared directly.
describe_test_pitchers <- function(config) {
  if (isTRUE(config$season_folds)) return("every pitcher, LEAKY (season folds)")
  if (folds_of(config) > 1) "every pitcher" else paste("holdout", config$pitcher_holdout)
}

describe_params <- function(params) {
  if (is.character(params)) params else "custom"
}

run_catalog <- function() {
  map(all_run_ids(), function(run_id) {
    folder <- run_folder(run_id)
    config <- readRDS(file.path(folder, "config.rds"))
    info   <- readRDS(file.path(folder, "info.rds"))
    is_current <- config$name %in% names(experiments) &&
      run_id_for(config$name, config$mode) == run_id

    tibble(
      run_id     = run_id,
      experiment = config$name,
      mode       = config$mode,
      current    = is_current,
      train_on   = describe_seasons(config$train_seasons),
      test_on    = describe_seasons(config$test_seasons),
      pitchers   = describe_pitcher_split(config),
      pipeline   = config$pipeline,
      structure  = config$structure,
      params     = describe_params(config$params),
      tuning     = config$tuning,
      features   = paste(config$features, collapse = "+"),
      minutes    = info$minutes,
      created    = info$created,
      arena      = paste0(config$mode, " | test ", describe_seasons(config$test_seasons),
                          " | ", describe_test_pitchers(config))
    )
  }) |>
    list_rbind()
}

# Every test result from every run, joined to the run's description
all_results <- function() {
  ids <- all_run_ids()
  results <- map(ids, function(run_id) {
    files <- list.files(file.path(run_folder(run_id), "tests"), full.names = TRUE)
    map(files, readRDS) |> list_rbind()
  }) |>
    list_rbind()

  if (nrow(results) == 0) return(tibble())
  for (column in c("component", "metric", "se", "n")) {
    if (!column %in% names(results)) results[[column]] <- NA
  }
  left_join(results, run_catalog(), by = "run_id")
}


# ---- Leaderboards -------------------------------------------------------------------
#   leaderboard()                 one row per run: component skill + grade tests
#   leaderboard("components")     every component, ranked by held-out loss
#   leaderboard("grades")         ranked by how well the grade predicts run value
# Filter with mode = "full", arena = "...", or include_old = TRUE for runs of
# experiment versions you've since edited.

leaderboard <- function(view = "summary", mode = NULL, arena = NULL, include_old = FALSE) {
  results <- all_results()
  if (nrow(results) == 0) {
    message("No results yet. Try run_pending(\"quick\").")
    return(invisible(tibble()))
  }
  results <- filter(results, status == "ok")
  if (!include_old)    results <- filter(results, current)
  if (!is.null(mode))  results <- filter(results, .data$mode %in% !!mode)
  if (!is.null(arena)) results <- filter(results, .data$arena %in% !!arena)

  switch(view,
    summary    = leaderboard_summary(results),
    components = leaderboard_components(results),
    grades     = leaderboard_grades(results),
    stop("view must be 'summary', 'components' or 'grades'")
  )
}

# Small helpers so leaderboards work even before every kind of test exists
add_missing_columns_na <- function(df, columns) {
  for (column in setdiff(columns, names(df))) df[[column]] <- NA_real_
  df
}
sort_by_grade <- function(df) {
  if ("predicts_other_half_r" %in% names(df)) arrange(df, arena, desc(predicts_other_half_r))
  else arrange(df, arena)
}

leaderboard_components <- function(results) {
  results |>
    filter(test == "component_metrics") |>
    select(arena, component, experiment, metric, value, se) |>
    pivot_wider(names_from = metric, values_from = c(value, se)) |>
    rename_with(function(x) str_remove(x, "^value_")) |>
    add_missing_columns_na(c("log_loss", "rmse", "se_log_loss", "se_rmse")) |>
    mutate(loss = coalesce(.data$log_loss, .data$rmse),
           loss_se = coalesce(.data$se_log_loss, .data$se_rmse)) |>
    group_by(arena, component) |>
    arrange(loss, .by_group = TRUE) |>
    mutate(rank = row_number(),
           # within one standard error of the best = not clearly worse
           near_best = loss <= first(loss) + first(loss_se)) |>
    ungroup() |>
    select(arena, component, rank, experiment, loss, loss_se, near_best,
           any_of(c("skill", "auc", "r2")))
}

leaderboard_grades <- function(results) {
  results |>
    filter(str_starts(test, "grade_")) |>
    select(arena, experiment, metric, value) |>
    distinct(arena, experiment, metric, .keep_all = TRUE) |>
    pivot_wider(names_from = metric, values_from = value) |>
    sort_by_grade()
}

leaderboard_summary <- function(results) {
  components <- results |>
    filter(test == "component_metrics", metric %in% c("skill", "r2")) |>
    mutate(column = paste0(component, "_", metric)) |>
    select(run_id, column, value) |>
    pivot_wider(names_from = column, values_from = value)

  grades <- results |>
    filter(metric %in% c("stability_r", "predicts_other_half_r", "predicts_next_season_r")) |>
    select(run_id, metric, value) |>
    distinct(run_id, metric, .keep_all = TRUE) |>
    pivot_wider(names_from = metric, values_from = value)

  run_catalog() |>
    filter(run_id %in% results$run_id) |>
    select(arena, experiment, train_on, pitchers, structure, params, tuning, minutes, run_id) |>
    left_join(components, by = "run_id") |>
    left_join(grades, by = "run_id") |>
    sort_by_grade() |>
    relocate(run_id, .after = last_col())
}


# ---- Find a run by experiment name or run ID --------------------------------------------

resolve_run <- function(x, mode = "quick") {
  if (x %in% all_run_ids()) return(x)
  run_id <- run_id_for(x, mode)
  if (!run_is_complete(run_id)) {
    stop("'", x, "' hasn't been run in ", mode, " mode yet (run_experiment(\"", x,
         "\", \"", mode, "\")).", call. = FALSE)
  }
  run_id
}

# Everything about one run, printed
show_run <- function(x, mode = "quick") {
  run_id <- resolve_run(x, mode)
  run    <- load_run(run_id)
  cat("\n", run_id, "\n", strrep("=", nchar(run_id)), "\n", sep = "")
  cat(sprintf("trained on %s, tested on %s with %s (%s test pitchers, %s pitches), %.1f min\n",
              describe_seasons(run$config$train_seasons),
              describe_seasons(run$config$test_seasons),
              describe_pitcher_split(run$config),
              run$info$test_pitchers, format(run$info$test_rows, big.mark = ","),
              run$info$minutes))
  cat("pipeline:", run$config$pipeline, "| structure:", run$config$structure,
      "| params:", describe_params(run$config$params), "| tuning:", run$config$tuning, "\n")
  cat("features:", paste(run$config$features, collapse = ", "), "\n")
  if (length(run$info$features_dropped) > 0) {
    cat("left out (no data in training seasons):",
        paste(run$info$features_dropped, collapse = ", "), "\n")
  }
  cat("\nModels:\n")
  print(run$info$models)
  cat("\nTest results:\n")
  all_results() |>
    filter(run_id == !!run_id) |>
    select(test, status, component, metric, value, se, note) |>
    mutate(value = signif(value, 4), se = signif(se, 3)) |>
    as.data.frame() |>
    print(row.names = FALSE, right = FALSE)
  invisible(run)
}


# ---- Player ratings ---------------------------------------------------------------------
# The pitch grade for every pitcher (or every pitcher's pitch type) in a run's
# test seasons. With location + count features this is a Pitching+ style
# grade; with stuff-only features (e.g. "stuff_only") it's Stuff+ style.
# For every component of the grade, use rating_breakdown() instead.
#
#   grade_vs_all    100 = the average pitch that season (10 points = 1 SD)
#   grade_vs_type   100 = the average pitch of the same type. By pitcher, this
#                   is mix-adjusted: how good his pitches are for their types
#   xruns_saved_*   expected runs saved per 100 pitches (positive = good)
#   runs_saved_*    what actually happened (noisy!)
#
#   player_ratings("baseline")                        by pitcher
#   player_ratings("baseline", by = "pitch_type")     by pitcher and pitch type
#   player_ratings("stuff_only", min_pitches = 500)

player_ratings <- function(x, mode = "quick", by = "pitcher", min_pitches = 300) {
  if (!by %in% c("pitcher", "pitch_type")) stop('by must be "pitcher" or "pitch_type"')
  run <- load_run(resolve_run(x, mode))
  groups <- c("game_year", "pitcher", "player_name", if (by == "pitch_type") "pitch_type")

  plus <- function(v) round(100 + 10 * (v - mean(v)) / sd(v))

  run$predictions |>
    filter(!is.na(xrv)) |>
    mutate(xrv_vs_all    = xrv - mean(xrv),
           actual_vs_all = delta_run_exp - mean(delta_run_exp, na.rm = TRUE),
           .by = game_year) |>
    mutate(xrv_vs_type    = xrv - mean(xrv),
           actual_vs_type = delta_run_exp - mean(delta_run_exp, na.rm = TRUE),
           .by = c(game_year, pitch_type)) |>
    summarise(
      pitches             = n(),
      xruns_saved_vs_all  = -100 * mean(xrv_vs_all),
      xruns_saved_vs_type = -100 * mean(xrv_vs_type),
      runs_saved_vs_all   = -100 * mean(actual_vs_all, na.rm = TRUE),
      runs_saved_vs_type  = -100 * mean(actual_vs_type, na.rm = TRUE),
      .by = all_of(groups)
    ) |>
    filter(pitches >= min_pitches) |>
    mutate(grade_vs_all  = plus(xruns_saved_vs_all), .by = game_year) |>
    mutate(grade_vs_type = plus(xruns_saved_vs_type),
           .by = all_of(intersect(c("game_year", "pitch_type"), groups))) |>
    mutate(across(c(starts_with("xruns_saved"), starts_with("runs_saved")),
                  function(v) round(v, 2))) |>
    relocate(grade_vs_all, grade_vs_type, .after = player_name) |>
    arrange(game_year, desc(if (by == "pitch_type") grade_vs_type else grade_vs_all))
}


# ---- Is one run really better than another? ---------------------------------------------
# Compares two runs pitch by pitch on the same test pitches. The difference in
# loss is resampled by pitcher, so `z` says whether the gap is bigger than
# luck: |z| above about 2 is a real difference.

compare_runs <- function(a, b, mode = "quick") {
  run_a <- load_run(resolve_run(a, mode))
  run_b <- load_run(resolve_run(b, mode))

  same_tests <- identical(sort(run_a$config$test_seasons), sort(run_b$config$test_seasons)) &&
    describe_test_pitchers(run_a$config) == describe_test_pitchers(run_b$config)
  if (!same_tests) stop("These runs were tested on different pitches (different arena).")

  reps   <- lab$modes[[run_a$config$mode]]$bootstrap_reps
  shared <- intersect(pipelines[[run_a$config$pipeline]], pipelines[[run_b$config$pipeline]])
  if (length(shared) == 0) stop("These runs share no components.")

  map(shared, function(component) {
    spec   <- components[[component]]
    column <- paste0("pred_", component)
    rows <- spec$rows(run_a$predictions) |>
      select(pitch_id, pitcher, y = all_of(spec$label), pred_a = all_of(column)) |>
      inner_join(select(run_b$predictions, pitch_id, pred_b = all_of(column)), by = "pitch_id") |>
      filter(!is.na(pred_a), !is.na(pred_b))

    pitch_loss <- function(y, p) {
      if (spec$objective == "binary:logistic") {
        p <- pmin(pmax(p, 1e-15), 1 - 1e-15)
        -(y * log(p) + (1 - y) * log(1 - p))
      } else {
        (y - p)^2
      }
    }
    difference <- pitch_loss(rows$y, rows$pred_b) - pitch_loss(rows$y, rows$pred_a)
    se <- pitcher_bootstrap_se(difference, rows$pitcher, reps)

    tibble(component = component,
           loss = if (spec$objective == "binary:logistic") "log loss" else "squared error",
           a = mean(pitch_loss(rows$y, rows$pred_a)),
           b = mean(pitch_loss(rows$y, rows$pred_b)),
           b_minus_a = mean(difference), se = se, z = mean(difference) / se,
           verdict = case_when(z < -2 ~ "b better", z > 2 ~ "a better", TRUE ~ "no clear difference"))
  }) |>
    list_rbind()
}


# ---- Housekeeping ------------------------------------------------------------------------

# Runs made by experiment versions you've since edited (or deleted).
# Lists them; set delete = TRUE to remove them from disk.
clean_old_runs <- function(delete = FALSE) {
  old <- run_catalog() |> filter(!current)
  if (nrow(old) == 0) {
    message("No old runs.")
    return(invisible(old))
  }
  print(select(old, run_id, created))
  if (delete) {
    unlink(run_folder(old$run_id), recursive = TRUE)
    message("Deleted ", nrow(old), " old run(s).")
  } else {
    message("These are from old experiment versions. clean_old_runs(delete = TRUE) removes them.")
  }
  invisible(old)
}


# ---- Status: what you see when you source lab.R --------------------------------------------

status <- function() {
  cat("\n=========================== PITCH MODEL LAB ===========================\n")

  seasons <- available_seasons()
  cat("Data:        ", if (length(seasons)) describe_seasons(seasons) else "none found",
      " (in ", lab$data_folder, "/)\n", sep = "")

  # Experiments and which modes they've been run in
  cat("Experiments: ", length(experiments), " defined in experiments.R\n\n", sep = "")
  table <- tibble(experiment = names(experiments)) |>
    mutate(
      quick = map_chr(experiment, function(n) if (run_is_complete(run_id_for(n, "quick"))) "done" else "-"),
      full  = map_chr(experiment, function(n) if (run_is_complete(run_id_for(n, "full")))  "done" else "-"),
      description = map_chr(experiment, function(n) str_trunc(experiments[[n]]$description, 45))
    )
  print(as.data.frame(table), row.names = FALSE, right = FALSE)

  # Anything needing attention
  ids <- all_run_ids()
  missing_tests <- sum(map_int(ids, function(id) length(tests_missing(id))))
  if (missing_tests > 0) {
    cat("\n", missing_tests, " test result(s) missing -> run_tests()\n", sep = "")
  }
  errors <- all_results()
  if (nrow(errors) > 0) {
    errors <- filter(errors, status == "error", current)
    if (nrow(errors) > 0) {
      cat("\nTests with errors:\n")
      print(select(errors, experiment, mode, test, note))
    }
  }

  # Top of the leaderboard in each arena
  board <- suppressMessages(leaderboard())
  if (nrow(board) > 0) {
    cat("\nLeaderboard (best grade first; full table: leaderboard()):\n")
    board |>
      group_by(arena) |>
      slice_head(n = 5) |>
      ungroup() |>
      select(arena, experiment, any_of(c("predicts_other_half_r", "stability_r",
                                         "whiff_skill", "swing_skill"))) |>
      mutate(across(where(is.numeric), function(x) round(x, 3))) |>
      as.data.frame() |>
      print(row.names = FALSE, right = FALSE)
  }

  pending <- sum(table$quick == "-")
  cat("\nNext: ",
      if (pending > 0) paste0("run_pending(\"quick\") [", pending, " pending]  |  ") else "",
      "build_reports()  |  show_options()\n", sep = "")
  cat("=======================================================================\n")
  invisible(NULL)
}
