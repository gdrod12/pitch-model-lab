# ============================================================================
# 03  EXPERIMENTS: building, checking and identifying configurations
# ============================================================================

# Make an experiment by changing only what differs from the default.
#   experiment(description = "...", structure = "by_pitch_group")
experiment <- function(..., based_on = default_experiment) {
  modifyList(based_on, list(...))
}

# Look up an experiment by name from experiments.R
get_experiment <- function(name) {
  if (!name %in% names(experiments)) {
    stop("No experiment called '", name, "'. Defined: ",
         paste(names(experiments), collapse = ", "), call. = FALSE)
  }
  experiments[[name]]
}


# ---- Check an experiment before spending time on it ----------------------------
# Every problem is listed at once, with the valid choices, so typos are easy to fix.

check_experiment <- function(name, config = get_experiment(name)) {
  problems <- character()
  complain <- function(...) problems <<- c(problems, paste0(...))

  have <- available_seasons()
  for (field in c("train_seasons", "test_seasons")) {
    missing <- setdiff(config[[field]], have)
    if (length(missing) > 0) {
      complain(field, ": no data for ", paste(missing, collapse = ", "))
    }
  }
  if (isTRUE(config$season_folds) && !setequal(config$train_seasons, config$test_seasons)) {
    complain("season_folds = TRUE needs train_seasons and test_seasons to be the same seasons")
  }
  if (isTRUE(config$season_folds) && folds_of(config) > 1) {
    complain("season_folds = TRUE replaces pitcher folds: set pitcher_folds = 1")
  }
  folds <- folds_of(config)
  if (!is.numeric(folds) || folds < 1 || folds != round(folds)) {
    complain("pitcher_folds must be a whole number: 1 (single holdout) or 2+ (cross-fitting)")
  }
  if (folds == 1 && !(config$pitcher_holdout >= 0 && config$pitcher_holdout < 1)) {
    complain("pitcher_holdout must be between 0 and 1")
  }

  if (!config$pipeline %in% names(pipelines)) {
    complain("pipeline '", config$pipeline, "' unknown. Options: ",
             paste(names(pipelines), collapse = ", "))
  }
  if (!config$structure %in% names(structures)) {
    complain("structure '", config$structure, "' unknown. Options: ",
             paste(names(structures), collapse = ", "))
  }
  if (is.character(config$params) && !config$params %in% names(param_presets)) {
    complain("params '", config$params, "' unknown. Options: ",
             paste(names(param_presets), collapse = ", "), ", or tweak(...)")
  }
  if (!config$tuning %in% names(tuning_presets)) {
    complain("tuning '", config$tuning, "' unknown. Options: ",
             paste(names(tuning_presets), collapse = ", "))
  }
  if (!config$grade_run_values %in% grade_run_value_options) {
    complain("grade_run_values must be one of: ",
             paste(grade_run_value_options, collapse = ", "))
  }
  if (!is.null(config$fastball_baseline) && !config$fastball_baseline %in% fastball_baseline_options) {
    complain("fastball_baseline must be one of: ", paste(fastball_baseline_options, collapse = ", "))
  }
  if (!is.null(config$run_value_context) && !config$run_value_context %in% run_value_context_options) {
    complain("run_value_context must be one of: ", paste(run_value_context_options, collapse = ", "))
  }
  if (identical(config$run_value_context, "base_out") &&
      !dir.exists(file.path(lab$extra_root, "statcast_extra"))) {
    complain("run_value_context = \"base_out\" needs the extra Statcast download in ",
             file.path(lab$extra_root, "statcast_extra"), " (data_download/download_extra.R)")
  }
  unknown_tests <- setdiff(config$tests, names(test_registry))
  if (length(unknown_tests) > 0) {
    complain("unknown test(s): ", paste(unknown_tests, collapse = ", "),
             ". Options: ", paste(names(test_registry), collapse = ", "))
  }

  # Features must be groups or columns that exist in the prepared data
  known_columns <- c(
    names(readRDS(season_path(have[1]))[0, ]),     # columns in the data file
    names(derived_features), "contact", "xwoba"   # columns the lab adds
  )
  unknown_features <- setdiff(resolve_features(config$features), known_columns)
  if (length(unknown_features) > 0) {
    complain("unknown feature(s): ", paste(unknown_features, collapse = ", "),
             ". Use show_options() to see groups and columns.")
  }

  if (length(problems) > 0) {
    stop("Experiment '", name, "' has problems:\n  - ",
         paste(problems, collapse = "\n  - "), call. = FALSE)
  }
  invisible(TRUE)
}


# ---- Run IDs ---------------------------------------------------------------------
# A run is one experiment trained in one mode. Its ID includes a short
# fingerprint of everything that affects the result (the configuration and
# the mode's settings, but not the description), so editing an experiment
# makes a new run and the old one stays on disk.

config_fingerprint <- function(config, mode) {
  config$description <- NULL
  config$tests <- NULL            # tests can be added later without retraining
  # A tuning search's settings count too, so widening a search makes a new run
  if (!is.null(config$tuning) && !is.null(tuning_presets[[config$tuning]])) {
    config$tuning_settings <- tuning_presets[[config$tuning]]
  }
  substr(rlang::hash(list(config, lab$modes[[mode]])), 1, 8)
}

run_id_for <- function(name, mode) {
  paste(name, mode, config_fingerprint(get_experiment(name), mode), sep = "__")
}

run_folder <- function(run_id) file.path(lab$runs_folder, run_id)

run_is_complete <- function(run_id) {
  file.exists(file.path(run_folder(run_id), "info.rds"))
}
