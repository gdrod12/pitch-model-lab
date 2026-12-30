# ============================================================================
# 12  TUNING RESULTS AND THE LEAF CHECK
# ============================================================================
# After a run with tuning (e.g. tuning = "pitcher_grid"):
#
#   tuning_results("tune_blind_pitcher_rule")    every setting tried, best first
#   tuning_winners("tune_blind_pitcher_rule")    the winning setting per component
#   plot_tuning("tune_blind_pitcher_rule")       heat map: where each component bottoms out
#
# And for any saved model, the leaf check (did a leaf end up being one pitcher?):
#
#   leaf_check("all_seasons_20_folds_blind", component = "whiff")
#   leaf_check("tune_blind_pitcher_rule", component = "whiff", min_pitchers = 2, min_pitches = 20)
#
# Hyperparameters tuned by "pitcher_grid":
#   max_depth          how many questions in a row a tree can ask
#   pitcher_cap        the most pitches any one pitcher counts for
#   pitchers_per_leaf  how many pitchers' worth of pitches every leaf needs
# Scores are log loss (yes/no models) or RMSE (xwOBA) on pitchers the model
# never trained on: lower is better. vs_preset is the change against your
# preset as given (candidate 1): -0.010 means 1% better.


# ---- Tuning results ---------------------------------------------------------------

tuning_results <- function(x, mode = "quick") {
  file <- file.path(run_folder(resolve_run(x, mode)), "tuning.rds")
  if (!file.exists(file)) stop("This run didn't use tuning.", call. = FALSE)
  readRDS(file) |>
    relocate(component, segment) |>
    arrange(component, segment, cv_score)
}

tuning_winners <- function(x, mode = "quick") {
  tuning_results(x, mode) |>
    slice_min(cv_score, n = 1, with_ties = FALSE, by = c(component, segment))
}

plot_tuning <- function(x, mode = "quick") {
  results <- tuning_results(x, mode) |>
    filter(!is.na(pitcher_cap), !is.na(pitchers_per_leaf), !is.na(max_depth))
  if (nrow(results) == 0) stop("No pitcher-rule search in this run.", call. = FALSE)

  results |>
    mutate(change = 100 * vs_preset,
           pitchers_per_leaf = paste(pitchers_per_leaf, "pitcher(s) per leaf"),
           best = cv_score == min(cv_score), .by = c(component, segment)) |>
    ggplot(aes(factor(max_depth), factor(pitcher_cap), fill = change)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = sprintf("%+.2f%%", change), fontface = if_else(best, "bold", "plain")),
              size = 3) +
    facet_grid(component ~ pitchers_per_leaf) +
    scale_fill_gradient2(low = "#d9480f", mid = "white", high = "#1c64c4", midpoint = 0) +
    labs(x = "max_depth", y = "pitcher_cap (pitches)", fill = "vs. preset (%)",
         title = "Tuning: score on unseen pitchers vs. your preset (orange = better, bold = best)") +
    theme_minimal()
}


# ---- The leaf check ------------------------------------------------------------------
# Runs one fold's training pitches back through its saved model and records which
# leaf each pitch lands in, in every tree. A leaf passes if at least `min_pitchers`
# different pitchers each have at least `min_pitches` pitches in it.
#
# Returns a list:
#   summary   share of leaves that fail, and share of pitches sitting in them
#   pitchers  the pitchers who most often make up most of a failing leaf
#
# Counts come from a sample of the training pitches (max_rows) and are scaled up,
# so they're estimates. Only works for runs with structure = "single".

leaf_check <- function(x, mode = "quick", component = "whiff", fold = 1,
                       min_pitchers = 2, min_pitches = 20, max_rows = 300000,
                       trees_per_chunk = 50) {
  run_id <- resolve_run(x, mode)
  config <- readRDS(file.path(run_folder(run_id), "config.rds"))
  info   <- readRDS(file.path(run_folder(run_id), "info.rds"))
  spec   <- components[[component]]
  model_file <- file.path(run_folder(run_id), "models",
                          paste0(component, "__all__fold", fold, ".rds"))
  if (!file.exists(model_file)) stop("No model at ", model_file, call. = FALSE)
  booster  <- readRDS(model_file)
  features <- info$features_used

  # The pitches this fold's model trained on
  train <- apply_data_options(load_seasons(config$train_seasons), config)
  train <- if (isTRUE(config$season_folds)) {
    filter(train, coalesce(match(game_year, config$test_seasons), 0L) != fold)
  } else if (folds_of(config) > 1) {
    filter(train, pitcher_fold(pitcher, folds_of(config)) != fold)
  } else if (config$pitcher_holdout > 0) {
    filter(train, !is_test_pitcher(pitcher, config$pitcher_holdout))
  } else {
    train
  }
  rows  <- spec$rows(train)
  share <- min(1, max_rows / nrow(rows))
  rows  <- sample_at_most(rows, max_rows)
  needed <- min_pitches * share                # the threshold, scaled to the sample
  d <- make_dmatrix(rows, features)

  # Trees the model actually predicts with (up to the early-stopping point)
  n_trees <- ncol(predict(booster, make_dmatrix(rows[1, ], features), predleaf = TRUE))
  leaves <- list()
  for (start in seq(1, n_trees, by = trees_per_chunk)) {
    end <- min(start + trees_per_chunk - 1, n_trees)
    leaf_index <- predict(booster[start:end], d, predleaf = TRUE)   # just these trees
    leaf_index <- matrix(leaf_index, nrow = nrow(rows))
    for (j in seq_len(ncol(leaf_index))) {
      leaves[[length(leaves) + 1]] <-
        tibble(tree = start + j - 1, leaf = leaf_index[, j], pitcher = rows$pitcher) |>
        count(tree, leaf, pitcher) |>
        summarise(pitches    = sum(n),
                  pitchers   = sum(n >= needed),
                  top_share  = max(n) / sum(n),
                  top_pitcher = pitcher[which.max(n)],
                  .by = c(tree, leaf))
    }
  }
  leaves <- list_rbind(leaves) |>
    mutate(passes = pitchers >= min_pitchers)

  names_of <- distinct(rows, pitcher, player_name)
  list(
    summary = tibble(
      run = run_id, component = component, fold = fold,
      rule = sprintf("at least %d pitchers with %d+ pitches each", min_pitchers, min_pitches),
      leaves_checked = nrow(leaves),
      share_of_leaves_failing  = mean(!leaves$passes),
      share_of_pitches_in_failing_leaves = sum(leaves$pitches[!leaves$passes]) / sum(leaves$pitches),
      median_top_pitcher_share = median(leaves$top_share)
    ),
    pitchers = leaves |>
      filter(!passes) |>
      count(pitcher = top_pitcher, name = "failing_leaves") |>
      left_join(names_of, by = "pitcher") |>
      arrange(desc(failing_leaves)) |>
      head(25)
  )
}
