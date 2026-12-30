# ============================================================================
# 04  TRAINING: run an experiment and save everything it produces
# ============================================================================
# A finished run lives in runs/<experiment>__<mode>__<fingerprint>/:
#   config.rds       the experiment exactly as it was run
#   models/          one XGBoost model per component, segment and pitcher fold
#   predictions.rds  every test pitch with every model's prediction and xRV
#   importance.rds   feature importance for every model
#   tuning.rds       random-search results (if tuning was used)
#   tests/           one file per test result
#   info.rds         timings and sizes; written last, so it marks "complete"

# Columns kept with the test predictions (for tests and plots)
prediction_columns <- c(
  "pitch_id", "fold", "game_year", "game_pk", "game_date", "pitcher", "player_name",
  "pitch_type", "pitch_group", "p_throws", "stand", "balls", "strikes",
  "description", "swing", "whiff", "called_strike", "in_play", "contact",
  "xwoba", "delta_run_exp", "plate_x", "plate_x_batter", "plate_z", "plate_z_norm",
  "base_out", "at_bat_number", "pitch_number"
)

# Hyperparameters the tuning search is allowed to change. The last two are the
# lab's own (the pitcher rule, below); the rest are XGBoost's.
tunable_params <- c("max_depth", "min_child_weight", "subsample", "colsample_bytree",
                    "lambda", "alpha", "gamma", "max_bin",
                    "pitcher_cap", "pitchers_per_leaf")


# ---- Run one experiment ---------------------------------------------------------

run_experiment <- function(name, mode = "quick", force = FALSE) {
  if (!mode %in% names(lab$modes)) stop("mode must be one of: ", paste(names(lab$modes), collapse = ", "))
  check_experiment(name)

  config   <- get_experiment(name)
  settings <- lab$modes[[mode]]
  run_id   <- run_id_for(name, mode)
  folder   <- run_folder(run_id)

  if (run_is_complete(run_id) && !force) {
    message(run_id, " is already done. Checking for missing tests...")
    run_tests(run_id)
    return(invisible(run_id))
  }

  message("\n== ", run_id, " ==")
  started <- Sys.time()
  unlink(folder, recursive = TRUE)                   # clear any half-finished attempt
  dir.create(file.path(folder, "models"), recursive = TRUE)
  set.seed(1)

  # --- 1. Data and settings
  features <- resolve_features(config$features)
  params   <- if (is.character(config$params)) param_presets[[config$params]] else config$params
  split_by <- structures[[config$structure]]
  n_folds  <- folds_of(config)
  season_mode <- isTRUE(config$season_folds)

  train_all <- apply_data_options(load_seasons(config$train_seasons), config)
  same_seasons <- identical(sort(config$test_seasons), sort(config$train_seasons))
  test_data <- if (same_seasons) train_all else apply_data_options(load_seasons(config$test_seasons), config)
  if (!season_mode) test_data <- filter(test_data, is_tested_pitcher(pitcher, config))

  # Drop features that were never recorded in the training seasons
  # (e.g. arm_angle and spin_axis before 2020): a model can't learn from a
  # column that's entirely blank. Partly-blank columns are kept.
  empty_features <- features[map_lgl(features, function(f) all(is.na(train_all[[f]])))]
  if (length(empty_features) > 0) {
    message("  not recorded in the training seasons, so left out: ",
            paste(empty_features, collapse = ", "))
    features <- setdiff(features, empty_features)
  }

  # Every pitcher gets a fold number. In round k, models train on every
  # pitcher NOT in fold k and predict the pitchers in fold k, so each test
  # pitcher is predicted by models that never saw him.
  if (season_mode) {
    # LEAKY ON PURPOSE (season_folds = TRUE): leave one SEASON out instead of
    # one group of pitchers. Round k trains on every other season, with every
    # pitcher in it, and scores season k. So a pitcher's grade comes from
    # models trained on his own other seasons, future ones included. Used to
    # measure how much leaking the pitcher inflates the numbers.
    train_all$fold <- coalesce(match(train_all$game_year, config$test_seasons), 0L)
    test_data$fold <- match(test_data$game_year, config$test_seasons)
  } else if (n_folds > 1) {
    train_all$fold <- pitcher_fold(train_all$pitcher, n_folds)
    test_data$fold <- pitcher_fold(test_data$pitcher, n_folds)
  } else {
    # Single holdout: one round. Test pitchers are removed from training.
    if (config$pitcher_holdout > 0) {
      train_all <- filter(train_all, !is_test_pitcher(pitcher, config$pitcher_holdout))
    }
    train_all$fold <- 0L
    test_data$fold <- 1L
  }

  segments <- if (is.null(split_by)) "all" else sort(unique(na.omit(train_all[[split_by]])))
  in_segment <- function(df, segment) {
    if (segment == "all") rep(TRUE, nrow(df)) else df[[split_by]] %in% segment
  }

  predictions <- test_data |>
    select(any_of(unique(c(prediction_columns, features))))
  for (component in pipelines[[config$pipeline]]) {
    predictions[[paste0("pred_", component)]] <- NA_real_
  }

  model_log  <- list()
  importance <- list()
  tuning_log <- list()

  # --- 2. Tuning (if asked): once per component and segment, on all
  #        training seasons, with pitcher-grouped cross-validation
  tuned_params <- list()
  if (!is.null(tuning_presets[[config$tuning]])) {
    for (component in pipelines[[config$pipeline]]) {
      spec <- components[[component]]
      rows <- spec$rows(train_all)
      for (segment in segments) {
        message(sprintf("  tuning %-14s %s", component, segment))
        tuned <- tune_params(rows[in_segment(rows, segment), ], features, spec, params,
                             tuning_presets[[config$tuning]])
        tuned_params[[paste(component, segment)]] <- tuned$params
        tuning_log[[length(tuning_log) + 1]] <-
          mutate(tuned$results, component = component, segment = segment)
      }
    }
  }

  # --- 3. Train every component (and segment) in every pitcher (or season) fold
  n_rounds <- if (season_mode) length(config$test_seasons) else max(1, n_folds)
  for (fold in seq_len(n_rounds)) {
    if (season_mode) {
      message("  -- leaving out season ", config$test_seasons[fold], " (", fold, " of ", n_rounds, ")")
    } else if (n_folds > 1) {
      message("  -- pitcher fold ", fold, " of ", n_folds)
    }
    fold_train <- filter(train_all, fold != !!fold)

    for (component in pipelines[[config$pipeline]]) {
      spec <- components[[component]]
      pred_column <- paste0("pred_", component)
      all_rows <- spec$rows(fold_train)
      rows     <- sample_at_most(all_rows, settings$max_train_rows)
      # Share of the rows kept (quick mode samples); the pitcher rule scales its
      # cap by this, so a cap of 1,000 pitches means the same thing in quick and full
      kept_share <- nrow(rows) / max(1, nrow(all_rows))

      for (segment in segments) {
        segment_rows <- rows[in_segment(rows, segment), ]
        test_index   <- which(test_data$fold == fold & in_segment(test_data, segment))

        message(sprintf("  %-14s %-10s %s training rows", component, segment,
                        format(nrow(segment_rows), big.mark = ",")))

        if (n_distinct(segment_rows$pitcher) < 20) {
          warning(component, " / ", segment, ": fewer than 20 pitchers, no model trained",
                  call. = FALSE)
          next
        }

        segment_params <- tuned_params[[paste(component, segment)]]
        if (is.null(segment_params)) segment_params <- params

        fit <- fit_one_model(segment_rows, features, spec, segment_params, scale = kept_share)
        saveRDS(fit$booster, file.path(folder, "models",
                                       paste0(component, "__", segment, "__fold", fold, ".rds")))

        if (length(test_index) > 0) {
          predictions[[pred_column]][test_index] <-
            predict(fit$booster, make_dmatrix(test_data[test_index, ], features))
        }

        model_log[[length(model_log) + 1]] <- tibble(
          fold = fold, component = component, segment = segment,
          train_rows = nrow(segment_rows), trees = fit$best_iter,
          base_rate = mean(segment_rows[[spec$label]])
        )
        importance[[length(importance) + 1]] <-
          as_tibble(xgb.importance(model = fit$booster)) |>
          mutate(component = component, segment = segment)
      }
    }
  }

  # Average each feature's importance over the folds
  importance <- list_rbind(importance) |>
    summarise(across(c(Gain, Cover, Frequency), mean), .by = c(component, segment, Feature))

  # --- 4. Pitch grade (expected run value of every test pitch)
  run_values  <- run_value_tables(train_all, context = config$run_value_context)
  grade       <- add_xrv(predictions, config, run_values, features)
  predictions <- grade$predictions

  # --- 5. Save everything (info.rds last: it marks the run as complete)
  saveRDS(c(config, list(name = name, mode = mode)), file.path(folder, "config.rds"))
  saveRDS(predictions, file.path(folder, "predictions.rds"))
  saveRDS(importance, file.path(folder, "importance.rds"))
  saveRDS(run_values, file.path(folder, "run_values.rds"))
  if (length(tuning_log) > 0) saveRDS(list_rbind(tuning_log), file.path(folder, "tuning.rds"))

  info <- list(
    run_id      = run_id,
    experiment  = name,
    mode        = mode,
    created     = Sys.time(),
    minutes     = round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1),
    models      = list_rbind(model_log),
    test_rows   = nrow(predictions),
    test_pitchers = n_distinct(predictions$pitcher),
    pitcher_folds = n_folds,
    season_folds = season_mode,
    features_used = features,
    features_dropped = empty_features,
    grade_uses_counts = grade$uses_counts
  )
  saveRDS(info, file.path(folder, "info.rds"))
  message(sprintf("  trained in %.1f min", info$minutes))

  # --- 6. Tests
  run_tests(run_id)
  invisible(run_id)
}


# ---- Run every experiment that hasn't been run in this mode ------------------------

run_pending <- function(mode = "quick") {
  pending <- names(experiments)[!map_lgl(names(experiments), function(name) {
    run_is_complete(run_id_for(name, mode))
  })]

  if (length(pending) == 0) {
    message("Nothing pending in ", mode, " mode.")
    return(invisible(character()))
  }

  message("Running ", length(pending), " experiment(s) in ", mode, " mode: ",
          paste(pending, collapse = ", "))

  for (name in pending) {
    # One broken experiment shouldn't stop the others
    tryCatch(run_experiment(name, mode),
             error = function(e) message("!! ", name, " failed: ", conditionMessage(e)))
  }
  invisible(pending)
}


# ---- The pitcher rule: no leaf can be learned from one pitcher ----------------------
# A pitcher's release point, extension and movement are nearly unique to him, so
# a tree can carve out a leaf that holds only his pitches and just learn how good
# HE was. The pitcher rule forbids that, with two hyperparameters (set them in
# params, e.g. tweak("default", pitcher_cap = 1000, pitchers_per_leaf = 2), or
# let tuning = "pitcher_grid" search them):
#
#   pitcher_cap        the most pitches any one pitcher counts for. A pitcher
#                      with more has each of his pitches weighted down so his
#                      total is the cap (e.g. 15,000 pitches at a cap of 1,000:
#                      each counts 1/15).
#   pitchers_per_leaf  how many pitchers' worth of pitches every leaf needs:
#                      the leaf floor becomes pitchers_per_leaf x pitcher_cap.
#
# Since no pitcher can supply more than the cap, no pitcher can be more than
# 1/pitchers_per_leaf of any leaf. With cap 500 and 2 pitchers per leaf, one
# pitcher's 500 sliders plus another's 1 slider (501) is too small to be a leaf:
# at least 500 more have to come from other pitchers.
#
# XGBoost's floor (min_child_weight) counts weighted information, p(1-p) per
# pitch for yes/no models (at most 0.25) and 1 per pitch for xwOBA. The floor
# is set with the most a pitch can count, so the rule holds in every leaf.
# Without these two settings, nothing changes.

pitcher_rule <- function(rows, params, spec, scale = 1) {
  cap <- params$pitcher_cap
  k   <- params$pitchers_per_leaf
  xgb_params <- params[setdiff(names(params), c("pitcher_cap", "pitchers_per_leaf"))]
  if (is.null(cap) || is.null(k)) return(list(params = xgb_params, weight = NULL))

  cap <- cap * scale                                   # sampled data: scale the cap
  pitches_by_pitcher <- ave(rep(1, nrow(rows)), rows$pitcher, FUN = length)
  most_per_pitch <- if (spec$objective == "binary:logistic") 0.25 else 1

  xgb_params$min_child_weight <- k * cap * most_per_pitch
  list(params = xgb_params, weight = pmin(1, cap / pitches_by_pitcher))
}


# ---- Train one model, stopping when held-out pitchers stop improving ----------------
# Early stopping is judged on pitchers the model doesn't train on, unweighted,
# so every setting is scored the same way: how well it predicts new pitchers.

train_booster <- function(train_rows, stop_rows, features, spec, params,
                          scale = 1, patience = 50) {
  rule <- pitcher_rule(train_rows, params, spec, scale)
  booster <- xgb.train(
    params = c(list(objective = spec$objective, eval_metric = spec$metric,
                    nthread = lab$n_threads, seed = 1),
               rule$params),
    data    = make_dmatrix(train_rows, features, spec$label, rule$weight),
    nrounds = 10000,
    evals   = list(stopping = make_dmatrix(stop_rows, features, spec$label)),
    early_stopping_rounds = patience,
    verbose = 0
  )
  early <- attributes(booster)$early_stop
  score <- early$best_score
  if (is.null(score)) score <- min(as.data.frame(attributes(booster)$evaluation_log)[[2]])
  list(booster = booster, best_iter = early$best_iteration, score = score)
}

# For the real runs: 15% of the training PITCHERS decide when to stop
fit_one_model <- function(rows, features, spec, params, scale = 1) {
  pitchers      <- unique(rows$pitcher)
  stop_pitchers <- sample(pitchers, ceiling(0.15 * length(pitchers)))
  for_stopping  <- rows$pitcher %in% stop_pitchers
  train_booster(rows[!for_stopping, ], rows[for_stopping, ], features, spec, params, scale)
}


# ---- Tuning: try settings, score each on pitchers it never trained on ----------------

cv_folds_by_pitcher <- function(pitcher_ids, k) {
  ids        <- unique(pitcher_ids)
  fold_of_id <- sample(rep_len(seq_len(k), length(ids)))
  fold       <- fold_of_id[match(pitcher_ids, ids)]
  map(seq_len(k), function(i) which(fold == i))
}

tune_params <- function(rows, features, spec, params, tuning) {
  kept_share <- min(1, tuning$sample_rows / nrow(rows))
  rows  <- sample_at_most(rows, tuning$sample_rows)
  folds <- cv_folds_by_pitcher(rows$pitcher, tuning$folds)

  # Candidate 1 is always your preset as given, so tuning can't make things worse
  preset <- params[intersect(names(params), tunable_params)]
  others <- if (!is.null(tuning$grid)) {
    map(seq_len(nrow(tuning$grid)), function(i) as.list(tuning$grid[i, ]))
  } else {
    map(seq_len(tuning$n_candidates - 1), function(i) random_candidate())
  }
  candidates <- c(list(preset), others)

  # Each candidate: train on all but one group of pitchers, score on that group
  # (log loss, or RMSE for xwOBA), average over the groups. A faster learning
  # rate is used while searching; the final model keeps your preset's.
  scores <- map_dbl(seq_along(candidates), function(i) {
    candidate <- modifyList(params, c(candidates[[i]], list(eta = 0.1)))
    message(sprintf("    candidate %d of %d", i, length(candidates)))
    mean(map_dbl(folds, function(held_out) {
      train_booster(rows[-held_out, ], rows[held_out, ], features, spec, candidate,
                    scale = kept_share, patience = 30)$score
    }))
  })

  results <- map(candidates, function(cand) as_tibble(cand)) |>
    list_rbind() |>
    mutate(candidate = seq_along(candidates), cv_score = scores, .before = 1) |>
    mutate(vs_preset = cv_score / cv_score[1] - 1)     # negative = better than your preset

  list(params  = modifyList(params, candidates[[which.min(scores)]]),
       results = results)
}


# ---- Run values and the expected run value (xRV) of a pitch -----------------------

strike_descriptions <- c("called_strike", "swinging_strike", "swinging_strike_blocked")
ball_descriptions   <- c("ball", "blocked_ball")
foul_descriptions   <- c("foul", "foul_tip")

# Average run value of a strike, ball and foul in each count, plus how the
# run value of a ball in play rises with xwOBA. Learned from training seasons.
run_value_tables <- function(df, context = NULL) {
  by_count <- df |>
    mutate(event = case_when(
      description %in% strike_descriptions ~ "strike",
      description %in% ball_descriptions   ~ "ball",
      description %in% foul_descriptions   ~ "foul"
    )) |>
    filter(!is.na(event), !is.na(delta_run_exp)) |>
    summarise(rv = mean(delta_run_exp), .by = c(balls, strikes, event)) |>
    pivot_wider(names_from = event, values_from = rv, names_prefix = "rv_")

  in_play_rows <- filter(df, in_play == 1, !is.na(xwoba), !is.na(delta_run_exp))
  in_play_fit  <- lm(delta_run_exp ~ xwoba + factor(paste(balls, strikes)), data = in_play_rows)

  by_count <- by_count |>
    mutate(rv_in_play_at_0 = predict(in_play_fit,
                                     newdata = tibble(xwoba = 0, balls = balls, strikes = strikes)))

  # Count-neutral versions: averaged over how often each count happens
  count_freq <- count(df, balls, strikes, name = "freq")
  neutral <- by_count |>
    left_join(count_freq, by = c("balls", "strikes")) |>
    summarise(across(starts_with("rv_"), function(x) weighted.mean(x, freq, na.rm = TRUE)))

  out <- list(by_count = by_count, neutral = neutral, xwoba_slope = coef(in_play_fit)[["xwoba"]])
  if (identical(context, "base_out")) out$by_state <- run_values_by_state(df, by_count, out$xwoba_slope)
  out
}

# Run values for every count x base-out state (run_value_context = "base_out").
# A cell with fewer than 30 pitches of that event uses the count's average.
# A ball in play: delta_run_exp ~ xwOBA x state + count, so its slope can
# differ by state (an extra-base hit with runners on is worth more).
run_values_by_state <- function(df, by_count, slope_all) {
  d <- df |> filter(!is.na(base_out), !is.na(delta_run_exp))
  cells <- d |>
    mutate(event = case_when(
      description %in% strike_descriptions ~ "strike",
      description %in% ball_descriptions   ~ "ball",
      description %in% foul_descriptions   ~ "foul"
    )) |>
    filter(!is.na(event)) |>
    summarise(rv = mean(delta_run_exp), n = n(), .by = c(balls, strikes, base_out, event))
  grid <- tidyr::expand_grid(by_count |> select(balls, strikes), base_out = sort(unique(d$base_out)))
  wide <- map(c("strike", "ball", "foul"), function(ev) {
    cells |> filter(event == ev, n >= 30) |> select(balls, strikes, base_out, rv) |>
      rename(!!paste0("rv_", ev) := rv)
  }) |> reduce(full_join, by = c("balls", "strikes", "base_out"))
  table <- grid |>
    left_join(wide, by = c("balls", "strikes", "base_out")) |>
    left_join(by_count |> select(balls, strikes, c_strike = rv_strike, c_ball = rv_ball, c_foul = rv_foul,
                                 c_in_play = rv_in_play_at_0),
              by = c("balls", "strikes")) |>
    mutate(rv_strike = coalesce(rv_strike, c_strike), rv_ball = coalesce(rv_ball, c_ball),
           rv_foul = coalesce(rv_foul, c_foul))

  ip <- d |> filter(in_play == 1, !is.na(xwoba))
  fit <- lm(delta_run_exp ~ xwoba * base_out + factor(paste(balls, strikes)), data = ip)
  at0 <- predict(fit, newdata = table |> mutate(xwoba = 0))
  at1 <- predict(fit, newdata = table |> mutate(xwoba = 1))
  table |>
    mutate(rv_in_play_at_0 = coalesce(at0, c_in_play), rv_xwoba_slope = coalesce(at1 - at0, slope_all)) |>
    select(balls, strikes, base_out, rv_strike, rv_ball, rv_foul, rv_in_play_at_0, rv_xwoba_slope)
}

add_xrv <- function(predictions, config, run_values, features) {
  if (config$pipeline == "direct") {
    return(list(predictions = mutate(predictions, xrv = pred_run_value), uses_counts = NA))
  }

  uses_counts <- switch(config$grade_run_values,
    actual_count = TRUE,
    neutral      = FALSE,
    auto         = all(c("balls", "strikes") %in% features)
  )

  with_rv <- attach_run_values(predictions, run_values, uses_counts)
  predictions$xrv <- xrv_value(with_rv, run_values$xwoba_slope)
  list(predictions = predictions, uses_counts = uses_counts)
}

# Add the run value of a strike, ball, foul and ball in play to every pitch:
# for its actual count, or the count-neutral averages
attach_run_values <- function(predictions, run_values, uses_counts) {
  if (uses_counts && !is.null(run_values$by_state) && "base_out" %in% names(predictions)) {
    # base-out values; pitches with no recorded state use the count's values
    with_state <- left_join(predictions, run_values$by_state, by = c("balls", "strikes", "base_out"))
    by_count <- left_join(predictions |> select(balls, strikes), run_values$by_count, by = c("balls", "strikes"))
    for (col in c("rv_strike", "rv_ball", "rv_foul", "rv_in_play_at_0")) {
      with_state[[col]] <- coalesce(with_state[[col]], by_count[[col]])
    }
    with_state$rv_xwoba_slope <- coalesce(with_state$rv_xwoba_slope, run_values$xwoba_slope)
    with_state
  } else if (uses_counts) {
    left_join(predictions, run_values$by_count, by = c("balls", "strikes"))
  } else {
    bind_cols(predictions, run_values$neutral[rep(1, nrow(predictions)), ])
  }
}

# The xRV formula: what a pitch is expected to be worth, given the chances
# of a swing, a whiff, contact in play, its expected xwOBA, and a called strike.
# Needs the pred_* columns and the run value columns from attach_run_values().
xrv_value <- function(df, xwoba_slope) {
  # Value of a ball in play: predicted run value directly (chain_rv), or
  # xwOBA turned into runs with the count's intercept and slope (chain)
  rv_in_play <- if ("pred_contact_rv" %in% names(df)) {
    df$pred_contact_rv
  } else {
    slope <- if ("rv_xwoba_slope" %in% names(df)) df$rv_xwoba_slope else xwoba_slope
    df$rv_in_play_at_0 + slope * df$pred_xwoba
  }
  df$pred_swing * (df$pred_whiff * df$rv_strike +
                   (1 - df$pred_whiff) * (df$pred_in_play * rv_in_play +
                                          (1 - df$pred_in_play) * df$rv_foul)) +
    (1 - df$pred_swing) * (df$pred_called_strike * df$rv_strike +
                           (1 - df$pred_called_strike) * df$rv_ball)
}
