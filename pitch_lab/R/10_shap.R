# ============================================================================
# 10  SHAP: why each model predicts what it does
# ============================================================================
# SHAP values split every prediction into one piece per feature:
#
#     prediction = baseline + SHAP(feature 1) + SHAP(feature 2) + ...
#
# For the probability models the pieces are in log-odds (positive = pushes
# toward a swing / whiff / etc.); for xwOBA they're in xwOBA points.
# Each sampled pitch is explained by the exact model that predicted it (its
# pitcher fold, and its segment for split structures), so nothing retrains.
# Results are saved in the run's folder, so each one is computed only once.
#
#   plot_shap("train_2023_2024", "whiff")                       # summary
#   plot_shap_dependence("train_2023_2024", "whiff", "ivb")     # one feature's effect
#   plot_shap_dependence("train_2023_2024", "swing", "plate_z_norm", colour_by = "strikes")
#   shap_importance("train_2023_2024", "whiff")                 # table: mean |SHAP|


# ---- Compute (and save) SHAP values for a sample of test pitches ------------

shap_values <- function(x, component = "whiff", mode = "quick", n = 3000) {
  run_id <- resolve_run(x, mode)
  saved  <- file.path(run_folder(run_id), paste0("shap_", component, "_", n, ".rds"))
  if (file.exists(saved)) return(readRDS(saved))

  run <- load_run(run_id)
  if (!component %in% pipelines[[run$config$pipeline]]) {
    stop("This run has no '", component, "' model. Its models: ",
         paste(pipelines[[run$config$pipeline]], collapse = ", "))
  }
  spec     <- components[[component]]
  split_by <- structures[[run$config$structure]]

  # The features the models were trained with, in the same order
  features <- run$info$features_used
  if (is.null(features)) {
    features <- setdiff(resolve_features(run$config$features), run$info$features_dropped)
  }

  # A random sample of the pitches this model applies to
  set.seed(1)
  rows <- spec$rows(run$predictions) |>
    filter(!is.na(.data[[paste0("pred_", component)]])) |>
    sample_at_most(n) |>
    mutate(row     = row_number(),
           segment = if (is.null(split_by)) "all" else as.character(.data[[split_by]]),
           fold    = if ("fold" %in% names(run$predictions)) fold else 1)

  message("Computing SHAP for ", nrow(rows), " ", component, " pitches ...")

  # Explain each group of pitches with the model that predicted them
  contributions <- rows |>
    group_split(fold, segment) |>
    map(function(group) {
      model_file <- file.path(run_folder(run_id), "models",
                              paste0(component, "__", group$segment[1], "__fold", group$fold[1], ".rds"))
      if (!file.exists(model_file)) {
        model_file <- sub("__fold[0-9]+", "", model_file)    # runs made before pitcher folds
      }
      booster <- readRDS(model_file)
      predict(booster, make_dmatrix(group, features), predcontrib = TRUE) |>
        as_tibble() |>
        mutate(row = group$row)
    }) |>
    list_rbind()

  # Long format: one row per pitch per feature, with the feature's value
  shap_long <- contributions |>
    select(row, all_of(features)) |>
    pivot_longer(-row, names_to = "feature", values_to = "shap")

  values_long <- rows |>
    select(row, all_of(features)) |>
    mutate(across(all_of(features), function(v) if (is.numeric(v)) as.numeric(v) else NA_real_)) |>
    pivot_longer(-row, names_to = "feature", values_to = "value") |>
    mutate(value_pct = percent_rank(value), .by = feature)

  result <- list(
    run_id    = run_id,
    component = component,
    shap      = left_join(shap_long, values_long, by = c("row", "feature")),
    baseline  = select(contributions, row, baseline = `(Intercept)`),
    rows      = rows      # the sampled pitches, every column (for colouring plots)
  )
  saveRDS(result, saved)
  result
}

shap_units <- function(component) {
  if (components[[component]]$objective == "binary:logistic") {
    paste0("SHAP value (log-odds of ", components[[component]]$label, ")")
  } else {
    paste0("SHAP value (", components[[component]]$label, ")")
  }
}


# ---- Which features matter most: mean |SHAP| ----------------------------------
# A better importance measure than gain: how much each feature moves
# predictions on new pitches, on average.

shap_importance <- function(x, component = "whiff", mode = "quick", n = 3000) {
  shap_values(x, component, mode, n)$shap |>
    summarise(mean_abs_shap = mean(abs(shap)), .by = feature) |>
    mutate(share = mean_abs_shap / sum(mean_abs_shap)) |>
    arrange(desc(mean_abs_shap))
}


# ---- Summary plot: every feature, every sampled pitch ---------------------------

plot_shap <- function(x, component = "whiff", mode = "quick", top = 15, n = 3000) {
  s <- shap_values(x, component, mode, n)
  top_features <- shap_importance(x, component, mode, n) |> slice_head(n = top)

  s$shap |>
    filter(feature %in% top_features$feature) |>
    mutate(feature = factor(feature, levels = rev(top_features$feature))) |>
    ggplot(aes(shap, feature, colour = value_pct)) +
    geom_vline(xintercept = 0, colour = "grey60") +
    geom_jitter(height = 0.25, width = 0, size = 0.6, alpha = 0.5) +
    scale_colour_viridis_c(name = "Feature value\n(percentile)", na.value = "grey60") +
    labs(x = shap_units(component), y = NULL,
         title = paste("SHAP:", components[[component]]$question),
         subtitle = paste(s$run_id, "| each dot is one test pitch; right = pushes the prediction up"))
}


# ---- Dependence plot: the shape of one feature's effect --------------------------
# colour_by can be any column saved with the predictions (a feature, or
# context like "strikes", "stand", "pitch_group"). Vertical spread at the
# same x value = the feature's effect depends on other features.

plot_shap_dependence <- function(x, component = "whiff", feature = "ivb", colour_by = NULL,
                                 mode = "quick", n = 3000) {
  s <- shap_values(x, component, mode, n)
  if (!feature %in% s$shap$feature) {
    stop("'", feature, "' isn't one of this model's features: ",
         paste(unique(s$shap$feature), collapse = ", "))
  }

  points <- s$shap |>
    filter(.data$feature == !!feature) |>
    select(row, shap) |>
    left_join(s$rows, by = "row")

  if (!is.null(colour_by)) {
    if (!colour_by %in% names(points)) stop("'", colour_by, "' isn't saved with the predictions.")
    colour_values <- points[[colour_by]]
    # Few distinct values (strikes, stand, pitch_group): show as groups
    if (!is.numeric(colour_values) || n_distinct(colour_values) <= 6) {
      points$colour <- factor(colour_values)
    } else {
      points$colour <- colour_values
    }
  }

  plot <- ggplot(points, aes(.data[[feature]], shap)) +
    geom_hline(yintercept = 0, colour = "grey60")

  if (!is.numeric(points[[feature]])) {
    # Categorical feature (pitch_type): one column of points per category
    plot <- plot + geom_jitter(aes(colour = if (is.null(colour_by)) NULL else colour),
                               width = 0.2, height = 0, size = 0.8, alpha = 0.5)
  } else if (is.null(colour_by)) {
    plot <- plot + geom_point(size = 0.8, alpha = 0.4, colour = "#2C7FB8")
  } else {
    plot <- plot + geom_point(aes(colour = colour), size = 0.8, alpha = 0.5)
  }

  plot +
    labs(x = feature, y = shap_units(component), colour = colour_by,
         title = paste("SHAP dependence:", feature, "in", components[[component]]$question),
         subtitle = s$run_id)
}
