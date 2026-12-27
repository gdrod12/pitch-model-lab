# ============================================================================
# 07  PLOTS: seeing results and data
# ============================================================================
# Every plot takes an experiment name (uses its run in `mode`) or a run ID.

theme_set(theme_minimal(base_size = 12))


# Held-out loss for one component, every run in each arena, with ±1 SE bars
plot_leaderboard <- function(component = "whiff", mode = NULL, include_old = FALSE) {
  board <- leaderboard("components", mode = mode, include_old = include_old) |>
    filter(.data$component == !!component)
  if (nrow(board) == 0) stop("No results for component '", component, "'.")

  ggplot(board, aes(loss, reorder(experiment, -loss), colour = near_best)) +
    geom_pointrange(aes(xmin = loss - loss_se, xmax = loss + loss_se)) +
    scale_colour_manual(values = c(`TRUE` = "#2C7FB8", `FALSE` = "grey55"),
                        labels = c(`TRUE` = "within 1 SE of best", `FALSE` = "clearly worse"),
                        name = NULL) +
    facet_wrap(~ arena, scales = "free") +
    labs(x = if (components[[component]]$objective == "binary:logistic") "Test log loss (lower is better)"
             else "Test RMSE (lower is better)",
         y = NULL, title = paste("Leaderboard:", components[[component]]$question)) +
    theme(legend.position = "bottom")
}


# The grade tests for every run: stability and predictive power
plot_grades <- function(mode = NULL, include_old = FALSE) {
  grades <- leaderboard("grades", mode = mode, include_old = include_old)
  if (nrow(grades) == 0) stop("No grade test results yet.")

  grades |>
    pivot_longer(any_of(c("stability_r", "predicts_other_half_r", "actual_predicts_other_half_r",
                          "predicts_next_season_r", "actual_predicts_next_season_r")),
                 names_to = "measure", values_to = "r") |>
    filter(!is.na(r)) |>
    ggplot(aes(r, reorder(experiment, r), fill = measure)) +
    geom_col(position = "dodge") +
    facet_wrap(~ arena, scales = "free_y") +
    labs(x = "Correlation", y = NULL, fill = NULL,
         title = "Pitch grade: stable, and predictive of real run value?",
         subtitle = "actual_predicts_* = how well actual results predict themselves (the bar to beat)") +
    theme(legend.position = "bottom")
}


# Predicted vs. observed rate in 20 bins, for each probability model
plot_calibration <- function(x, mode = "quick") {
  run <- load_run(resolve_run(x, mode))
  binary <- keep(pipelines[[run$config$pipeline]],
                 function(c) components[[c]]$objective == "binary:logistic")

  bins <- map(binary, function(component) {
    spec <- components[[component]]
    column <- paste0("pred_", component)
    spec$rows(run$predictions) |>
      filter(!is.na(.data[[column]])) |>
      transmute(y = .data[[spec$label]], p = .data[[column]]) |>
      mutate(bin = ntile(p, 20)) |>
      summarise(predicted = mean(p), observed = mean(y), n = n(), .by = bin) |>
      mutate(component = component)
  }) |>
    list_rbind()

  ggplot(bins, aes(predicted, observed)) +
    geom_abline(linetype = "dashed", colour = "grey50") +
    geom_point() + geom_line() +
    facet_wrap(~ component, scales = "free") +
    labs(title = paste("Calibration:", run$run_id),
         x = "Predicted (bin average)", y = "Observed", subtitle = "Dashed line = perfect")
}


# Top features by gain for one component (all segments)
plot_importance <- function(x, component = "whiff", mode = "quick", top = 15) {
  run <- load_run(resolve_run(x, mode))
  run$importance |>
    filter(.data$component == !!component) |>
    group_by(segment) |>
    slice_max(Gain, n = top) |>
    ungroup() |>
    mutate(Feature = reorder(Feature, Gain)) |>
    ggplot(aes(Gain, Feature)) +
    geom_col(fill = "#2C7FB8") +
    facet_wrap(~ segment, scales = "free_y") +
    labs(x = "Share of total gain", y = NULL,
         title = paste("Feature importance:", component, "|", run$run_id))
}


# Snap values to the centers of equal-width bins (so tiles form a grid)
bin_center <- function(v, bins) {
  width <- diff(range(v)) / bins
  index <- pmin(floor((v - min(v)) / width), bins - 1)
  min(v) + (index + 0.5) * width
}

# Look at the test pitches themselves: average prediction, outcome, or the
# gap between them, binned over any two columns (location by default)
#   plot_pitches("baseline", "swing")
#   plot_pitches("baseline", "whiff", x = "release_speed", y = "ivb", show = "residual")
plot_pitches <- function(x, component = "swing", x_var = "plate_x_batter", y_var = "plate_z",
                         show = "prediction", mode = "quick", bins = 30, min_pitches = 20) {
  run  <- load_run(resolve_run(x, mode))
  spec <- components[[component]]
  column <- paste0("pred_", component)
  for (v in c(x_var, y_var)) {
    if (!v %in% names(run$predictions)) {
      stop("'", v, "' isn't saved with the predictions. Available: ",
           paste(names(run$predictions), collapse = ", "))
    }
  }

  binned <- spec$rows(run$predictions) |>
    filter(!is.na(.data[[column]]), !is.na(.data[[x_var]]), !is.na(.data[[y_var]])) |>
    mutate(
      value = case_when(
        show == "prediction" ~ .data[[column]],
        show == "actual"     ~ as.numeric(.data[[spec$label]]),
        show == "residual"   ~ as.numeric(.data[[spec$label]]) - .data[[column]]
      ),
      x = bin_center(.data[[x_var]], bins),
      y = bin_center(.data[[y_var]], bins)
    ) |>
    summarise(value = mean(value), n = n(), .by = c(x, y)) |>
    filter(n >= min_pitches)

  fill_scale <- if (show == "residual") {
    scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0)
  } else {
    scale_fill_viridis_c()
  }

  ggplot(binned, aes(x, y, fill = value)) +
    geom_tile() +
    fill_scale +
    theme(aspect.ratio = 1) +
    labs(x = x_var, y = y_var, fill = show,
         title = paste(components[[component]]$question, "-", show),
         subtitle = paste(run$run_id, "| test pitches; bins with", min_pitches, "+ pitches"))
}
