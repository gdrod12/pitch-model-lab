# ============================================================================
# 01  THE MENU: every choice an experiment can make
# ============================================================================
# Run show_options() to print all of this. To add a new choice, add an entry
# to the right list below and it's immediately usable in experiments.R.


# ---- Derived features --------------------------------------------------------
# Columns built from the raw data when a season is loaded. Each entry is a
# function that takes the pitch table and returns it with new column(s).

# Break vs. expected break (the arm_angle_break_models.R idea): within one
# season and pitch type, a straight line break ~ arm_angle gives the movement a
# pitch "should" have from that arm slot. The residual is how much more (+) or
# less (-) it actually moves. Uses movement only, never outcomes.
break_residual <- function(df, target) {
  new_column <- paste0(target, "_resid")
  df |>
    select(-any_of(new_column)) |>
    mutate(.resid = {
      x <- arm_angle
      y <- .data[[target]]
      ok <- !is.na(x) & !is.na(y)
      if (sum(ok) < 500) {
        rep(NA_real_, n())          # too few pitches of this type to fit a line
      } else {
        slope <- cov(x[ok], y[ok]) / var(x[ok])
        y - (mean(y[ok]) + slope * (x - mean(x[ok])))
      }
    }, .by = pitch_type) |>
    rename(!!new_column := .resid)
}

derived_features <- list(

  # Horizontal location from the batter's view: + = inside, - = outside
  plate_x_batter = function(df) {
    mutate(df, plate_x_batter = if_else(stand == "R", -plate_x, plate_x))
  },

  # Horizontal location measured from the edge of the zone instead of the
  # middle of the plate. x_edge_dist + inside_half hold the same information
  # as plate_x_batter, but "in or out of the zone, side to side" becomes a
  # single split at 0 instead of two (one at each edge).

  # Inches from the nearest side edge of the zone (plate half-width + ball
  # radius). Negative = inside the zone, 0 = on the edge, positive = off the plate.
  x_edge_dist = function(df) {
    mutate(df, x_edge_dist = (abs(plate_x) - (17 / 24 + 0.121)) * 12)
  },

  # 1 if the pitch is on the batter's inside half
  inside_half = function(df) {
    mutate(df, inside_half = as.integer(if_else(stand == "R", -plate_x, plate_x) > 0))
  },

  # Horizontal / vertical break beyond what the arm angle predicts (inches)
  hb_resid  = function(df) break_residual(df, "hb"),
  ivb_resid = function(df) break_residual(df, "ivb"),

  stand_R   = function(df) mutate(df, stand_R = as.integer(stand == "R")),
  same_hand = function(df) mutate(df, same_hand = as.integer(stand == p_throws)),

  # Inches outside the rulebook zone (0 if any part of the ball is in it)
  zone_dist = function(df) {
    df |>
      mutate(
        dx = pmax(abs(plate_x) - (17 / 24 + 0.121), 0),
        dz = pmax(sz_bot - 0.121 - plate_z, plate_z - (sz_top + 0.121), 0),
        zone_dist = sqrt(dx^2 + dz^2) * 12
      ) |>
      select(-dx, -dz)
  }
)


# ---- Feature groups ------------------------------------------------------------
# An experiment's `features` can mix group names and single column names.
# To change what a group contains, ADD a new group rather than editing one
# that's already been used: saved runs remember the group's name, not its
# columns, so editing a group wouldn't mark old runs as out of date.

feature_groups <- list(
  stuff          = c("release_speed", "ivb", "hb", "release_spin_rate", "spin_axis",
                     "spin_per_mph", "release_pos_x", "release_pos_z",
                     "release_extension", "vaa", "haa"),
  arm_angle      = "arm_angle",                       # 2020+ only
  fastball_diffs = c("velo_diff", "hb_diff", "ivb_diff", "axis_diff"),
  pitch_type     = "pitch_type",                      # categorical
  location       = c("plate_x_batter", "plate_z", "plate_z_norm"),   # old default
  location_norm  = c("plate_x_batter", "plate_z_norm"),   # previous default
  location_edges = c("x_edge_dist", "inside_half", "plate_z_norm"),   # default: side to side from the zone edge
  location_edges_z = c("x_edge_dist", "inside_half", "plate_z", "plate_z_norm"),   # test: zone edges + raw height
  break_vs_expected = c("hb_resid", "ivb_resid"),   # movement beyond what the arm angle predicts
  zone_distance  = "zone_dist",
  count          = c("balls", "strikes"),
  handedness     = c("stand_R", "same_hand")
)


# ---- Components ------------------------------------------------------------------
# Each component is one model: which rows it learns from, what it predicts,
# and its loss. `rows` is a function that filters the pitch table.

components <- list(
  swing = list(
    question  = "P(swing)",
    label     = "swing",
    objective = "binary:logistic",
    metric    = "logloss",
    rows      = function(df) df
  ),
  called_strike = list(
    question  = "P(called strike | take)",
    label     = "called_strike",
    objective = "binary:logistic",
    metric    = "logloss",
    rows      = function(df) filter(df, swing == 0,
                                    description %in% c("called_strike", "ball", "blocked_ball"))
  ),
  whiff = list(
    question  = "P(whiff | swing)",
    label     = "whiff",
    objective = "binary:logistic",
    metric    = "logloss",
    rows      = function(df) filter(df, swing == 1)
  ),
  in_play = list(
    question  = "P(in play | contact)",
    label     = "in_play",
    objective = "binary:logistic",
    metric    = "logloss",
    rows      = function(df) filter(df, contact == 1)
  ),
  xwoba = list(
    question  = "E[xwOBA | in play]",
    label     = "xwoba",
    objective = "reg:squarederror",
    metric    = "rmse",
    rows      = function(df) filter(df, in_play == 1, !is.na(xwoba))
  ),
  # Alternative contact step: the ACTUAL run value of balls in play (outcome,
  # base-out situation and all), instead of xwOBA from exit velo and angle
  contact_rv = list(
    question  = "E[run value | in play]",
    label     = "delta_run_exp",
    objective = "reg:squarederror",
    metric    = "rmse",
    rows      = function(df) filter(df, in_play == 1, !is.na(delta_run_exp))
  ),
  run_value = list(
    question  = "E[run value of the pitch]",
    label     = "delta_run_exp",
    objective = "reg:squarederror",
    metric    = "rmse",
    rows      = function(df) filter(df, !is.na(delta_run_exp))
  )
)


# ---- Pipelines -----------------------------------------------------------------------
# Which components an experiment trains, and how they become a pitch grade.
#   chain:  five outcome models combined with run values (xRV formula)
#   direct: one model that predicts each pitch's run value directly

pipelines <- list(
  chain    = c("swing", "called_strike", "whiff", "in_play", "xwoba"),
  # same chain, but balls in play are valued by predicted actual run value
  chain_rv = c("swing", "called_strike", "whiff", "in_play", "contact_rv"),
  direct   = c("run_value")
)


# ---- Model structures ------------------------------------------------------------------
# NULL = one model per component. Otherwise, the column to split by:
# a separate model is trained for each of its values.

structures <- list(
  single          = NULL,
  by_pitch_group  = "pitch_group",   # fastball / breaking / offspeed
  by_pitcher_hand = "p_throws"       # R / L
)


# ---- XGBoost parameter presets ------------------------------------------------------------
# An experiment's `params` can be a preset name, or tweak("default", max_depth = 8).
# Every model uses early stopping, so the number of trees picks itself.

param_presets <- list(
  default = list(eta = 0.05, max_depth = 6, min_child_weight = 50,
                 subsample = 0.8, colsample_bytree = 0.8, lambda = 1, alpha = 0, gamma = 0),
  shallow = list(eta = 0.05, max_depth = 4, min_child_weight = 100,
                 subsample = 0.8, colsample_bytree = 0.8, lambda = 5, alpha = 0, gamma = 0),
  deep    = list(eta = 0.05, max_depth = 9, min_child_weight = 20,
                 subsample = 0.8, colsample_bytree = 0.7, lambda = 1, alpha = 0, gamma = 0),
  fast    = list(eta = 0.15, max_depth = 6, min_child_weight = 50,
                 subsample = 0.8, colsample_bytree = 0.8, lambda = 1, alpha = 0, gamma = 0)
)

# Start from a preset and change a few values. Besides XGBoost's own settings,
# two of the lab's can go here: pitcher_cap and pitchers_per_leaf (the pitcher
# rule, explained in R/04_train.R), e.g.
#   tweak("default", pitcher_cap = 1000, pitchers_per_leaf = 2)
tweak <- function(preset, ...) {
  modifyList(param_presets[[preset]], list(...))
}


# ---- Tuning presets --------------------------------------------------------------------------
# "none" uses the params as given. The others run a random search with
# pitcher-grouped cross-validation on the training seasons, then train the
# final model with the winning settings (keeping your preset's eta).

tuning_presets <- list(
  none          = NULL,
  quick_random  = list(n_candidates = 8,  sample_rows = 100000, folds = 3),
  thorough      = list(n_candidates = 30, sample_rows = 250000, folds = 5),

  # Tune the three hyperparameters that control how specific a tree can get:
  #   max_depth          how many questions in a row a tree can ask
  #   pitcher_cap        the most pitches one pitcher counts for
  #   pitchers_per_leaf  how many pitchers' worth every leaf needs
  #                      (1 = barely any rule, 2 = no pitcher over half a leaf, ...)
  # 80 combinations plus your preset, per component, each scored on 3 groups of
  # unseen pitchers. Many hours in all: run it overnight.
  pitcher_grid  = list(
    grid = expand_grid(max_depth         = c(4, 6, 8, 10),
                       pitcher_cap       = c(300, 600, 1000, 2000, 3000),
                       pitchers_per_leaf = c(1, 2, 3, 4)),
    sample_rows = 300000, folds = 3
  ),

  # Round 1b: round 1's winners all used the biggest cap (3,000), so search
  # higher caps, more pitchers per leaf and deeper trees
  pitcher_grid_wide = list(
    grid = expand_grid(max_depth         = c(4, 6, 8, 10, 12),
                       pitcher_cap       = c(3000, 5000, 7000, 10000),
                       pitchers_per_leaf = c(2, 3, 4, 6)),
    sample_rows = 300000, folds = 3
  )
)

# The range random search draws from
random_candidate <- function() {
  list(
    max_depth        = sample(3:10, 1),
    min_child_weight = round(exp(runif(1, log(1), log(300)))),
    subsample        = round(runif(1, 0.5, 1), 2),
    colsample_bytree = round(runif(1, 0.4, 1), 2),
    lambda           = signif(exp(runif(1, log(0.1), log(50))), 2),
    alpha            = if (runif(1) < 0.5) 0 else signif(exp(runif(1, log(0.01), log(5))), 2),
    gamma            = if (runif(1) < 0.5) 0 else signif(runif(1, 0, 2), 2)
  )
}


# ---- Grade run values -------------------------------------------------------------------------
# How the chain pipeline turns probabilities into run value:
#   auto:         actual-count run values if the features include the count,
#                 count-neutral otherwise (the usual Stuff+ / Pitching+ split)
#   actual_count: always use each pitch's real count
#   neutral:      always use league-average run values

grade_run_value_options <- c("auto", "actual_count", "neutral")

# Opt-in data options (leave out for the original behaviour; see R/02_data.R)
fastball_baseline_options <- c("whole_season", "so_far")
run_value_context_options <- c("count", "base_out")


# ---- See features at a glance -------------------------------------------------------------------

# Every experiment's features in one table: one row per column, one column
# per experiment ("x" = used). Shows which group each column comes from.
#   feature_table() |> View()
feature_table <- function() {
  group_of <- function(column) {
    hit <- names(feature_groups)[map_lgl(feature_groups, function(g) column %in% g)]
    if (length(hit) == 0) "(single column)" else hit[1]
  }
  map(names(experiments), function(name) {
    tibble(experiment = name, feature = resolve_features(experiments[[name]]$features))
  }) |>
    list_rbind() |>
    mutate(used = "x") |>
    pivot_wider(names_from = experiment, values_from = used, values_fill = "") |>
    mutate(group = map_chr(feature, group_of), .after = feature) |>
    arrange(group, feature)
}

# Every column you could use as a feature: the columns in your season files
# plus the ones the lab builds (derived features), minus IDs and outcomes.
# `in_a_group` says which feature group (if any) already includes it.
#   available_features() |> View()
available_features <- function() {
  not_features <- c("game_pk", "game_date", "game_year", "pitcher", "player_name", "batter",
                    "at_bat_number", "pitch_number", "pitch_group", "p_throws", "stand",
                    "home_team", "description", "swing", "whiff", "called_strike", "in_play",
                    "contact", "xwoba", "delta_run_exp", "estimated_woba_using_speedangle",
                    "pitch_id")
  in_file <- names(readRDS(season_path(available_seasons()[1]))[0, ])
  tibble(feature = unique(c(in_file, names(derived_features)))) |>
    filter(!feature %in% not_features) |>
    mutate(
      source     = if_else(feature %in% names(derived_features), "built by the lab", "season file"),
      in_a_group = map_chr(feature, function(column) {
        hit <- names(feature_groups)[map_lgl(feature_groups, function(g) column %in% g)]
        if (length(hit) == 0) "-" else paste(hit, collapse = ", ")
      })
    ) |>
    arrange(in_a_group == "-", in_a_group, feature)
}


# ---- Print the whole menu ---------------------------------------------------------------------

show_options <- function() {
  heading <- function(text) cat("\n", text, "\n", strrep("-", nchar(text)), "\n", sep = "")

  heading("features: feature groups (or any single column name)")
  for (g in names(feature_groups)) {
    cat(sprintf("  %-15s %s\n", g, paste(feature_groups[[g]], collapse = ", ")))
  }

  heading("pipeline")
  for (p in names(pipelines)) {
    cat(sprintf("  %-15s %s\n", p, paste(pipelines[[p]], collapse = " -> ")))
  }

  heading("components (what each model predicts)")
  for (c in names(components)) {
    cat(sprintf("  %-15s %s\n", c, components[[c]]$question))
  }

  heading("structure")
  for (s in names(structures)) {
    split_by <- if (is.null(structures[[s]])) "one model per component" else
      paste("separate models for each", structures[[s]])
    cat(sprintf("  %-15s %s\n", s, split_by))
  }

  heading("params (or tweak(\"default\", max_depth = 8), or a full list)")
  for (p in names(param_presets)) {
    values <- param_presets[[p]]
    cat(sprintf("  %-15s %s\n", p,
                paste(names(values), unlist(values), sep = "=", collapse = " ")))
  }

  heading("tuning")
  for (t in names(tuning_presets)) {
    detail <- if (is.null(tuning_presets[[t]])) "use params as given" else
      paste(names(tuning_presets[[t]]), unlist(tuning_presets[[t]]), sep = "=", collapse = " ")
    cat(sprintf("  %-15s %s\n", t, detail))
  }

  heading("grade_run_values")
  cat("  ", paste(grade_run_value_options, collapse = ", "), "\n", sep = "")

  heading("fastball_baseline (leave out = whole_season)")
  cat("  ", paste(fastball_baseline_options, collapse = ", "), "\n", sep = "")

  heading("run_value_context (leave out = count)")
  cat("  ", paste(run_value_context_options, collapse = ", "), "\n", sep = "")

  heading("tests")
  for (t in names(test_registry)) {
    cat(sprintf("  %-20s %s\n", t, test_registry[[t]]$description))
  }

  heading("seasons with data")
  cat("  ", paste(available_seasons(), collapse = ", "), "\n", sep = "")
  invisible(NULL)
}
