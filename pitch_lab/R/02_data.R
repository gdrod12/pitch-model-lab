# ============================================================================
# 02  DATA: loading seasons, preparing pitches, choosing test pitchers
# ============================================================================

# Seasons loaded this session are kept here, so they're only read once
season_cache <- new.env()

# Every pitch type gets the same factor levels in every season, so
# categorical features mean the same thing in training and testing
pitch_type_levels <- c("FF", "SI", "FC", "SL", "ST", "SV", "CU", "KC", "CS",
                       "CH", "FS", "FO", "SC")

season_path <- function(year) {
  file.path(lab$data_folder, paste0("statcast_", year, ".rds"))
}

available_seasons <- function() {
  files <- list.files(lab$data_folder, pattern = "^statcast_[0-9]{4}\\.rds$")
  sort(as.integer(str_extract(files, "[0-9]{4}")))
}


# ---- Prepare one season's pitches ---------------------------------------------

prepare_pitches <- function(raw) {
  pitches <- raw |>
    filter(!str_detect(description, "bunt"), description != "pitchout") |>
    mutate(
      pitch_id      = paste0(game_year, "_", row_number()),  # unique key for each pitch
      pitch_type    = factor(pitch_type, levels = pitch_type_levels),
      swing         = as.integer(swing),
      whiff         = as.integer(whiff),
      called_strike = as.integer(called_strike),
      in_play       = as.integer(in_play),
      contact       = as.integer(swing == 1 & whiff == 0),
      xwoba         = estimated_woba_using_speedangle
    )

  # Add every derived feature from the menu
  for (make_feature in derived_features) {
    pitches <- make_feature(pitches)
  }
  pitches
}


# ---- Load seasons (from the cache when possible) ---------------------------------

load_seasons <- function(years) {
  missing <- years[!file.exists(season_path(years))]
  if (length(missing) > 0) {
    stop("No data file for season(s): ", paste(missing, collapse = ", "),
         ". Build them with statcast_pitch_quality_data.R.", call. = FALSE)
  }

  map(years, function(year) {
    key <- as.character(year)
    if (is.null(season_cache[[key]])) {
      message("  loading ", year, " ...")
      season_cache[[key]] <- prepare_pitches(readRDS(season_path(year)))
    }
    season_cache[[key]]
  }) |>
    list_rbind()
}

# Free the memory used by loaded seasons
clear_season_cache <- function() {
  rm(list = ls(season_cache), envir = season_cache)
  invisible(gc())
}


# ---- Test pitchers -------------------------------------------------------------------
# Two ways to keep test pitchers unseen (set in the experiment):
#   pitcher_folds = 5 (or any number > 1): cross-fitting, see pitcher_fold() below
#   pitcher_folds = 1: a single holdout. A fixed share of pitchers is never
#   trained on in ANY season, and only those pitchers are tested on. This is decided by the pitcher's ID alone, so the
# same pitchers are held out in every experiment, whatever seasons it uses,
# and every experiment with the same holdout is tested on the same pitchers.

is_test_pitcher <- function(pitcher, share) {
  if (share <= 0) return(rep(TRUE, length(pitcher)))
  ((pitcher * 7919) %% 1000) < share * 1000
}


# With pitcher folds, every pitcher is tested. Each pitcher's fold comes from
# his ID alone, so it's the same in every experiment and every season.
pitcher_fold <- function(pitcher, n_folds) {
  ((pitcher * 7919) %% 1000) %/% ceiling(1000 / n_folds) + 1
}

# How many pitcher folds an experiment uses (1 = single holdout)
folds_of <- function(config) {
  if (is.null(config$pitcher_folds)) 1 else config$pitcher_folds
}

# Which pitchers an experiment is tested on
is_tested_pitcher <- function(pitcher, config) {
  if (folds_of(config) > 1) rep(TRUE, length(pitcher))
  else is_test_pitcher(pitcher, config$pitcher_holdout)
}


# ---- Features ----------------------------------------------------------------------------

# Turn a mix of group names and column names into a list of columns
resolve_features <- function(features) {
  map(features, function(f) {
    if (f %in% names(feature_groups)) feature_groups[[f]] else f
  }) |>
    unlist() |>
    unique()
}

# Build XGBoost's data container from a table and a list of feature columns.
# `weight` (optional) gives each pitch its own weight (see pitcher_rule()).
make_dmatrix <- function(df, features, label = NULL, weight = NULL) {
  xgb.DMatrix(
    as.data.frame(df[, features]),
    label   = if (!is.null(label)) as.numeric(df[[label]]),
    weight  = weight,
    nthread = lab$n_threads
  )
}

# Randomly keep at most n rows
sample_at_most <- function(df, n) {
  if (nrow(df) <= n) return(df)
  slice_sample(df, n = n)
}


# ---- Data options (switched on per experiment; absent = the original behaviour) ----
#
#   fastball_baseline = "so_far"     each pitch is compared with the pitcher's main
#                                    fastball SO FAR this season (through the day
#                                    before), not his whole-season average. First
#                                    outings of a season fall back to last season's
#                                    main fastball; a debut with no fastball yet has
#                                    blank differences.
#   run_value_context = "base_out"   the run values that turn the five predictions
#                                    into runs use the real base-out state (24
#                                    states: outs x runners), not an average over
#                                    situations. Adds a base_out column here.

apply_data_options <- function(df, config) {
  if (identical(config$fastball_baseline, "so_far")) df <- fastball_diffs_so_far(df)
  if (identical(config$run_value_context, "base_out")) df <- add_base_out(df)
  df
}

# Main-fastball averages from a set of fastballs: sums, so they can be added up
fastball_sums <- function(fb, by) {
  fb |> summarise(
    n = n(),
    v = sum(release_speed, na.rm = TRUE), nv = sum(!is.na(release_speed)),
    h = sum(hb, na.rm = TRUE), nh = sum(!is.na(hb)),
    i = sum(ivb, na.rm = TRUE), ni = sum(!is.na(ivb)),
    s = sum(sin(spin_axis * pi / 180), na.rm = TRUE), co = sum(cos(spin_axis * pi / 180), na.rm = TRUE),
    na = sum(!is.na(spin_axis)),
    .by = all_of(by))
}
fastball_means <- function(x) {
  x |> mutate(fb_velo = if_else(nv > 0, v / nv, NA_real_), fb_hb = if_else(nh > 0, h / nh, NA_real_),
              fb_ivb = if_else(ni > 0, i / ni, NA_real_),
              fb_axis = if_else(na > 0, (atan2(s, co) * 180 / pi) %% 360, NA_real_))
}

fastball_diffs_so_far <- function(df) {
  is_fb <- df$pitch_group == "fastball"
  daily <- fastball_sums(df[is_fb, ], c("pitcher", "game_year", "game_date", "pitch_type")) |>
    arrange(pitcher, game_year, pitch_type, game_date) |>
    mutate(across(c(n, v, nv, h, nh, i, ni, s, co, na), cumsum), .by = c(pitcher, game_year, pitch_type)) |>
    rename(fb_date = game_date)

  # For every day he pitched: each fastball type's running totals through the day before
  days <- df |> distinct(pitcher, game_year, game_date)
  types <- daily |> distinct(pitcher, game_year, pitch_type)
  so_far <- days |>
    inner_join(types, by = c("pitcher", "game_year"), relationship = "many-to-many") |>
    inner_join(daily, by = join_by(pitcher, game_year, pitch_type, closest(game_date > fb_date))) |>
    slice_max(n, n = 1, by = c(pitcher, game_year, game_date), with_ties = FALSE) |>
    fastball_means() |>
    select(pitcher, game_year, game_date, fb_velo, fb_hb, fb_ivb, fb_axis)

  # Fallback for a season's first outing(s): last season's main fastball
  last <- map(unique(df$game_year), function(y) {
    prev <- season_path(y - 1)
    if (!file.exists(prev)) return(NULL)
    readRDS(prev) |> filter(pitch_group == "fastball") |>
      fastball_sums(c("pitcher", "game_year", "pitch_type")) |>
      slice_max(n, n = 1, by = c(pitcher, game_year), with_ties = FALSE) |>
      fastball_means() |>
      transmute(pitcher, game_year = game_year + 1L, ls_velo = fb_velo, ls_hb = fb_hb,
                ls_ivb = fb_ivb, ls_axis = fb_axis)
  }) |> bind_rows()

  out <- df |>
    select(-any_of(c("velo_diff", "hb_diff", "ivb_diff", "axis_diff"))) |>
    left_join(so_far, by = c("pitcher", "game_year", "game_date"))
  if (nrow(last) > 0) {
    out <- out |>
      left_join(last, by = c("pitcher", "game_year")) |>
      mutate(fb_velo = coalesce(fb_velo, ls_velo), fb_hb = coalesce(fb_hb, ls_hb),
             fb_ivb = coalesce(fb_ivb, ls_ivb), fb_axis = coalesce(fb_axis, ls_axis)) |>
      select(-ls_velo, -ls_hb, -ls_ivb, -ls_axis)
  }
  out |>
    mutate(velo_diff = release_speed - fb_velo, hb_diff = hb - fb_hb, ivb_diff = ivb - fb_ivb,
           axis_diff = ((spin_axis - fb_axis + 180) %% 360) - 180) |>
    select(-fb_velo, -fb_hb, -fb_ivb, -fb_axis)
}

# The base-out state of every pitch, from the extra Statcast columns
# (data_download/statcast_extra). "1_x2x" = 1 out, runner on second.
add_base_out <- function(df) {
  states <- map(unique(df$game_year), function(y) {
    folder <- file.path(lab$extra_root, "statcast_extra", y)
    if (!dir.exists(folder)) {
      message("  no base-out data for ", y, " (run download_statcast_extra(", y, ")); count-only run values there")
      return(NULL)
    }
    files <- list.files(folder, pattern = "^[0-9-]+\\.rds$", full.names = TRUE)
    bind_rows(map(files, readRDS)) |>
      distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE) |>
      transmute(game_pk, at_bat_number, pitch_number,
                base_out = paste0(outs_when_up, "_",
                                  if_else(is.na(on_1b), "x", "1"),
                                  if_else(is.na(on_2b), "x", "2"),
                                  if_else(is.na(on_3b), "x", "3")))
  }) |> bind_rows()
  if (nrow(states) == 0) return(mutate(df, base_out = NA_character_))
  df |>
    select(-any_of("base_out")) |>
    left_join(states, by = c("game_pk", "at_bat_number", "pitch_number"))
}
