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
