# ============================================================================
# 00  SETTINGS
# ============================================================================
# Where things live and how big "quick" and "full" runs are.

stopifnot(
  "The lab needs xgboost 3.0 or newer: run install.packages('xgboost')" =
    packageVersion("xgboost") >= "3.0.0"
)

lab <- list(
  # Folder holding statcast_<year>.rds (built by statcast_pitch_quality_data.R)
  data_folder = "data",

  # Where every finished run is saved (models, predictions, test results)
  runs_folder = "runs",

  # Extra data files for tests, e.g. pitcher_season_stats.csv for ERA/FIP
  extra_folder = "extra_data",

  # Where the HTML reports are written (build_reports(), build_dashboard())
  reports_folder = "reports",

  # The extra downloads (data_download/download_extra.R): base-out states,
  # game logs, rosters, schedule, transactions
  extra_root = "../data_download",

  n_threads = max(1L, parallel::detectCores() - 1L),

  # The two speeds. Changing a mode's settings counts as a new configuration,
  # so old runs are kept and new ones are made.
  modes = list(
    quick = list(
      max_train_rows = 300000,  # per component, sampled from the training seasons
      bootstrap_reps = 50       # resamples of pitchers for standard errors
    ),
    full = list(
      max_train_rows = Inf,     # use everything
      bootstrap_reps = 200
    )
  )
)

dir.create(lab$runs_folder, showWarnings = FALSE)
dir.create(lab$extra_folder, showWarnings = FALSE)
dir.create(lab$reports_folder, showWarnings = FALSE)
