# ============================================================================
# EXPERIMENTS: every model this lab has ever built, in the order of the story
# ============================================================================
# An experiment is a recipe: which seasons to learn from, which pitch features
# to use, and how to keep the test pitchers unseen. Each one starts from
# `default_experiment` below and writes down only what it changes.
#
#   run_experiment("all_seasons_20_folds_blind", mode = "full")   # build one
#   show_options()                                                 # every valid choice
#
# Saved runs are matched to their recipe by a fingerprint. Editing a recipe
# makes a NEW run (the old one is kept and marked "old"). Changing only the
# `description` or `tests` doesn't count, so nothing is retrained.
#
# The chapters below follow the project:
#   1. First experiments (2017-2019 data, mostly never run)
#   2. Predicting one future season, and how many pitcher folds to use
#   3. The main stage: an honest grade for every pitcher, 2020-2026
#   4. Trying to make the honest model better
#   5. Cheating on purpose: how a pitch model can leak, and what it looks like
#   6. Tuning: stop the trees from learning one pitcher
#   7. Version 2 (December 2026 review): fastball so far, base-out run
#      values, the pitcher rule everywhere, and the 2015-2019 era models


# ---- The default recipe -------------------------------------------------------

default_experiment <- list(
  description      = "",

  # Seasons: learn from these, grade these
  train_seasons    = 2017:2018,
  test_seasons     = 2019,

  # Keeping test pitchers unseen. Pitchers are split into this many fixed
  # groups (by player ID). Everything is trained once per group, each time
  # leaving that group out and grading it, so every pitcher is graded by
  # models that never saw him. pitcher_folds = 1 means a single holdout
  # instead: only the `pitcher_holdout` share of pitchers is held out.
  pitcher_folds    = 10,
  pitcher_holdout  = 0.2,   # only used when pitcher_folds = 1

  # "chain"    five models (swing, called strike, whiff, in play, contact
  #            quality) combined into an expected run value
  # "direct"   one model predicting each pitch's run value
  # "chain_rv" the chain, but the contact step predicts run value, not xwOBA
  pipeline         = "chain",

  # What the model sees about each pitch. Groups are defined in R/01_options.R.
  # Location is side to side from the zone edge plus height relative to the
  # batter's zone. Features with no data in the training seasons (arm angle
  # before 2020) are dropped automatically.
  features         = c("stuff", "arm_angle", "fastball_diffs", "pitch_type",
                       "location_edges", "count", "handedness"),

  # "single", "by_pitch_group" or "by_pitcher_hand"
  structure        = "single",

  # XGBoost settings: a preset name, tweak("default", max_depth = 8), or a list
  params           = "default",

  # "none", "quick_random" or "thorough"
  tuning           = "none",

  # How the chain turns probabilities into runs: "auto" (count-specific run
  # values when the model knows the count), "actual_count" or "neutral"
  grade_run_values = "auto",

  # Which tests to run on the finished model
  tests            = c("component_metrics", "calibration", "grade_split_half",
                       "grade_next_season")
)


# ---- Feature sets used throughout ----------------------------------------------

# Full model: everything, including where the pitch crossed the plate.
# The fair comparison for FanGraphs' Pitching+.
all_features <- default_experiment$features

# No-location model: drops location AND the approach angles (vaa, haa), which
# are measured at the plate and largely give away location. Still knows the
# count and batter side. The fair comparison for Stuff+.
no_location_features <- c(setdiff(feature_groups$stuff, c("vaa", "haa")),
                          "arm_angle", "fastball_diffs", "pitch_type",
                          "count", "handedness")

# Pure stuff: only the ball's physics (velocity, movement, spin, release,
# extension, arm angle, differences from the fastball, pitch type).
# No count, no batter side, no location.
pure_stuff_features <- c(setdiff(feature_groups$stuff, c("vaa", "haa")),
                         "arm_angle", "fastball_diffs", "pitch_type")

# Version 2 settings (chapter 7), shared by every v2 recipe so they can't drift:
#   - each pitch compared with the pitcher's main fastball SO FAR this season
#   - run values for the actual count AND base-out state
#   - the pitcher rule: each pitcher counts for at most 7,000 pitches, and
#     every leaf needs 2 pitchers' worth
v2 <- function(...) {
  experiment(
    fastball_baseline = "so_far",
    run_value_context = "base_out",
    params            = tweak("default", pitcher_cap = 7000, pitchers_per_leaf = 2),
    ...
  )
}

# The 2015-2019 era: no arm angle (not recorded before 2020) and no spin axis
# (not recorded in 2015-2016), so nothing that depends on them either.
era_drop <- c("arm_angle", "spin_axis", "axis_diff")
era_features    <- setdiff(resolve_features(all_features), era_drop)
era_no_location <- setdiff(resolve_features(no_location_features), era_drop)


experiments <- list(

  # ==========================================================================
  # CHAPTER 1. First experiments (2017-2019 data)
  # ==========================================================================
  # The first ideas, from before the project moved to 2020-2026. Most were
  # never run; they're kept as examples of what a recipe can change.

  baseline = experiment(
    description = "Everything in, one model per component"
  ),

  stuff_only = experiment(
    description = "Stuff+ style: what the ball does, no location/count/batter",
    features    = c("stuff", "arm_angle", "fastball_diffs", "pitch_type")
  ),

  no_fastball_diffs = experiment(
    description = "Baseline without the fastball-difference features",
    features    = setdiff(all_features, "fastball_diffs")
  ),

  by_pitch_group = experiment(
    description = "Separate models for fastballs, breaking balls and offspeed",
    structure   = "by_pitch_group"
  ),

  shallow_trees = experiment(
    description = "Baseline with shallower, more regularized trees",
    params      = "shallow"
  ),

  tuned = experiment(
    description = "Baseline with a quick random search per model",
    tuning      = "quick_random"
  ),

  direct_run_value = experiment(
    description = "One model predicting run value directly (no chain)",
    pipeline    = "direct"
  ),

  trackman_era = experiment(
    description   = "Train 2015-2019 (TrackMan), test 2020 (Hawk-Eye)",
    train_seasons = 2015:2019,
    test_seasons  = 2020
  ),


  # ==========================================================================
  # CHAPTER 2. Predicting one future season, and how many folds to use
  # ==========================================================================
  # Learn from two or three seasons, grade every pitcher in the next one.
  # The fold-count study compares 5, 10 and 20 pitcher folds on the same
  # windows: more folds = each model learns from more pitchers (80/90/95%) at
  # more training time. 20 folds became the standard.

  train_2022_2024 = experiment(
    description   = "Train 2022-2024, predict every 2025 pitcher (5 folds)",
    train_seasons = 2022:2024,
    test_seasons  = 2025,
    pitcher_folds = 5
  ),

  train_2023_2024 = experiment(
    description   = "Train 2023-2024, predict every 2025 pitcher (5 folds)",
    train_seasons = 2023:2024,
    test_seasons  = 2025,
    pitcher_folds = 5
  ),

  train_2022_2024_10_folds = experiment(
    description   = "Train 2022-2024, predict 2025, 10 pitcher folds",
    train_seasons = 2022:2024,
    test_seasons  = 2025,
    pitcher_folds = 10
  ),

  train_2022_2024_20_folds = experiment(
    description   = "Train 2022-2024, predict 2025, 20 pitcher folds",
    train_seasons = 2022:2024,
    test_seasons  = 2025,
    pitcher_folds = 20
  ),

  train_2023_2024_10_folds = experiment(
    description   = "Train 2023-2024, predict 2025, 10 pitcher folds",
    train_seasons = 2023:2024,
    test_seasons  = 2025,
    pitcher_folds = 10
  ),

  train_2023_2024_20_folds = experiment(
    description   = "Train 2023-2024, predict 2025, 20 pitcher folds",
    train_seasons = 2023:2024,
    test_seasons  = 2025,
    pitcher_folds = 20
  ),

  # Location study: identical models with and without location.
  #   compare_runs("location_known", "location_blind")

  location_known = experiment(
    description   = "Location study: all features, including location",
    train_seasons = 2023:2024,
    test_seasons  = 2025
  ),

  location_blind = experiment(
    description   = "Location study: no location, no approach angles",
    train_seasons = 2023:2024,
    test_seasons  = 2025,
    features      = no_location_features
  ),

  location_known_2026 = experiment(
    description   = "Location study (2026): all features, including location",
    train_seasons = 2024:2025,
    test_seasons  = 2026
  ),

  location_blind_2026 = experiment(
    description   = "Location study (2026): no location, no approach angles",
    train_seasons = 2024:2025,
    test_seasons  = 2026,
    features      = no_location_features
  ),


  # ==========================================================================
  # CHAPTER 3. The main stage: an honest grade for every pitcher, 2020-2026
  # ==========================================================================
  # Pitchers are split into 20 fixed groups. For each group, models learn from
  # every OTHER pitcher's 2020-2026 pitches, then grade this group in all
  # seven seasons. Every pitcher-season gets a grade from models that never
  # saw that pitcher. These are the grades compared with FanGraphs.

  # The full model (vs. Pitching+)
  all_seasons_20_folds = experiment(
    description   = "Train + score 2020-2026, 20 pitcher folds, every pitcher-season",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20
  ),

  # The no-location model (vs. Stuff+). The best honest model so far.
  all_seasons_20_folds_blind = experiment(
    description   = "Train + score 2020-2026, 20 pitcher folds, location-blind",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features
  ),

  # Pure stuff: pitch physics only, graded with count-neutral run values
  pure_stuff_20_folds = experiment(
    description      = "Pure stuff: pitch physics only, no count/batter/location (2020-2026, 20 pitcher folds)",
    train_seasons    = 2020:2026,
    test_seasons     = 2020:2026,
    pitcher_folds    = 20,
    features         = pure_stuff_features,
    grade_run_values = "neutral"
  ),

  # Run-value target: one model on each pitch's change in run expectancy,
  # instead of the five-model chain
  all_seasons_20_folds_direct = experiment(
    description   = "Run-value target: one model on delta_run_exp (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    pipeline      = "direct"
  ),

  all_seasons_20_folds_direct_blind = experiment(
    description   = "Run-value target, no location (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    pipeline      = "direct",
    features      = no_location_features
  ),


  # ==========================================================================
  # CHAPTER 4. Trying to make the honest model better
  # ==========================================================================
  # Each of these changes one thing about a chapter 3 model. None of them
  # clearly beat the originals.

  # Add raw plate height back next to the zone-relative height
  all_seasons_20_folds_edges_z = experiment(
    description   = "Test: zone-edge location plus raw plate_z (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = c(setdiff(all_features, "location_edges"), "location_edges_z")
  ),

  # Break vs. expected break: how much more (or less) a pitch moves than its
  # arm angle predicts for its pitch type that season
  all_seasons_20_folds_blind_break = experiment(
    description   = "No-location model + break vs. expected break (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = c(no_location_features, "break_vs_expected")
  ),

  all_seasons_20_folds_break = experiment(
    description   = "Full model + break vs. expected break (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = c(all_features, "break_vs_expected")
  ),

  # Run value on contact: the contact step predicts the actual run value of
  # balls in play instead of xwOBA (catches double plays and spray, but adds
  # the luck of balls in play)
  all_seasons_20_folds_blind_contact_rv = experiment(
    description   = "No-location model, run value on contact (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    pipeline      = "chain_rv",
    features      = no_location_features
  ),

  all_seasons_20_folds_contact_rv = experiment(
    description   = "Full model, run value on contact (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    pipeline      = "chain_rv"
  ),

  # Separate models for fastballs (FF, SI, FC), breaking balls (SL, ST, SV,
  # CU, KC, CS) and offspeed (CH, FS, FO, SC)
  all_seasons_20_folds_blind_grouped = experiment(
    description   = "No-location model, separate models by pitch group (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    structure     = "by_pitch_group",
    features      = no_location_features
  ),

  all_seasons_20_folds_grouped = experiment(
    description   = "Full model, separate models by pitch group (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    structure     = "by_pitch_group"
  ),


  # ==========================================================================
  # CHAPTER 5. Cheating on purpose (diagnostics, NOT real grades)
  # ==========================================================================
  # A pitcher's release point, extension and movement are nearly unique, so a
  # model that has seen his pitches can recognize him and hand back his own
  # results. These runs leak on purpose, to see what leaking does to every
  # test, and whether FanGraphs' grades look like it.

  # ---- Cheat 1 ("LEAKY"): saw the pitcher's OTHER seasons ----
  # Leave one season out, pitchers not separated: a 2023 grade comes from
  # models trained on 2020-2022 and 2024-2026, this pitcher included.

  leaky_chain_season_folds = experiment(
    description   = "LEAKY: five-model chain, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE
  ),

  leaky_blind_season_folds = experiment(
    description   = "LEAKY: no-location model, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE,
    features      = no_location_features
  ),

  leaky_pure_stuff_season_folds = experiment(
    description      = "LEAKY: pure stuff, leave one season out, pitchers not separated",
    train_seasons    = 2020:2026,
    test_seasons     = 2020:2026,
    pitcher_folds    = 1,
    season_folds     = TRUE,
    features         = pure_stuff_features,
    grade_run_values = "neutral"
  ),

  leaky_direct_season_folds = experiment(
    description   = "LEAKY: run-value target, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE,
    pipeline      = "direct"
  ),

  leaky_direct_blind_season_folds = experiment(
    description   = "LEAKY: no-location run-value target, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE,
    pipeline      = "direct",
    features      = no_location_features
  ),

  # ---- Cheat 2 ("IN-SAMPLE"): saw everything, the graded season included ----
  # Train on every pitcher in every season, then grade those same pitches:
  # what you get by fitting one model on all the data and publishing its
  # predictions for that data.

  all_seasons_in_sample = experiment(
    description     = "DIAGNOSTIC: in-sample, trained on every pitcher it grades (2020-2026)",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0      # score everyone, train on everyone
  ),

  all_seasons_in_sample_blind = experiment(
    description     = "DIAGNOSTIC: in-sample, no location (2020-2026)",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0,
    features        = no_location_features
  ),

  all_seasons_in_sample_direct = experiment(
    description     = "DIAGNOSTIC: in-sample, run-value target (2020-2026)",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0,
    pipeline        = "direct"
  ),

  all_seasons_in_sample_direct_blind = experiment(
    description     = "DIAGNOSTIC: in-sample, no-location run-value target (2020-2026)",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0,
    pipeline        = "direct",
    features        = no_location_features
  ),


  # ==========================================================================
  # CHAPTER 6. Tuning: stop the trees from learning one pitcher
  # ==========================================================================
  # Hyperparameters tuned here (explained in R/04_train.R and R/12_tuning.R):
  #   max_depth          how many questions in a row a tree can ask
  #   pitcher_cap        the most pitches any one pitcher counts for
  #   pitchers_per_leaf  how many pitchers' worth every leaf needs; at 2, no
  #                      pitcher can be more than half of any leaf
  # The search scores every combination on pitchers the model never trained
  # on, picks the best per component, then trains the usual 20 honest folds
  # with the winners. Run it in quick mode first (overnight), check
  # plot_tuning(), then in full mode.

  tune_blind_pitcher_rule = experiment(
    description   = "Tuning: no-location model, search max_depth x pitcher_cap x pitchers_per_leaf (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    tuning        = "pitcher_grid"
  ),

  # The rule by hand, no search: every leaf needs 2 pitchers' worth, each
  # pitcher counts for at most 1,000 pitches
  all_seasons_20_folds_blind_two_pitchers = experiment(
    description   = "No-location model, pitcher rule: cap 1,000 pitches, 2 pitchers per leaf (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    params        = tweak("default", pitcher_cap = 1000, pitchers_per_leaf = 2)
  ),

  # Round 1b: higher caps (3,000 to 10,000), up to 6 pitchers per leaf, depth up to 12
  tune_blind_pitcher_rule_wide = experiment(
    description   = "Tuning round 1b: no-location model, caps 3,000-10,000, 2-6 pitchers per leaf, depth 4-12 (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    tuning        = "pitcher_grid_wide"
  ),

  # Deeper trees in full mode, with the pitcher rule on. The search used
  # 300,000-pitch samples; full mode has ~15x more pitches, which can support
  # more questions per tree. The pitcher rule (each pitcher counts for at most
  # 7,000 pitches, every leaf needs 2 pitchers' worth) keeps the deeper trees
  # from carving out leaves of one pitcher. Only max_depth changes between them.
  all_seasons_20_folds_blind_depth8 = experiment(
    description   = "No-location model, max_depth 8, pitcher rule (cap 7,000, 2 per leaf) (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    params        = tweak("default", max_depth = 8, pitcher_cap = 7000, pitchers_per_leaf = 2)
  ),

  all_seasons_20_folds_blind_depth10 = experiment(
    description   = "No-location model, max_depth 10, pitcher rule (cap 7,000, 2 per leaf) (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    params        = tweak("default", max_depth = 10, pitcher_cap = 7000, pitchers_per_leaf = 2)
  ),

  all_seasons_20_folds_blind_depth12 = experiment(
    description   = "No-location model, max_depth 12, pitcher rule (cap 7,000, 2 per leaf) (2020-2026, 20 pitcher folds)",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features,
    params        = tweak("default", max_depth = 12, pitcher_cap = 7000, pitchers_per_leaf = 2)
  ),

  # ==========================================================================
  # CHAPTER 7. Version 2 (December 2026 review)
  # ==========================================================================
  # Everything decided in the December 2026 review (DECISIONS.md), in one set
  # of recipes. The v2 settings are defined once, in v2() above.

  # ---- The honest grades, 2020-2026 ----------------------------------------
  all_seasons_20_folds_v2 = v2(
    description   = "v2 full model (Pitching+ comparison): 2020-2026, 20 pitcher folds",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20
  ),

  all_seasons_20_folds_blind_v2 = v2(
    description   = "v2 no-location model (Stuff+ comparison): 2020-2026, 20 pitcher folds",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 20,
    features      = no_location_features
  ),

  # ---- The 2015-2019 era: its own models, trained only on 2015-2019 --------
  era_2015_2019_20_folds_v2 = v2(
    description   = "v2 era model, full: 2015-2019 only, no arm angle or spin axis, 20 pitcher folds",
    train_seasons = 2015:2019,
    test_seasons  = 2015:2019,
    pitcher_folds = 20,
    features      = era_features
  ),

  era_2015_2019_20_folds_blind_v2 = v2(
    description   = "v2 era model, no location: 2015-2019 only, no arm angle or spin axis, 20 pitcher folds",
    train_seasons = 2015:2019,
    test_seasons  = 2015:2019,
    pitcher_folds = 20,
    features      = era_no_location
  ),

  # ---- The leak tests again, with the v2 settings --------------------------
  # Same settings as the honest v2 models; only how pitchers are kept apart
  # changes. Cheat 1 leaves a season out (the pitcher's other seasons are in);
  # cheat 2 trains on everything it grades.
  leaky_chain_season_folds_v2 = v2(
    description   = "LEAKY v2: full model, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE
  ),

  leaky_blind_season_folds_v2 = v2(
    description   = "LEAKY v2: no-location model, leave one season out, pitchers not separated",
    train_seasons = 2020:2026,
    test_seasons  = 2020:2026,
    pitcher_folds = 1,
    season_folds  = TRUE,
    features      = no_location_features
  ),

  all_seasons_in_sample_v2 = v2(
    description     = "DIAGNOSTIC v2: in-sample, full model, trained on every pitcher it grades",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0
  ),

  all_seasons_in_sample_blind_v2 = v2(
    description     = "DIAGNOSTIC v2: in-sample, no-location model, trained on every pitcher it grades",
    train_seasons   = 2020:2026,
    test_seasons    = 2020:2026,
    pitcher_folds   = 1,
    pitcher_holdout = 0,
    features        = no_location_features
  )
)
