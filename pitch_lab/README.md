# Pitch Model Lab

*Gavin Rodriguez · 2026*

This is a lab for building pitch quality models from Statcast data, testing them honestly, and comparing them with the public ones: FanGraphs' **Stuff+** and **Pitching+**, and **PitchingBot**. It started as "build the best pitch model I can," and turned into an investigation of why I couldn't catch FanGraphs, and what that says about how their grades are made.

The story is below, chapter by chapter, with the real numbers. After that: how to use the lab, and what every file does.

---

## The short version

- My best **honest** model predicts next season's ERA- at **r = .318**. Stuff+ gets **.383**. With location, mine gets **.291**; Pitching+ **.358**.
- Nothing honest I tried closed that gap.
- When I let my model **cheat on purpose**, by training on the pitchers it grades, the gap disappears: **.385 vs .383** for Stuff+, **.348 vs .354** for Pitching+.
- Stuff+ also **jumps in a pitcher's lucky seasons**, which pitch physics can't see, more than any version of my model, even the cheating one.
- Against the one public grade that looks honest (PitchingBot's **botOvr**, .294), my honest model **ties**.

The conclusion: Stuff+ and Pitching+ behave like models that grade the pitches they learned from, so they aren't a fair bar for an honest model. The full write-up is `reports/stuff_plus_leak_report.html`.

> How to read the numbers: **r** is a correlation from 0 (no relationship) to 1 (perfect). Here they're flipped so higher means "better grade, lower ERA-." **ERA-** is ERA relative to league average: 100 is average, lower is better. Gaps under about .02 are noise; .05 or more is big.

---

## The story

### Chapter 1. Building a pitch model

A pitch quality model answers one question: *how good was that pitch, no matter what happened to it?* A hanging slider that gets popped up was still a bad pitch. The model judges the pitch by what usually happens to pitches like it.

Mine does it in five steps. For every pitch, a separate XGBoost model predicts:

1. Did the batter **swing**?
2. If he took it, was it a **called strike**?
3. If he swung, did he **whiff**?
4. If he made contact, was it put **in play**?
5. If it was in play, how good was the **contact** (xwOBA)?

Those five probabilities get combined with run values (what a strike, ball, or ball in play is worth in that count) into one **expected run value** per pitch. Average a pitcher's pitches and you get his grade, on a 100 scale where 10 points is one standard deviation within the season.

The model sees the pitch's physics (velocity, movement, spin, release point, extension, arm angle, how it differs from his fastball, pitch type). Depending on the version, it also sees the count, batter side, and where the pitch crossed the plate.

- The **no-location model** drops location. It's the fair comparison for Stuff+.
- The **full model** includes location. It's the fair comparison for Pitching+.
- The **pure stuff model** sees physics only: no count, no batter side.

### Chapter 2. Keeping it honest

Here's the trap that drives the whole project. A pitcher's release point, extension and movement are nearly unique to him. To a flexible model, his pitches are a fingerprint. If his pitches are in the training data, the model can partly learn *who he is* and hand back his own results instead of judging the pitch. That isn't measurement; it's memory.

The fix is **pitcher folds**. Pitchers are split into 20 fixed groups by player ID. The model is trained 20 times, each time leaving one group out and grading that group. Every pitcher ends up graded by models that never saw a single pitch from him.

Early experiments (chapters 1-2 of `experiments.R`) tried training windows, fold counts (5, 10, 20) and location vs. no location on single seasons. 20 folds became the standard: each model learns from 95% of pitchers.

### Chapter 3. Every pitcher, 2020-2026, against FanGraphs

The main runs grade every pitcher-season from 2020 to 2026 with 20 pitcher folds, then compare with FanGraphs on 1,724 pitcher-seasons (30+ IP in back-to-back seasons).

| Grade | Predicts next season's ERA- |
|---|---|
| Stuff+ (FanGraphs) | .383 |
| botStf (PitchingBot) | .351 |
| **My no-location model (honest)** | **.318** |
| My pure stuff model (honest) | .260 |
| Pitching+ (FanGraphs) | .358 |
| botOvr (PitchingBot) | .294 |
| **My full model (honest)** | **.291** |

Training on every pitch (**full mode**) instead of a 300k sample (**quick mode**) helped: the no-location model went from .294 to .318. But a gap of about .065 to Stuff+ remained.

### Chapter 4. Trying to catch up

Everything I tried to make the honest model better:

| Idea | Result |
|---|---|
| Train on every pitch (full mode) | Helped: .294 → .318 |
| Let a regression re-weight the five pieces of the grade | Small gain: next-season R² .097 → .114 |
| Add raw plate height back | Tiny: .291 → .299 (full model) |
| Break vs. expected break (movement relative to arm slot) | No change |
| Separate models for fastballs / breaking / offspeed | Worse (.294 → .279, quick mode) |
| One model on run value instead of the five-step chain | Worse (.318 → .285) |
| Pure stuff (drop count and batter side) | Worse (.260) |
| Predict run value on contact instead of xwOBA | Built, not run yet |

None of it got close to .383. So I started asking a different question: what if Stuff+ isn't doing something better, but something different?

### Chapter 5. Cheating on purpose

To see what a leak looks like, I built the same model in two cheating versions (chapter 5 of `experiments.R`):

- **Cheat 1 ("LEAKY")**: leave one season out, pitchers not separated. A 2023 grade comes from models trained on 2020-22 and 2024-26, so the model knows the pitcher from his other seasons.
- **Cheat 2 ("IN-SAMPLE")**: train on everything, then grade the same data. This is the simplest way to make a leaderboard: fit once, publish the predictions.

The more my model was allowed to see, the more it turned into FanGraphs:

| Gap to FanGraphs, next season's ERA- | Stuff+ | Pitching+ |
|---|---|---|
| Honest | .064 | .069 |
| Cheat 1 | .010 | .023 |
| Cheat 2 | −.002 | .006 |

### Chapter 6. The tells

A matching number could be a coincidence, so I looked for patterns only a cheating model would show.

- **The same-season tell.** Cheat 1 never sees the season it grades; Cheat 2 does. Both tie FanGraphs on next season, but only Cheat 2 gets close on *this* season (gap to Pitching+: Cheat 1 .047, Cheat 2 .014). Training on a season soaks up its random noise, which makes a grade "describe" that season unusually well. FanGraphs shows that boost.
- **The fingerprint.** Across five tests at once, FanGraphs sits .005 from my Cheat 2 model on average, and 8-9 times farther from my best honest one.
- **Luck spikes (the biggest problem).** Some seasons a pitcher's ERA is far better than his skills suggest. Pitch physics can't see that, so an honest grade shouldn't jump that year. Stuff+ does: its grade bump lines up with luck at +.061, against −.009 for my honest model and +.015 for my Cheat 2 model. In the 50 luckiest seasons Stuff+ grades 0.19 SD higher than in the 50 unluckiest; my honest model, 0.04.
- **Following each season's ERA.** Stuff+'s year-to-year changes follow ERA changes more than pure physics can explain (+.068 over my pure stuff model); Pitching+'s more than my honest full model (+.038).
- **Stability.** Stuff+ is the least stable grade of all (.802 year to year, vs .865 for my honest model) yet the best at describing the current season. That fits a model that learns each season's results and forgets them the next year.
- **PitchingBot.** botStf shows a weaker version of the same signs. botOvr looks honest, and my honest full model ties it (.291 vs .294).

The strongest objection: maybe FanGraphs simply built a better honest model, and mine is untuned. That's what chapter 7 tests.

### Chapter 7. What's next

1. **Cheat 3.** Train a separate model on each season and grade that same season, the way a leaderboard refit every year would work. If it reproduces Stuff+'s luck spikes (about +.06) and low stability (about .80), the case is close to airtight.
2. **Tune the honest models.** Search XGBoost settings on held-out pitchers. If the no-location model gets within .02 of .383, "FanGraphs is just better" wins.
3. **Leaderboard snapshots.** Save FanGraphs' grades now and download them again after their next model update. If grades for finished seasons change, those seasons were refit. This one just takes waiting.

---

## Using the lab

### Setup (once)

1. Open this folder as an RStudio project, or set it as the working directory.
2. Put the season files (`statcast_2015.rds` … `statcast_2026.rds`) in `data/`.
3. Put the FanGraphs leaderboard export in `extra_data/fangraphs_data.csv`.
4. Install XGBoost 3.x: `install.packages("xgboost")`.

### Every session

```r
source("lab.R")   # loads everything and prints where things stand
```

| You want to... | Run |
|---|---|
| Build one model | `run_experiment("all_seasons_20_folds_blind", mode = "full")` |
| Build everything not yet built (quick mode) | `run_pending("quick")` |
| Rebuild the reports | `build_reports()` |
| Every pitcher-season, every grade, sortable | `build_pitcher_leaderboard()` |
| See every run, ranked | `leaderboard()` |
| Everything about one run | `show_run("all_seasons_20_folds_blind")` |
| Is A really better than B? | `compare_runs("all_seasons_20_folds", "all_seasons_20_folds_blind")` |
| Every pitcher's grade, piece by piece | `rating_breakdown("all_seasons_20_folds_blind")` |
| Every valid choice for an experiment | `show_options()` |
| Tuning results: every setting tried / the winners / heat map | `tuning_results(name)`, `tuning_winners(name)`, `plot_tuning(name)` |
| Does any leaf come from just one pitcher? | `leaf_check(name, component = "whiff")` |

To run all the key models in full mode overnight and rebuild the reports, from a Terminal in this folder:

```
caffeinate -i Rscript run_full.R
```

Finished runs are skipped, so it's safe to stop and restart.

### Quick vs. full mode

- **quick**: at most 300,000 training pitches per model. For trying ideas.
- **full**: every pitch. For the real numbers. A full 20-fold run takes hours.

---

## What's in the folder

```
README.md                  this file
lab.R                      start here: source("lab.R")
experiments.R              every model recipe, in the order of the story above
my_tests.R                 add your own tests here (one example inside)
run_full.R                 run the key models in full mode, then rebuild the reports

fangraphs_comparison.Rmd   the main report: my grades vs. Stuff+, Pitching+ and PitchingBot,
                           plus the leak tests (build_reports() writes it to reports/)
diagnose_components.Rmd    what each piece of the grade is worth: reliability, weights
dashboard.Rmd              the general leaderboard of every run (build_dashboard())

reports/                   the finished HTML pages
  stuff_plus_leak_report.html   the full write-up of the leak investigation
  in_sample_simple.html         one-page version: the gap, and how cheating closes it
  in_sample_case.html           the longer version with every table
  fangraphs_comparison.html     the main report
  pitcher_leaderboard.html      every pitcher-season: our grades, FanGraphs, PitchingBot
  diagnose_components_full.html the component report (full-mode runs)

R/                         the lab's machinery (you rarely need to open these)
  00_settings.R            folders, threads, quick/full sizes
  01_options.R             the menu: features, components, pipelines, structures, presets
  02_data.R                loading seasons, preparing pitches, choosing test pitchers
  03_experiments.R         checking experiments, fingerprints, run IDs
  04_train.R               training, saving, turning predictions into run values
  05_tests.R               the test system and built-in tests
  06_results.R             status screen, leaderboards, compare_runs()
  07_plots.R               plots
  08_dashboard.R           build_reports() and build_dashboard()
  09_ratings.R             rating_breakdown(): every piece of a pitcher's grade;
                           pitcher_check(): one pitcher, honest vs. leaky versions
  10_shap.R                SHAP values: why each model predicts what it does
  11_pitcher_leaderboard.R build_pitcher_leaderboard() (page layout in R/templates/)
  12_tuning.R              tuning results, heat maps, and the leaf check
  13_outings.R             forecasting: park factors, lineups, one row per outing
  14_forecast_inputs.R     what was known before each outing (and each game day)
  15_forecast_models.R     next-outing forecasts, percentiles, ceilings, scoreboard
  16_usage.R               every rostered pitcher, every game day; leverage index
  17_usage_models.R        who pitches today, how much, and how many runs
  18_explorer.R            build_forecast_explorer(): the forecasts by day, game, pitcher

data/                      Statcast season files
extra_data/                FanGraphs export, and data files the reports write
runs/                      every finished model, saved (about 18 GB; don't edit by hand)
archive/                   old scripts and superseded reports, kept for reference
```

---

## Reference

### Writing an experiment

Every experiment in `experiments.R` starts from `default_experiment` and lists only what changes:

```r
my_idea = experiment(
  description   = "No-location model with deeper trees",
  train_seasons = 2020:2026,
  test_seasons  = 2020:2026,
  pitcher_folds = 20,
  features      = no_location_features,
  params        = tweak("default", max_depth = 8)
)
```

| Setting | What it controls |
|---|---|
| `train_seasons`, `test_seasons` | Seasons to learn from, and seasons to grade |
| `pitcher_folds` | Number of pitcher groups (20 = honest standard). 1 = single holdout |
| `pitcher_holdout` | With 1 fold: share of pitchers held out (0 = grade everyone, in-sample) |
| `season_folds` | `TRUE` = leave one season out, pitchers mixed (Cheat 1) |
| `pipeline` | `chain` (five models), `direct` (one run-value model), `chain_rv` |
| `features` | Feature groups or single columns (`show_options()`) |
| `structure` | `single`, `by_pitch_group`, `by_pitcher_hand` |
| `params`, `tuning` | XGBoost settings, and optional random search |
| `grade_run_values` | `auto`, `actual_count` or `neutral` run values in the grade |
| `fastball_baseline` | `so_far`: compare each pitch with his main fastball so far that season (leave out for the whole season) |
| `run_value_context` | `base_out`: run values for the real count and base-out state (leave out for count only) |
| `tests` | Which tests to run on the finished model |

Each recipe gets a fingerprint. Editing one makes a new run and keeps the old one (marked "old"). Changing only `description` or `tests` doesn't retrain. To add a new choice (a feature group, a preset, a component), add one entry to the matching list in `R/01_options.R`.

### Tuning and the pitcher rule

Tuning tries many settings and keeps the one that predicts best on pitchers the model never trained on. The hyperparameters `tuning = "pitcher_grid"` searches:

| Hyperparameter | What it controls | Values searched |
|---|---|---|
| `max_depth` | How many yes/no questions in a row a tree can ask (how specific it can get) | 4, 6, 8, 10 |
| `pitcher_cap` | The most pitches any one pitcher counts for; above it, his pitches are weighted down | 300, 600, 1,000, 2,000, 3,000 |
| `pitchers_per_leaf` | How many pitchers' worth of pitches every leaf needs. At 2, no pitcher can be more than half of any leaf, so a tree can't just learn how good one pitcher is | 1, 2, 3, 4 |

The last two are the **pitcher rule** (explained in `R/04_train.R`). You can also set them by hand: `params = tweak("default", pitcher_cap = 1000, pitchers_per_leaf = 2)`. `leaf_check()` then confirms it: it counts how many leaves have fewer than 2 pitchers with 20+ pitches each.

Run `tune_blind_pitcher_rule` in quick mode first (overnight), look at `plot_tuning("tune_blind_pitcher_rule")`, then run it in full mode.

### Tests

Built-in tests run on every finished model: `component_metrics` (accuracy of each of the five models on unseen pitchers), `calibration`, `grade_split_half` (does the grade hold up between halves of a season?) and `grade_next_season`. Add your own in `my_tests.R` with `register_test()`, then `run_tests(tests = "my_test")` runs it on every saved model without retraining.

### Plots and SHAP

```r
plot_importance("all_seasons_20_folds_blind", component = "whiff")
plot_pitches("all_seasons_20_folds_blind", "whiff", x_var = "release_speed", y_var = "ivb")
plot_shap("all_seasons_20_folds_blind", "whiff")
plot_shap_dependence("all_seasons_20_folds_blind", "whiff", "ivb")
```

### Where a run is saved

```
runs/<experiment>__<mode>__<fingerprint>/
  config.rds        the recipe exactly as it was run
  models/           every XGBoost model (one per step, segment and fold)
  predictions.rds   every graded pitch with its predictions
  tests/            one file per test result
  info.rds          timings and sizes (written last, so it marks "complete")
```

### Memory

Seasons are loaded once per session and kept in memory (about 250 MB each). If R slows down, run `clear_season_cache()`.
