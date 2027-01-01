# Decisions log

Every choice in the project, reviewed with Gavin one section at a time
(December 30, 2026). "Approved" means it stays as is; "Change" means it's on
the to-do list below.

## ⚠️ MOST IMPORTANT

**Gavin writes the final report in his own words.** Anything Claude drafts
(the current `reports/stuff_plus_leak_report.html`, write-ups, summaries) is
scaffolding: numbers, structure and notes for Gavin to work from, never the
final text. Don't publish or present a Claude-written draft as the report.

---

## To do (from the review)

1. **Fastball comparisons use "season so far"**, not the whole season (the
   whole-season average lets a June grade know about his September fastball).
2. **Grades for 2015-2019** with separate older-era models: trained on those
   years only, without arm angle (missing before 2020) or spin axis (missing
   2015-16). TrackMan era (2015-19) vs. Hawk-Eye (2020+) kept apart.
3. **Run values use the actual base-out state** (a pitch in a bases-loaded
   spot counts for its real situation), not an average over situations.
   Needs base/out columns: the new Statcast downloads have them for
   2017-2026; 2015-2016 need the extra download too.
4. **Production = 20 pitcher-group models**, not one frozen model. Each
   pitcher is always graded by the model that never saw him (new pitchers
   fall into a group automatically). Any season can be graded, including
   training seasons. **Retrain weekly** during the season.
5. **The pitcher rule everywhere** (cap 7,000 pitches per pitcher; every
   tree leaf needs 2 pitchers' worth), in the 20-fold grades and production.
6. **Leaderboards open to everyone by default** (Min pitches starts at 0);
   Gavin filters himself.
7. **Report wording:** Stuff+ and Pitching+ are "probably" grading pitches
   they learned from, "but we can't know for sure."
8. **PitchingBot framing:** botOvr looks honest (luck bump -.033, ties the
   honest model); botStf does show a luck bump (+.038). State both.
9. **Tyler Rogers:** check it against the data (his Pitching+ vs. his honest
   grade vs. the cheating models), then include it if it holds.
10. **Re-run the leak tests after retraining** and update the numbers.

11. **License: all rights reserved.** The package (and lab) are public to
    read, but nobody may use, copy or modify them without Gavin's permission.
    (Copies taken while the package was MIT-licensed keep that license; the
    change applies from now on.)
12. **Package email:** gadarod12@gmail.com (public in the package file).
13. **Models aren't shared.** No model download for others.
14. **Team rows clickable** in the leaderboard (every pitch a staff threw).
15. **Forecast test seasons start in 2019** (once 2015-2019 grades exist):
    2019 predicted from 2015-2018, and so on through 2026.
16. **Park factor: the (wOBA - xwOBA) gap is the main one.** Same hitters at
    home and away controls for who they are; the gap controls for how hard
    they hit it (an Arenado type doesn't inflate Coors).
17. **ERA- uses the gap park factor too**, converted from wOBA points to runs.
18. **Ridge dropped** from the forecast models.
19. **Full forecast distributions:** quantiles at the 1st, 10th, 20th, ...,
    90th and 99th percentiles, each checked (about 10% of outcomes below the
    10th, and so on), instead of one 80% range.
20. **Leverage by average leverage index (LI)** instead of 'late & close' /
    'save spot': LI for every game state (inning, half, outs, bases, score)
    built from the win-probability swings in our own Statcast data; each
    reliever's average entry LI this season and last.
21. **Usage scaling stays**, applied as the final step.
22. **Expected run value uses the XGBoost run value forecast** (not the time
    series). Needs forecast inputs for every pitcher-day, not just days he
    pitched.
23. **Keep both starter innings forecasts** (outing model and usage model)
    and compare them.

Items 1-5 all mean retraining the pitch models: do them together, once.
Then everything downstream (pitch table, leak tests, outings, forecasts,
usage) gets rebuilt on the new grades.

---

## Approved as is

### 1. Data and the pitch model
- Regular season only; bunts, pitchouts and untracked pitches dropped.
- Lefties mirrored so one model covers both arms.
- Five-model chain: swing, called strike, whiff, in play, xwOBA on contact.
- Run values learned from the training data (strike/ball/foul by count;
  in-play value from xwOBA). Outs are included (a 2-strike strike is the
  strikeout; weak contact is an out).
- Balls in play graded on xwOBA, not on whether they fell for hits.
- Statcast pitch labels used as they are; FanGraphs grouping only for display.

### 2. The two grades
- Stuff: velocity, vertical/horizontal break, spin rate, spin axis, spin per
  mph, release height/side, extension, arm angle, differences from his main
  fastball, pitch type, count, batter side, same-hand matchup.
- Stuff leaves out approach angles (they mostly reveal location).
- Pitching: Stuff plus approach angles and location.
- Location relative to the zone (inches from the edge, inside/outside half,
  height scaled to the batter's zone).
- Count and handedness are inputs; who's batting is not.
- Fastball differences are from his main fastball (most-thrown FF/SI/FC).

### 3. Keeping it honest
- 20 fixed pitcher groups; a pitcher's whole career sits in one group.
- Early stopping on 15% of the training pitchers.
- XGBoost: learning rate 0.05, depth 6, 80% rows / 80% inputs per tree.
- The forecasting tests accept a small time leak (grades for a season come
  from models that saw other pitchers' later seasons); noted in write-ups.

### 4. The grade scale and leaderboards
- 100 + 10 x SDs above average, vs. pitchers with 200+ pitches that season.
- Short windows use the full-season yardstick.
- Pitch-type grades vs. the same type (50+ pitches), FanGraphs grouping.
- Single-pitch grades: 100 = average pitch of that type that season.
- Mix-adjusted grade kept alongside the main grade.

### 5. The Stuff+ leak investigation
- Main yardstick: next-season ERA- (honest Stuff .319, Stuff+ .383, my
  cheating model .385).
- Cheat 1 = season folds; Cheat 2 = fully in-sample.
- The luck test is the second pillar.
- Report public in the lab repo (summary numbers only), to be rewritten in
  Gavin's words.

### 6. The package
- Data home outside the repo (~700 MB); the pitch table is one R file per
  season (no database).
- Daily update at 8:17 AM via a macOS scheduled job (runs on wake).
- plot_rolling(): grades 60-140, March 20 - October 5, orange = Stuff,
  blue = Pitching.

### 7. The outing forecasts
- Skill = share of the league-average guess's squared error removed;
  weights: batters faced (rates, grades), innings (ERA-), equal (innings,
  runs saved).
- Inputs: this-season blocks (1-7, 8-30, 31-60, 61-100, 101+ days), last
  season (whole and 60-day chunks), 2 seasons ago, 3+ seasons ago, velo
  change, workload, game-day facts; blanks stay blank.
- Lineup: batters' xwOBA to date pulled toward last season by 200 PAs;
  opponent team xwOBA to date. **Steamer to add when available.**
- Time series: drifting level per pitcher, settings picked on training
  seasons; grades/rates share one level across roles, innings/runs saved
  one per role.
- Ceilings (whole season incl./excl., raw/fitted) and the future bar.

### 8. The usage model
- Forecasts for every pitcher on the day's active roster plus the announced
  starter; off-roster appearances (~0.5% of innings) left out.
- Announced starter = whoever actually started (no scratches modeled).
- Inputs: fatigue, usage, role/leverage, team context, run value forecast.

---

## Build notes: choices made while building the 23 changes (for Gavin to approve)

Gavin said "do everything in order" while away, so these small choices were
made during the build instead of being asked one by one. Each is easy to
change. Nothing here has been approved yet.

### Pitch models (changes 1-3, 5)
- **New behaviour is opt-in per experiment** (`fastball_baseline = "so_far"`,
  `run_value_context = "base_out"`), so every old run keeps its fingerprint
  and stays on disk. All v2 recipes share one helper, `v2()`, in experiments.R
  (new chapter 7).
- **v2 settings = lab defaults + the pitcher rule (cap 7,000, 2 per leaf).**
  Depth stays 6 (depth 8/10/12 scored within .005).
- **"Main fastball so far"** = his most-thrown fastball type through the day
  before (velo, movement and spin axis averaged over those pitches). First
  outing of a season: last season's main fastball. Debut with no fastball
  yet: blank (about 1.3% of 2024 pitches).
- **Base-out run values:** strike/ball/foul values for each count x 24
  states; a cell with fewer than 30 pitches uses the count's value. Ball in
  play: delta_run_exp ~ xwOBA x state + count, so the xwOBA slope differs by
  state. A pitch with no recorded state falls back to count-only values.
  In a 2023-24 test, pitcher-season grades correlated .93 with the old way.
- **Era models (2015-2019)** drop arm_angle, spin_axis and axis_diff, and
  nothing else (spin rate exists back to 2015).
- **v2 leak tests use the same v2 settings** as the honest models, so only
  the leak differs: leave-one-season-out (full and no-location) and
  in-sample (full and no-location). The direct-run-value and pure-stuff
  leak versions weren't re-made.

### Leak write-up (changes 7-10)
- `pitcher_check("Tyler Rogers")` (R/09_ratings.R): his grade from the honest,
  leave-a-season-out and in-sample v2 models side by side, season by season,
  with runs saved and (if the local FanGraphs file is there) ERA-, Stuff+,
  Pitching+, botStf, botOvr. `location = TRUE` for the full-model versions.
- The report draft got a section 9 **placeholder** listing the agreed
  conclusions, for Gavin to rewrite in his own words. No other report text
  was changed.
- The lab's own pitcher leaderboard keeps its 200-pitch minimum (there the
  100 scale is computed over the pitchers shown); "Min pitches starts at 0"
  was done in the package leaderboard.

### Package (changes 4-6, 11-14)
- **Version 0.2.0.** LICENSE and LICENSE.md both say all rights reserved;
  they say 0.1.0 and the commits up to "Add plot_rolling()" keep MIT.
- **20 pitcher-group models per era** ("modern" 2020 on, "early" 2015-19),
  saved as `models/<era>_<date>/` with 200 files. Pitcher groups use the
  lab's formula. Early stopping uses 15% of the training pitchers, as before.
- **Old model sets are removed automatically, keeping the newest 2 per era**
  (`keep = 2`). About 0.75 GB per set, so weekly retrains would otherwise
  fill the disk.
- **Weekly retrain:** `retrain_models()` trains modern-era models on every
  season through today, then **re-grades this season only** (earlier
  seasons keep their grades). Default schedule: Mondays 1:23 am. It runs only
  between opening day and Oct 11; otherwise it does nothing.
- `grade_season()` can grade any season. It won't replace the lab's imported
  grades unless `overwrite = TRUE`.
- `import_lab_history()` now picks the newest full-mode v2 runs by itself
  (era runs for 2015-2019).
- **Team rows:** a team row opens every pitch its staff threw (adds a
  "Pitcher" column). Pitch files gained a team field, so they rebuild once.
- Training can read season files from several folders (your data home,
  then the lab's data/), and joins outs and runners from the lab's extra
  download for older files.
- README: mechanics updated. The results paragraph is flagged as v1 numbers
  to re-check and rewrite.

### Forecasts (changes 15-19)
- **Park factors for the first seasons:** 2015's parks are neutral (no
  earlier data), 2016 uses 2015 only, 2017 uses 2015-16. Tests start in 2019,
  which has a full 3-season window.
- **ERA- park factor:** pf_era = 1 + (pf_gap / wOBA scale) / league runs per
  PA, all from the same 3-season window. wOBA scale = league OBP / league
  wOBA. Check: Coors 1.23 (the old runs ratio said 1.26), Busch 0.91.
- **"Gap is the main one" = the only park input to the models.** pf_woba and
  pf_runs stay in the tables for reference but aren't model inputs any more.
- **Percentile check for stepped outcomes:** innings come in thirds, so an
  outcome within half a step of a percentile counts half below. Even so,
  relief innings can't line up in the middle: about half of relief outings
  are exactly 1 inning, so the 30th-70th percentiles all land on 1.0 and the
  check reads ~45-60% for all of them. That's the outcome, not the model.
  Other targets were within 1-5 points in the test (2025-26).
- Old forecast results (trained from 2020) must be moved aside before the
  rerun, so they don't mix with the new ones. That's in the run list.

### Usage (changes 20-23)
- **Leverage index:** a state = inning (9 = 9th+), top/bottom, batting
  margin (capped at ±5), outs, runners. LI = average |win-probability swing|
  over a plate appearance in that state ÷ the average over all of them.
  Sparse states are pulled toward the coarser state (inning, half, margin)
  by 50 PAs. Each season's table comes from the 3 seasons before.
- **Relievers' leverage inputs:** average entry LI, and share of entries at
  LI 1.5 or higher, for this season so far and for last season. They replace
  late & close and save spot.
- **The full model for every pitcher-day:** the same inputs as the outing
  model, as of that morning (`build_day_inputs()`), using only earlier
  dates. The lineup he'll face isn't known, so it's filled with the
  opponent's team xwOBA to date. Forecasts are made for every season with
  earlier outings to learn from, not just the test seasons, so the usage
  model can learn from them.
- **That forecast is also the "quality" input** to the chance-he-pitches
  model, replacing the time-series forecast there too.
- **Scaling last:** after chance, innings, batters and run value are all
  predicted, relievers are scaled to the team's bullpen target. Innings,
  batters and run value are kept both raw and scaled, and both are scored.
- **Starter innings, both ways:** the scoreboard compares the usage model's
  and the full outing model's innings forecasts on the same starts.
- Usage seasons stay 2020-2026 (rosters start in 2020).

### Forecast explorer (asked for Dec 30, built that night)
- `build_forecast_explorer()` (R/18_explorer.R) writes
  reports/forecast_explorer.html: Day (games and every rostered pitcher,
  sortable), Game (both staffs), Pitcher (each outing's forecast, 10th-90th
  range and actual, chart + table). Test seasons only. Git-ignored.
- **Projected runs allowed** (my choice): a x expected innings x park ERA
  factor + b x expected runs saved, with a and b fit on every outing of the
  3 seasons before (runs ~ innings + runs saved; about a = 0.48, b = -0.92,
  the same for starters and relievers). Runs saved is per batter against an
  average result (an out is worth ~0.25 runs), so 8 scoreless innings is
  about +5.5 runs saved; the fit converts it to the runs-allowed scale.
  (First version subtracted runs saved directly; fixed the same night.)
  Usage-model numbers scaled to the bullpen; a team = sum over its staff.
  Actual = runs charged to its pitchers.
- **ERA equivalent** (asked for; method my choice): the ERA a run value per
  batter "feels like" in a neutral park. Fit per test season on
  pitcher-seasons (20+ IP) of the 3 seasons before: park-neutral ERA ~ run
  value per batter, weighted by innings. About 4.1 - 32.6 x RV/batter,
  same for starters and relievers (R-squared ~.73). Shown everywhere the
  run value forecast is; floored at 0.00 (one great outing "feels like" 0).
- **Rankings tab:** every pitcher-day in one list, rank by any column.

### Forecast fixes (approved Dec 30, ~9:25 pm)
Found from the explorer: relievers' run value forecasts were ~3x too spread
(top reliever days at +0.14 per batter, "0.00 ERA").
- **Approved:** the batters he actually faced (lineup_xwoba) are no longer an
  input. For relievers that's only known afterwards and goes with the result;
  two-thirds of their apparent skill came from it.
- **Approved:** a team's lineup strength to date is pulled toward its last
  season by 400 PA (~10 games) (`forecast_settings$team_shrink`); early-
  season values were wild (sd .05 in March vs .013 later).
- **Approved:** bigger leaves: every leaf must cover ~2,000 batters' worth of
  outings (`forecast_model_settings$leaf_bf`), converted to each target's
  weight units. Was 1 (one outing could make a leaf).
- **Gavin's call:** the main forecast is NEUTRAL to the opponent (home/away
  and park only). A side-by-side version adds the opponent's lineup strength
  before the game (`xgb_full_with_opponent`; `rs_forecast_opp` per day;
  grey "vs opp" columns in the explorer). Reason: the eventual betting model
  will want the player projection separate from the matchup.
- **Not now:** shrinking forecasts afterwards with a line fit on earlier
  seasons (slopes are already 0.8-1.0 after the fixes).
- Test (2025-26): relief day-forecast slope 0.24 -> 0.82 (max 0.152 -> 0.069);
  starters 1.00. Relievers' runs saved per day -0.2% -> +0.2%; starters
  2.5%. Neutral vs with-opponent: nearly identical (2.5% vs 2.4% starters).
- Choice made while building: "neutral" keeps home/away and the park; only
  the opponent's lineup is left out.

### Runs prevented (Gavin's call, Dec 31 morning)
Statcast run value (runs_saved) prices every event the same whatever the
situation (every out ~ -0.24), so it isn't on the runs scale: a 9-inning
shutout is +6.3 run value but ~+4.5 real runs. Across 2026 half-innings,
run value moves only 0.75 per real run.
- **Gavin: the forecast is on real runs prevented.** runs_prevented =
  innings x league runs per 9 (that season) / 9 x park ERA factor - runs
  allowed; rp_per9 = the same per 9 innings. New forecast targets
  `rp_per9` (weighted by innings) and `runs_prevented`; also in the history
  blocks as inputs (rp_per9 by block), the windows, ceilings, grade
  translation, the usage model (expected runs prevented = expected innings x
  rp_per9 / 9) and the explorer.
- Choices made while building: Statcast run value stays as a comparison
  target ("Statcast run value"), not deleted. Runs are all runs (not just
  earned). The ERA equivalent is now (league RA/9 - runs prevented per 9) x
  the league's earned share (3 seasons before); projected runs allowed =
  league RA/9 / 9 x expected innings x park - expected runs prevented. No
  regression conversion needed any more.
- Test (2025-26): starters rp_per9 1.5% (vs opp 1.6%), runs prevented per
  outing 2.1% (2.3%); relievers 0.2%. Misiorowski's 6/12 shutout: 4.69 runs
  prevented (was 6.34 run value).

### Forecast deviations: are moves away from "his usual" real? (Jan 1, 2027)
Gavin's question: if a pitcher is usually a 3.00 ERA type and gets a 3.50
forecast one day, does that carry real information? Checked on the 2019-2026
test-season forecasts (the explorer's outing data), innings-weighted,
starters and relievers separately.
- **Gavin's calls:** "his usual" two ways, side by side, both only from what
  was known that morning: (a) the average of his earlier forecasts this
  season, (b) his last outing's forecast. Honest only (no whole-season
  average). All test seasons.
- **Result (share of a forecast move that showed up in results, 90% range,
  bootstrap by pitcher-season):** starters 72% (60-84%) vs average, 84%
  (73-93%) vs last outing; relievers 53% (41-66%) and 59% (45-72%). A
  3.00-usual starter forecast at 3.50 actually pitched about 0.35 worse.
  Starters' biggest moves (0.50+) showed up at about 2/3 of their size.
  Across pitchers the starter forecast is on scale (slope 1.02); relievers
  0.86.
- Choices made while building: "usual" is within the same season and the
  same role (a starter's relief outings don't mix in); the first outing of
  a season has no usual; slopes are on runs prevented per 9 and turned into
  ERA with that season's earned share; outings with 0 innings are left out
  (they weigh nothing).
- **Not done (would change the model, Gavin's call):** toning down day-to-
  day swings (usual + about 3/4 of the move for starters).

### Explorer round 2 (Jan 1, 2027)
Gavin asked for all four: a pitcher chart over time, better filters, "vs
his usual", and a cleaner look that works on a phone. Only the page template
and the explorer's comments changed; the data files are the same, so the
rebuilt page was made from the existing data.
- **Pitcher chart:** x is the real date (months marked), default stat is
  ERA equiv. Lines: forecast, his usual (dashed), actual season to date.
  Dots: each outing's actual. Hover or tap for the outing.
- **Filters:** Day has role, team, minimum expected innings, only-if-pitched,
  name search. Rankings has role, date range, team, minimum expected
  innings, only days he pitched, name search, and a reset button.
- **vs usual:** a column on Day, Game, Rankings and the Pitcher table (and a
  "Usual" column there). Green = better than usual; the note under the Day
  table gives the 72% / 53% from the check above.
- Choices made while building (for Gavin to approve):
  - "vs usual" is worked out in the page from the outings (same definition
    as the check), so R didn't change.
  - Chart range = forecasts, usual, season-to-date line and the middle 80%
    of the actual results; anything outside is drawn as an arrow at the
    edge, so one 27.00-ERA outing doesn't flatten the chart.
  - The 10th-90th band is left off when a single outing's range is wider
    than the chart (ERA equiv. for one outing is 0 to ~7); it's still in the
    table. It shows for Stuff+, innings, K% and the like.
  - The season-to-date line: for ERA equiv., innings-weighted runs
    prevented per 9 turned into ERA; for other rate stats (Stuff+, K% ...)
    innings-weighted; for counts (innings, runs prevented) a plain average
    per outing.
  - ERA cells are shaded green/red against that season's league level
    (strongest at 1.5 runs away).
  - Sorting: ERA columns and "vs usual" sort low (best) first on the first
    click. Rankings opens sorted by ERA equiv.
  - On phones some columns hide (vs opp, in this park, runs prevented ...);
    tables scroll sideways.
