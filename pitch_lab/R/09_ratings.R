# ============================================================================
# 09  RATING BREAKDOWN: every component of the grade, side by side
# ============================================================================
# One row per pitcher (or pitcher + pitch type) in a run's test seasons.
#
#   rating_breakdown("baseline")
#   rating_breakdown("baseline", by = "pitch_type", min_pitches = 100)
#   rating_breakdown("baseline", by = "pitch_type", compare_to = "all")
#   rating_breakdown("baseline") |> arrange(desc(whiff_plus)) |> View()
#
# For each of the five models there are four columns:
#   x_<component>       expected rate, from the models (on the relevant pitches:
#                       x_whiff = expected whiff rate on his swings, etc.)
#   actual_<component>  what really happened on those pitches
#   <component>_plus    the expected rate on the 100 scale (10 = 1 SD),
#                       higher = better for the pitcher. Exception: swing_plus
#                       is simply "gets more swings", which isn't good or bad alone.
#   <component>_runs    runs per 100 pitches this component saves him, compared
#                       with giving him a league-average version of it. This is
#                       how much each piece contributes to the overall grade.
#
#   count_runs          runs saved (or lost) by the counts he pitched in. Only
#                       nonzero when the grade uses actual counts (baseline does)
#   interaction_runs    the rest: the pieces combining (e.g. whiffs are worth
#                       more when he also gets lots of swings)
#
#   The five component runs + count_runs + interaction_runs = xruns_saved_vs_*
#
# Two overall ratings, side by side:
#   grade_vs_all    compared with EVERY pitch that season. Pitch types differ a
#                   lot (the average slider is worth more than the average
#                   fastball), so slider-heavy pitchers and sliders rank high.
#                   Answers: which pitchers / pitches are most valuable?
#   grade_vs_type   each pitch compared with pitches of the SAME TYPE that season.
#                   By pitch type: 100 = an average slider for sliders, an average
#                   four-seamer for four-seamers ("how good is this slider AS a
#                   slider?"). By pitcher: a mix-adjusted rating, i.e. how good
#                   his pitches are for their types, weighted by how often he
#                   throws them.
#   Each has matching xruns_saved_vs_* (expected) and runs_saved_vs_* (actual)
#   columns, in runs per 100 pitches.
#
# compare_to sets which of the two the component columns (_plus, _runs,
# count_runs, interaction_runs) are measured against, and the sort order:
#   "all" (default by pitcher) or "same_pitch_type" (default by pitch type).
# The component runs add up to the matching xruns_saved_vs_* column.
#
# (old single-rating names, for reference: grade = grade_vs_all by pitcher)
#

# ---- Per-pitch contributions -------------------------------------------------------
# Every scored pitch with what each component saves on it (in runs, centered so
# 0 = league average within `compare_to`'s group): swing_runs,
# called_strike_runs, whiff_runs, in_play_runs, xwoba_runs, count_runs.
# rating_breakdown() averages these; the diagnostics use them pitch by pitch.
# Statcast pitch types -> FanGraphs' groups (FanGraphs folds sweepers and slurves
# into sliders, and slow curves into curveballs). Types FanGraphs doesn't grade
# (eephus, knuckleball, ...) become NA.
fangraphs_pitch_type <- function(pitch_type) {
  pitch_type <- as.character(pitch_type)
  case_when(
    pitch_type == "FF"                  ~ "FA",
    pitch_type %in% c("SL", "ST", "SV") ~ "SL",
    pitch_type %in% c("CU", "CS")       ~ "CU",
    pitch_type %in% c("SI", "FC", "KC", "CH", "FS", "FO") ~ pitch_type,
    .default = NA_character_
  )
}

# pitch_types = "fangraphs" regroups pitch types the way FanGraphs does before
# anything is computed, so "same pitch type" means the same FanGraphs group.
pitch_contributions <- function(run, compare_to = "all", pitch_types = "statcast") {
  if (!compare_to %in% c("all", "same_pitch_type")) stop('compare_to must be "all" or "same_pitch_type"')
  if (!run$config$pipeline %in% c("chain", "chain_rv")) {
    stop("A breakdown needs a chain pipeline (this run predicts run value directly).")
  }
  chain <- pipelines[[run$config$pipeline]]
  # The group that defines "average"
  reference <- if (compare_to == "same_pitch_type") c("game_year", "pitch_type") else "game_year"

  slope   <- run$run_values$xwoba_slope
  pitches <- run$predictions |>
    filter(!is.na(xrv)) |>
    attach_run_values(run$run_values, run$info$grade_uses_counts) |>
    mutate(is_take = swing == 0 & description %in% c("called_strike", "ball", "blocked_ball"))
  if (pitch_types == "fangraphs") {
    pitches <- pitches |>
      mutate(pitch_type = fangraphs_pitch_type(pitch_type)) |>
      filter(!is.na(pitch_type))
  }

  # How much each component saves: recompute xRV with that one component
  # replaced by the league average, and compare with the real xRV
  for (component in chain) {
    column <- paste0("pred_", component)
    with_average <- pitches |>
      mutate("{column}" := mean(.data[[column]]), .by = all_of(reference))
    # the contact step is called xwoba_runs either way ("contact quality")
    name <- if (component == "contact_rv") "xwoba" else component
    pitches[[paste0(name, "_runs")]] <- xrv_value(with_average, slope) - pitches$xrv
  }

  # What's left when ALL five are average is the effect of the counts he
  # pitched in (only when the grade uses actual counts; otherwise ~0)
  all_average <- pitches |>
    mutate(across(paste0("pred_", chain), mean), .by = all_of(reference))
  pitches$count_runs <- -xrv_value(all_average, slope)

  # Center every contribution on the league average, so 0 = average in each
  # column (like xruns_saved). Without this, each column carries a constant
  # offset: the xRV formula multiplies probabilities that move with the count,
  # so "everything average" doesn't land exactly on the average xRV.
  pitches |>
    mutate(across(ends_with("_runs"), function(v) v - mean(v)), .by = all_of(reference))
}

# x can be an experiment name, a run ID, or a run already loaded with load_run()
# (saves re-reading a big prediction file when you need several breakdowns).
rating_breakdown <- function(x, mode = "quick", by = "pitcher", min_pitches = 300,
                             compare_to = if (by == "pitch_type") "same_pitch_type" else "all",
                             pitch_types = "statcast") {
  if (!by %in% c("pitcher", "pitch_type")) stop('by must be "pitcher" or "pitch_type"')
  if (!compare_to %in% c("all", "same_pitch_type")) stop('compare_to must be "all" or "same_pitch_type"')

  reference <- if (compare_to == "same_pitch_type") c("game_year", "pitch_type") else "game_year"
  run       <- if (is.list(x)) x else load_run(resolve_run(x, mode))
  pitches   <- pitch_contributions(run, compare_to, pitch_types)

  groups <- c("game_year", "pitcher", "player_name", if (by == "pitch_type") "pitch_type")

  # 100 = average, 10 points = 1 SD, within each season
  plus <- function(v, higher_is_better = TRUE) {
    direction <- if (higher_is_better) 1 else -1
    round(100 + 10 * direction * (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE))
  }

  # chain_rv has no xwOBA prediction: leave its expected-xwOBA rate blank
  if (!"pred_xwoba" %in% names(pitches)) pitches$pred_xwoba <- NA_real_

  pitches |>
    # Each pitch against the average pitch, and against the average of its type
    mutate(xrv_vs_all    = xrv - mean(xrv),
           actual_vs_all = delta_run_exp - mean(delta_run_exp, na.rm = TRUE),
           .by = game_year) |>
    mutate(xrv_vs_type    = xrv - mean(xrv),
           actual_vs_type = delta_run_exp - mean(delta_run_exp, na.rm = TRUE),
           .by = c(game_year, pitch_type)) |>
    summarise(
      pitches              = n(),
      xruns_saved_vs_all   = -100 * mean(xrv_vs_all),
      xruns_saved_vs_type  = -100 * mean(xrv_vs_type),
      runs_saved_vs_all    = -100 * mean(actual_vs_all, na.rm = TRUE),
      runs_saved_vs_type   = -100 * mean(actual_vs_type, na.rm = TRUE),

      x_swing              = mean(pred_swing),
      actual_swing         = mean(swing),
      x_called_strike      = mean(pred_called_strike[is_take]),
      actual_called_strike = mean(called_strike[is_take]),
      x_whiff              = mean(pred_whiff[swing == 1]),
      actual_whiff         = mean(whiff[swing == 1]),
      x_in_play            = mean(pred_in_play[contact == 1]),
      actual_in_play       = mean(in_play[contact == 1]),
      x_xwoba              = mean(pred_xwoba[in_play == 1 & !is.na(xwoba)]),
      actual_xwoba         = mean(xwoba[in_play == 1 & !is.na(xwoba)]),

      across(ends_with("_runs"), function(v) 100 * mean(v)),
      .by = all_of(groups)
    ) |>
    filter(pitches >= min_pitches) |>
    mutate(interaction_runs = (if (compare_to == "all") xruns_saved_vs_all else xruns_saved_vs_type) -
             (swing_runs + called_strike_runs + whiff_runs + in_play_runs +
              xwoba_runs + count_runs)) |>
    # The two overall grades, each on its own scale
    mutate(grade_vs_all  = plus(xruns_saved_vs_all),  .by = game_year) |>
    mutate(grade_vs_type = plus(xruns_saved_vs_type),
           .by = all_of(intersect(c("game_year", "pitch_type"), groups))) |>
    mutate(
      swing_plus         = plus(x_swing),
      called_strike_plus = plus(x_called_strike),
      whiff_plus         = plus(x_whiff),
      in_play_plus       = plus(x_in_play, higher_is_better = FALSE),  # fewer balls in play
      xwoba_plus         = plus(x_xwoba,   higher_is_better = FALSE),  # weaker contact
      .by = all_of(intersect(reference, groups))
    ) |>
    mutate(across(c(starts_with("xruns_saved"), starts_with("runs_saved"), ends_with("_runs")),
                  function(v) round(v, 2)),
           across(starts_with(c("x_", "actual_")), function(v) round(v, 3))) |>
    select(all_of(groups), pitches, grade_vs_all, grade_vs_type,
           xruns_saved_vs_all, xruns_saved_vs_type, runs_saved_vs_all, runs_saved_vs_type,
           count_runs, interaction_runs,
           starts_with("swing"), x_swing, actual_swing,
           starts_with("called_strike"), x_called_strike, actual_called_strike,
           starts_with("whiff"), x_whiff, actual_whiff,
           starts_with("in_play"), x_in_play, actual_in_play,
           starts_with("xwoba"), x_xwoba, actual_xwoba) |>
    arrange(game_year, desc(if (compare_to == "all") grade_vs_all else grade_vs_type))
}


# ---- One pitcher, every version of a model (the "Tyler Rogers check") -------------
# A pitcher nobody else throws like (Tyler Rogers' submarine delivery) is where a
# leak shows up most: a model that saw him can learn HIS results, an honest one
# can only compare him with pitchers who throw like him. This puts his grade from
# each version side by side, season by season, with what actually happened and,
# if the FanGraphs file is there, Stuff+ / Pitching+ / PitchingBot.
#
#   pitcher_check("Tyler Rogers")
#   pitcher_check("Tyler Rogers", location = TRUE)     # the full-model versions
#
# Grades are vs all pitches (100 = average pitch that season, 10 = one SD),
# among pitchers with at least min_pitches that season. Runs from the full-mode
# run if it's finished, otherwise quick.

pitcher_check <- function(name, location = FALSE, min_pitches = 300,
                          versions = NULL,
                          fangraphs_file = file.path(lab$extra_folder, "fangraphs_data.csv")) {
  if (is.null(versions)) {
    versions <- if (location) {
      c(honest = "all_seasons_20_folds_v2", leaky = "leaky_chain_season_folds_v2",
        in_sample = "all_seasons_in_sample_v2")
    } else {
      c(honest = "all_seasons_20_folds_blind_v2", leaky = "leaky_blind_season_folds_v2",
        in_sample = "all_seasons_in_sample_blind_v2")
    }
  }
  pick <- function(experiment_name) {
    for (mode in c("full", "quick")) {
      id <- run_id_for(experiment_name, mode)
      if (run_is_complete(id)) return(id)
    }
    NA_character_
  }
  ids <- map_chr(versions, pick)
  if (all(is.na(ids))) stop("None of these has been run yet: ", paste(versions, collapse = ", "), call. = FALSE)
  if (any(is.na(ids))) message("Not run yet (left out): ", paste(versions[is.na(ids)], collapse = ", "))
  ids <- ids[!is.na(ids)]

  out <- NULL
  for (v in names(ids)) {
    r <- player_ratings(ids[[v]], min_pitches = min_pitches)
    who <- r |> filter(str_detect(str_to_lower(player_name), fixed(str_to_lower(name))) |
                         str_detect(str_to_lower(player_name),
                                    fixed(str_to_lower(paste(rev(str_split_1(name, " ")), collapse = ", ")))))
    if (n_distinct(who$pitcher) > 1) {
      stop("'", name, "' matches more than one pitcher: ",
           paste(unique(who$player_name), collapse = "; "), ". Be more specific.", call. = FALSE)
    }
    if (nrow(who) == 0) next
    piece <- who |> transmute(game_year, pitcher, player_name, pitches, runs_saved = runs_saved_vs_all,
                              "{v}" := grade_vs_all)
    out <- if (is.null(out)) piece else full_join(out, select(piece, game_year, pitcher, all_of(v)),
                                                  by = c("game_year", "pitcher"))
  }
  if (is.null(out)) stop("No pitcher matching '", name, "' with ", min_pitches, "+ pitches.", call. = FALSE)

  if (file.exists(fangraphs_file)) {
    fg <- read_csv(fangraphs_file, show_col_types = FALSE, name_repair = "unique_quiet")
    first_named <- function(df, nm) {
      hit <- names(df)[names(df) == nm | startsWith(names(df), paste0(nm, "..."))]
      if (length(hit) == 0) NA else df[[hit[1]]]
    }
    fg <- tibble(pitcher = fg$MLBAMID, game_year = first_named(fg, "Season"),
                 era_minus = first_named(fg, "ERA-"),
                 stuff_plus = first_named(fg, "Stuff+"), pitching_plus = first_named(fg, "Pitching+"),
                 bot_stf = first_named(fg, "botStf"), bot_ovr = first_named(fg, "botOvr")) |>
      distinct(pitcher, game_year, .keep_all = TRUE)
    out <- left_join(out, fg, by = c("pitcher", "game_year"))
  }
  out |> arrange(game_year)
}
