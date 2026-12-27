# ============================================================================
# 11  PITCHER LEADERBOARD: every pitcher-season, every grade, one sortable page
# ============================================================================
#   build_pitcher_leaderboard()     writes reports/pitcher_leaderboard.html
#
# One row per pitcher-season (2020-2026), with:
#   - our two honest grades: the no-location model (vs. Stuff+) and the full
#     model (vs. Pitching+), each also mix-adjusted
#   - the pieces of each grade (swing, called strike, whiff, in play, contact)
#   - FanGraphs Stuff+, Location+, Pitching+ and PitchingBot botStf/botCmd/botOvr
#   - results: IP, ERA-, FIP-, xFIP-, K%, BB%
# "Split by: pitch" on the page shows one row per pitcher-season-pitch instead:
# our grades for that pitch (vs. the same pitch type), its usage, and FanGraphs'
# Stuff+/Location+/Pitching+ and PitchingBot grades for the same pitch.
# Uses the full-mode runs when they exist, otherwise the quick ones.
# Reading two full runs' predictions takes a few minutes and a few GB of memory.

build_pitcher_leaderboard <- function(no_location = "all_seasons_20_folds_blind",
                                      full        = "all_seasons_20_folds",
                                      min_pitches = 200,
                                      min_pitches_by_pitch = 50,
                                      fangraphs_file = file.path(lab$extra_folder, "fangraphs_data.csv"),
                                      open = TRUE) {
  # The full-mode run if it's finished, otherwise the quick one
  pick_run <- function(name) {
    for (mode in c("full", "quick")) {
      run_id <- run_id_for(name, mode)
      if (run_is_complete(run_id)) return(run_id)
    }
    stop("'", name, "' hasn't been run yet.", call. = FALSE)
  }

  # The columns we keep from a breakdown, prefixed (nl_ or full_)
  keep <- function(breakdown, prefix, grade, mix, runs, actual) {
    breakdown |>
      transmute(game_year, pitcher, player_name, across(any_of("pitch_type")), pitches,
                grade = {{ grade }}, grade_mix = {{ mix }},
                swing = swing_plus, called_strike = called_strike_plus,
                whiff = whiff_plus, in_play = in_play_plus, contact = xwoba_plus,
                runs = {{ runs }}, act_runs = {{ actual }}) |>
      rename_with(function(col) paste0(prefix, col), -c(game_year, pitcher, player_name, any_of("pitch_type")))
  }

  # One model, read once: its whole-pitcher grades and its grades by pitch type.
  # By pitch, pitch types are grouped the way FanGraphs groups them (sweepers
  # count as sliders, ...) and every grade compares the pitch with pitches of
  # the same type: 100 = an average slider for sliders.
  grades_of <- function(run_id, prefix) {
    message("Reading ", run_id, " ...")
    run <- load_run(run_id)
    by_pitcher <- rating_breakdown(run, min_pitches = min_pitches) |>
      keep(prefix, grade_vs_all, grade_vs_type, xruns_saved_vs_all, runs_saved_vs_all)
    by_pitch <- rating_breakdown(run, by = "pitch_type", pitch_types = "fangraphs",
                                 min_pitches = min_pitches_by_pitch) |>
      keep(prefix, grade_vs_type, grade_vs_all, xruns_saved_vs_type, runs_saved_vs_type)
    # How often he threw each pitch, by Statcast's labels (grouped like
    # FanGraphs), including pitches thrown too rarely to grade. Shows when a
    # FanGraphs-only row is a tiny sample or a pitch Statcast labels differently.
    counts <- run$predictions |>
      filter(!is.na(xrv)) |>
      mutate(total = n(), .by = c(game_year, pitcher)) |>
      mutate(pitch_type = fangraphs_pitch_type(pitch_type)) |>
      filter(!is.na(pitch_type)) |>
      summarise(statcast_pitches = n(), usage = round(100 * n() / first(total), 1),
                .by = c(game_year, pitcher, pitch_type))
    rm(run); gc(verbose = FALSE)
    list(pitcher = by_pitcher, pitch = by_pitch, counts = counts)
  }

  runs <- c(no_location = pick_run(no_location), full = pick_run(full))
  nl   <- grades_of(runs[["no_location"]], "nl_")
  fl   <- grades_of(runs[["full"]], "full_")
  ours <- full_join(nl$pitcher, fl$pitcher |> select(-player_name, -full_act_runs),
                    by = c("game_year", "pitcher")) |>
    rename(act_runs = nl_act_runs)
  ours_pitch <- full_join(nl$pitch,
                          fl$pitch |> select(-player_name, -full_act_runs),
                          by = c("game_year", "pitcher", "pitch_type")) |>
    rename(act_runs = nl_act_runs)

  # FanGraphs export, as downloaded (it repeats some column names)
  raw <- read_csv(fangraphs_file, show_col_types = FALSE, name_repair = "unique_quiet")
  first_named <- function(name) {
    hit <- names(raw)[names(raw) == name | startsWith(names(raw), paste0(name, "..."))][1]
    if (is.na(hit)) rep(NA, nrow(raw)) else raw[[hit]]
  }
  innings <- function(ip) floor(ip) + round((ip %% 1) * 10) / 3   # 180.1 = 180 1/3
  fangraphs <- tibble(
    pitcher = first_named("MLBAMID"), game_year = first_named("Season"),
    name = first_named("Name"), team = first_named("Team"), ip = innings(first_named("IP")),
    era_minus = first_named("ERA-"), fip_minus = first_named("FIP-"), xfip_minus = first_named("xFIP-"),
    k_pct = 100 * first_named("K%"), bb_pct = 100 * first_named("BB%"),
    stuff_plus = first_named("Stuff+"), location_plus = first_named("Location+"),
    pitching_plus = first_named("Pitching+"),
    bot_stf = first_named("botStf"), bot_cmd = first_named("botCmd"), bot_ovr = first_named("botOvr")
  ) |>
    filter(!is.na(pitcher)) |>
    distinct(pitcher, game_year, .keep_all = TRUE)

  # FanGraphs' grades for each pitch: columns like "Stf+ SL" and "botStf SL"
  pitch_grade_names <- c("Stf+" = "stuff_plus", "Loc+" = "location_plus", "Pit+" = "pitching_plus",
                         "botStf" = "bot_stf", "botCmd" = "bot_cmd", "botOvr" = "bot_ovr")
  pitch_pattern <- "^(Stf\\+|Loc\\+|Pit\\+|botStf|botCmd|botOvr) (CH|CU|FA|SI|SL|KC|FC|FS|FO)$"
  fangraphs_pitch <- raw |>
    mutate(pitcher = first_named("MLBAMID"), game_year = first_named("Season")) |>
    select(pitcher, game_year, matches(pitch_pattern)) |>
    mutate(across(-c(pitcher, game_year), as.numeric)) |>
    pivot_longer(-c(pitcher, game_year), names_to = c("grade", "pitch_type"),
                 names_sep = " ", values_to = "value") |>
    filter(!is.na(value), !is.na(pitcher)) |>
    mutate(grade = pitch_grade_names[grade]) |>
    distinct(pitcher, game_year, pitch_type, grade, .keep_all = TRUE) |>
    pivot_wider(names_from = grade, values_from = value)

  # Statcast names are "Last, First"
  flip_name <- function(x) if_else(str_detect(x, ", "), str_replace(x, "^(.*), (.*)$", "\\2 \\1"), x)
  tidy <- function(df) {
    df |>
      filter(game_year %in% 2020:2026) |>
      mutate(name = coalesce(name, flip_name(player_name))) |>
      select(-player_name) |>
      mutate(across(any_of(c("ip", "era_minus", "fip_minus", "xfip_minus", "stuff_plus", "location_plus",
                             "pitching_plus", "bot_stf", "bot_cmd", "bot_ovr")), function(v) round(v)),
             across(any_of(c("k_pct", "bb_pct")), function(v) round(v, 1)),
             across(ends_with("runs"), function(v) round(v, 2))) |>
      arrange(desc(game_year), desc(nl_grade))
  }

  rows <- full_join(ours, fangraphs, by = c("game_year", "pitcher")) |> tidy()

  # By pitch: our grades and FanGraphs' for the same pitch, plus who the
  # pitcher is (name, team, and his innings, so the Min IP filter still works)
  pitch_rows <- full_join(ours_pitch, fangraphs_pitch, by = c("game_year", "pitcher", "pitch_type")) |>
    left_join(fangraphs |> select(pitcher, game_year, name, team, ip), by = c("game_year", "pitcher")) |>
    left_join(nl$counts, by = c("game_year", "pitcher", "pitch_type")) |>
    mutate(statcast_pitches = coalesce(statcast_pitches, 0L), usage = coalesce(usage, 0)) |>
    mutate(player_name = coalesce(player_name, rows$name[match(paste(game_year, pitcher),
                                                              paste(rows$game_year, rows$pitcher))])) |>
    tidy()

  page <- paste(readLines(file.path("R", "templates", "pitcher_leaderboard.html"), warn = FALSE),
                collapse = "\n")
  info <- list(built = format(Sys.time(), "%B %d, %Y"), runs = unname(runs),
               min_pitches = min_pitches, min_pitches_by_pitch = min_pitches_by_pitch)
  fill_in <- function(page, marker, value) {
    parts <- strsplit(page, marker, fixed = TRUE)[[1]]
    paste0(parts[1], value, parts[2])
  }
  page <- fill_in(page, "/*DATA*/null", jsonlite::toJSON(rows, dataframe = "rows", na = "null"))
  # by column (smaller file); the page turns it back into rows
  page <- fill_in(page, "/*PITCHES*/null", jsonlite::toJSON(pitch_rows, dataframe = "columns", na = "null"))
  page <- fill_in(page, "/*INFO*/null", jsonlite::toJSON(info, auto_unbox = TRUE))

  output <- file.path(lab$reports_folder, "pitcher_leaderboard.html")
  writeLines(page, output)
  message("Written: ", output, " (", nrow(rows), " pitcher-seasons, ", nrow(pitch_rows), " pitches)")
  if (open) browseURL(output)
  invisible(output)
}
