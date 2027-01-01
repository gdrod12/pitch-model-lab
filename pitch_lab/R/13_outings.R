# ============================================================================
# 13  OUTINGS: one row per pitcher per game, for the next-outing forecasts
# ============================================================================
# Chapter 7 (forecasting) starts here. Build it step by step, looking at each
# piece before the next:
#
#   1. build_park_factors()     each ballpark's effect, from the 3 seasons before
#   2. build_lineup_strength()  every batter's xwOBA to date, and each team's
#   3. build_outings()          the table: one row per pitcher per game
#   4. check_outings()          a pitcher's season row by row, totals, park
#                               ranking, and what's missing
#      pitcher_outings("Gerrit Cole", 2023)   any pitcher's rows, to View()
#
# Everything is saved in extra_data/forecast/. Each row describes the outing
# itself (what happened, plus context known that day); the forecast step
# turns a pitcher's EARLIER outings into inputs, so no outing feeds its own
# forecast.
#
# Needs: the downloads in ../data_download (download_extra.R), the season
# files in data/, and GavinStuffGrades (for the honest outing grades).
#
# Still to add: Steamer projections for the lineup he faced, once available.

forecast_settings <- list(
  extra_root    = "../data_download",
  folder        = file.path("extra_data", "forecast"),
  seasons       = 2015:2026,
  park_years    = 3,      # park factors use the 3 seasons before
  park_shrink   = 2000,   # home plate appearances of pull toward "no effect"
  batter_shrink = 200,    # plate appearances of pull toward a batter's last season
  team_shrink   = 400     # ... and toward a team's last season (~10 games)
)

forecast_file <- function(name) {
  dir.create(forecast_settings$folder, recursive = TRUE, showWarnings = FALSE)
  file.path(forecast_settings$folder, name)
}


# ---- Reading the downloads (cached per season, so each is read once) ----------------

read_extra_season <- function(year) {
  files <- list.files(file.path(forecast_settings$extra_root, "statcast_extra", year),
                      pattern = "^[0-9-]+\\.rds$", full.names = TRUE)
  if (length(files) == 0) stop("No Statcast extras for ", year, ". Run download_extra.R first.", call. = FALSE)
  bind_rows(map(files, readRDS)) |>
    distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE)
}

read_schedule <- function(years) {
  files <- file.path(forecast_settings$extra_root, "mlb", "schedule", paste0(years, ".rds"))
  if (any(!file.exists(files))) stop("Missing ballparks for ", paste(years[!file.exists(files)], collapse = ", "),
                                     ". Run download_venues().", call. = FALSE)
  bind_rows(map(files, readRDS)) |> select(game_pk, park = venue_id, park_name = venue)
}

read_game_logs <- function(year) {
  files <- list.files(file.path(forecast_settings$extra_root, "mlb", "game_logs", year),
                      pattern = "\\.rds$", full.names = TRUE)
  bind_rows(map(files, readRDS)) |> filter(!is.na(game_pk)) |> distinct(pitcher, game_pk, .keep_all = TRUE)
}

# Every plate appearance of a season, small: who, where, and wOBA / xwOBA.
# xwOBA is Statcast's expected value on balls in play; strikeouts, walks and
# hit batters count as what they are.
plate_appearances <- function(year) {
  cache <- forecast_file(paste0("pa_", year, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))
  message("  reading plate appearances ", year, " ...")
  pa <- read_extra_season(year) |>
    filter(!is.na(woba_denom), woba_denom == 1) |>
    left_join(read_schedule(year), by = "game_pk") |>
    transmute(
      season = game_year, game_pk, game_date, pitcher, batter, park, park_name, home_team,
      batting_team  = if_else(inning_topbot == "Bot", home_team, away_team),
      pitching_team = if_else(inning_topbot == "Bot", away_team, home_team),
      batting_home  = inning_topbot == "Bot",
      events, bb_type, woba = woba_value,
      xwoba = coalesce(estimated_woba_using_speedangle, woba_value)
    )
  saveRDS(pa, cache)
  pa
}

# Each game's final score (for runs-per-game park factors)
game_finals <- function(year) {
  cache <- forecast_file(paste0("finals_", year, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))
  finals <- read_extra_season(year) |>
    mutate(home_after = if_else(inning_topbot == "Bot", post_bat_score, fld_score),
           away_after = if_else(inning_topbot == "Top", post_bat_score, fld_score)) |>
    summarise(runs = max(home_after, na.rm = TRUE) + max(away_after, na.rm = TRUE),
              .by = c(game_year, game_pk, home_team, away_team)) |>
    left_join(read_schedule(year), by = "game_pk") |>
    rename(season = game_year)
  saveRDS(finals, cache)
  finals
}


# ---- Step 1: park factors ------------------------------------------------------------
# For each ballpark and season: the HOME team's own hitters at home vs. on the
# road, over the 3 seasons before (never the current or later seasons). Same
# hitters on both sides; opposing defenses vary on the road, so defense
# mostly washes out.
#
#   pf_gap   how much bigger (wOBA - xwOBA) is at home than on the road:
#            xwOBA strips out contact quality, so this is what the park itself
#            adds or takes away (Gavin's main version)
#   pf_woba  home wOBA minus road wOBA: the whole park effect
#   pf_runs  runs per game (both teams) at home vs. on the road, as a ratio
#            (kept for reference)
#   pf_era   the gap factor turned into runs, as a multiplier on league ERA:
#            1 + (pf_gap / wOBA scale) / league runs per PA, from the same
#            window. This is what puts ERA on a park-neutral footing (ERA-).
#            wOBA scale = league OBP / league wOBA.
#
# The first seasons have fewer (or no) earlier seasons to learn from: 2015's
# parks are all neutral, 2016 uses 2015 only, 2017 uses 2015-2016.
#
# Each is pulled toward "no effect" by sample size, so a new park or a
# neutral-site game with little history lands near zero.

build_park_factors <- function(seasons = forecast_settings$seasons) {
  years <- forecast_settings$park_years
  shrink <- forecast_settings$park_shrink
  all_years <- seq(min(seasons) - years, max(seasons))
  all_years <- all_years[dir.exists(file.path(forecast_settings$extra_root, "statcast_extra", all_years))]
  pa <- bind_rows(map(all_years, plate_appearances))
  finals <- bind_rows(map(all_years, game_finals))

  # Whose home park each ballpark was, each season
  park_home <- pa |>
    filter(batting_home) |>
    count(season, park, park_name, home_team) |>
    slice_max(n, n = 1, by = c(season, park), with_ties = FALSE) |>
    select(season, park, park_name, home_team)

  pf <- map(seasons, function(s) {
    window <- seq(s - years, s - 1)
    w_pa <- filter(pa, season %in% window)
    w_finals <- filter(finals, season %in% window)
    road <- w_pa |> filter(!batting_home) |>
      summarise(road_gap = mean(woba - xwoba), road_woba = mean(woba), .by = batting_team)
    road_runs <- w_finals |> summarise(road_rpg = mean(runs), road_games = n(), .by = away_team)
    home <- w_pa |> filter(batting_home) |>
      summarise(home_pa = n(), home_gap = mean(woba - xwoba), home_woba = mean(woba),
                .by = c(park, batting_team))
    home_runs <- w_finals |> summarise(home_rpg = mean(runs), home_games = n(), .by = c(park, home_team))
    # League wOBA scale and runs per PA in the window, to turn wOBA points into runs
    on_base <- c("single", "double", "triple", "home_run", "walk", "intent_walk", "hit_by_pitch")
    woba_scale <- if (nrow(w_pa) > 0) mean(w_pa$events %in% on_base) / mean(w_pa$woba) else NA_real_
    runs_per_pa <- if (nrow(w_pa) > 0) sum(w_finals$runs) / nrow(w_pa) else NA_real_

    park_home |>
      filter(season == s) |>
      left_join(home, by = c("park", "home_team" = "batting_team")) |>
      left_join(road, by = c("home_team" = "batting_team")) |>
      left_join(home_runs, by = c("park", "home_team")) |>
      left_join(road_runs, by = c("home_team" = "away_team")) |>
      mutate(
        home_pa = coalesce(home_pa, 0L), home_games = coalesce(home_games, 0L),
        pull = home_pa / (home_pa + shrink),
        pf_gap  = coalesce(pull * (home_gap - road_gap), 0),
        pf_woba = coalesce(pull * (home_woba - road_woba), 0),
        pf_runs = coalesce(1 + home_games / (home_games + 81) * (home_rpg / road_rpg - 1), 1),
        pf_era  = coalesce(1 + (pf_gap / woba_scale) / runs_per_pa, 1)
      ) |>
      select(season, park, park_name, home_team, home_pa, home_games, pf_gap, pf_woba, pf_runs, pf_era)
  }) |> bind_rows()

  saveRDS(pf, forecast_file("park_factors.rds"))
  message("Saved park factors: ", nrow(pf), " park-seasons")
  invisible(pf)
}


# ---- Step 2: lineup strength -------------------------------------------------------------
# Each batter's xwOBA through the day before each game, pulled toward his
# previous season (league average for rookies) by batter_shrink PAs, so April
# numbers aren't wild. And each team's xwOBA to date, for opponent offense.

build_lineup_strength <- function(seasons = forecast_settings$seasons) {
  shrink <- forecast_settings$batter_shrink
  years <- seq(min(seasons) - 1, max(seasons))
  years <- years[dir.exists(file.path(forecast_settings$extra_root, "statcast_extra", years))]
  pa <- bind_rows(map(years, plate_appearances))
  league <- pa |> summarise(lg = mean(xwoba), .by = season)
  last_season <- pa |>
    summarise(prev_xwoba = mean(xwoba), prev_pa = n(), .by = c(batter, season)) |>
    mutate(season = season + 1L)

  batters <- pa |>
    summarise(x = sum(xwoba), n = n(), .by = c(batter, season, game_date)) |>
    arrange(batter, game_date) |>
    mutate(x_before = cumsum(x) - x, n_before = cumsum(n) - n, .by = c(batter, season)) |>
    left_join(league, by = "season") |>
    left_join(last_season, by = c("batter", "season")) |>
    mutate(prior = if_else(is.na(prev_xwoba), lg, (prev_xwoba * prev_pa + lg * shrink) / (prev_pa + shrink)),
           xwoba_to_date = (x_before + prior * shrink) / (n_before + shrink)) |>
    filter(season %in% seasons) |>
    select(batter, season, game_date, xwoba_to_date, pa_before = n_before)

  # A team's lineup strength to date, pulled toward its last season (or the
  # league, for a team with no last season) so the first weeks aren't wild
  team_shrink <- forecast_settings$team_shrink
  team_last <- pa |>
    summarise(prev_team = mean(xwoba), .by = c(batting_team, season)) |>
    mutate(season = season + 1L)
  teams <- pa |>
    summarise(x = sum(xwoba), n = n(), .by = c(batting_team, season, game_date)) |>
    arrange(batting_team, game_date) |>
    left_join(league, by = "season") |>
    left_join(team_last, by = c("batting_team", "season")) |>
    mutate(prior = coalesce(prev_team, lg),
           n_before = cumsum(n) - n,
           team_xwoba_to_date = (cumsum(x) - x + prior * team_shrink) / (n_before + team_shrink),
           .by = c(batting_team, season)) |>
    filter(season %in% seasons) |>
    select(team = batting_team, season, game_date, team_xwoba_to_date)

  saveRDS(batters, forecast_file("batter_xwoba.rds"))
  saveRDS(teams, forecast_file("team_xwoba.rds"))
  message("Saved lineup strength: ", format(nrow(batters), big.mark = ","), " batter-days, ",
          format(nrow(teams), big.mark = ","), " team-days")
  invisible(list(batters = batters, teams = teams))
}


# ---- Step 3: the outing table ---------------------------------------------------------

# Was he placed on the injured list since his previous outing?
il_placements <- function(years) {
  files <- file.path(forecast_settings$extra_root, "mlb", "transactions", paste0(years, ".rds"))
  tx <- bind_rows(map(files[file.exists(files)], readRDS))
  tx |>
    filter(injured_list %in% TRUE,
           str_detect(str_to_lower(description), "placed .* on the .*(injured|disabled) list")) |>
    transmute(pitcher = player, placed = coalesce(effective_date, date))
}

outings_one_season <- function(year, pf, batters, teams) {
  message(year, " ...")
  pa <- plate_appearances(year) |>
    left_join(batters, by = c("batter", "season", "game_date"))

  # What happened, from Statcast plate appearances
  pa_results <- pa |>
    summarise(
      team = first(pitching_team), opponent = first(batting_team),
      park = first(park), park_name = first(park_name), is_home_statcast = first(!batting_home),
      statcast_pa = n(), woba_allowed = mean(woba), xwoba_allowed = mean(xwoba),
      lineup_xwoba = mean(xwoba_to_date, na.rm = TRUE),
      bip = sum(events %in% c("single", "double", "triple", "field_out", "force_out",
                              "grounded_into_double_play", "double_play", "fielders_choice",
                              "fielders_choice_out", "field_error", "sac_fly", "triple_play")),
      hits_bip = sum(events %in% c("single", "double", "triple")),
      fly_balls = sum(bb_type %in% "fly_ball"),
      .by = c(pitcher, game_pk))

  # Run value and age, from every pitch
  pitches <- read_extra_season(year)
  run_value <- pitches |>
    summarise(runs_saved = -sum(delta_run_exp, na.rm = TRUE), age = first(age_pit),
              .by = c(pitcher, game_pk))

  # Main fastball velo: his most-thrown fastball that outing
  shape <- readRDS(file.path(lab$data_folder, paste0("statcast_", year, ".rds")))
  names_by_id <- shape |> distinct(pitcher, player_name) |> distinct(pitcher, .keep_all = TRUE)
  fastball <- shape |>
    filter(pitch_group == "fastball") |>
    count(pitcher, game_pk, pitch_type, name = "n_type") |>
    slice_max(n_type, n = 1, by = c(pitcher, game_pk), with_ties = FALSE) |>
    select(pitcher, game_pk, fb_type = pitch_type) |>
    left_join(shape |> select(pitcher, game_pk, pitch_type, release_speed),
              by = c("pitcher", "game_pk", "fb_type" = "pitch_type")) |>
    summarise(fb_velo = mean(release_speed, na.rm = TRUE), .by = c(pitcher, game_pk, fb_type))
  rm(shape, pitches); gc(verbose = FALSE)

  # Honest grades for the outing (GavinStuffGrades), on the usual 100 scale
  graded <- GavinStuffGrades::grades(by = "pitcher", period = "game", seasons = year, fangraphs = FALSE) |>
    transmute(pitcher, game_pk = as.integer(str_extract(period, "[0-9]+$")),
              stuff_grade, pitching_grade, stuff_runs, pitching_runs, stuff_x_whiff,
              graded_pitches = pitches)
  ns <- asNamespace("GavinStuffGrades")
  rm(list = ls(envir = ns$pitch_cache), envir = ns$pitch_cache)

  read_game_logs(year) |>
    rename(season = game_year, team_name = team, opponent_name = opponent) |>
    left_join(names_by_id, by = "pitcher") |>
    left_join(pa_results, by = c("pitcher", "game_pk")) |>
    left_join(run_value, by = c("pitcher", "game_pk")) |>
    left_join(fastball, by = c("pitcher", "game_pk")) |>
    left_join(graded, by = c("pitcher", "game_pk")) |>
    left_join(pf |> select(season, park, pf_gap, pf_woba, pf_runs, pf_era), by = c("season", "park")) |>
    left_join(teams, by = c("opponent" = "team", "season", "game_date")) |>
    rename(opp_xwoba_to_date = team_xwoba_to_date)
}

build_outings <- function(seasons = forecast_settings$seasons) {
  pf <- readRDS(forecast_file("park_factors.rds"))
  batters <- readRDS(forecast_file("batter_xwoba.rds"))
  teams <- readRDS(forecast_file("team_xwoba.rds"))
  il <- il_placements(seq(min(seasons) - 1, max(seasons)))

  rows <- bind_rows(map(seasons, outings_one_season, pf = pf, batters = batters, teams = teams))

  league <- rows |>
    summarise(lg_era = 9 * sum(earned_runs, na.rm = TRUE) / sum(outs / 3, na.rm = TRUE),
              lg_ra9 = 9 * sum(runs, na.rm = TRUE) / sum(outs / 3, na.rm = TRUE), .by = season)

  outings <- rows |>
    left_join(league, by = "season") |>
    mutate(
      name = GavinStuffGrades:::display_name(player_name),
      role = if_else(games_started == 1, "start", "relief"),
      pf_gap = coalesce(pf_gap, 0), pf_woba = coalesce(pf_woba, 0), pf_runs = coalesce(pf_runs, 1), pf_era = coalesce(pf_era, 1),
      runs_saved_per_bf = runs_saved / pmax(1, batters_faced),
      # Runs prevented: real runs. What an average pitcher would allow in his
      # innings (league runs per 9 that season, times the park) minus the runs
      # he allowed. (Statcast run value, runs_saved, prices every out the same
      # whatever the situation, so it isn't on the runs scale: a 9-inning
      # shutout is ~+6.3 run value but ~+4.3 runs prevented.)
      runs_prevented = (outs / 3) * lg_ra9 / 9 * pf_era - runs,
      rp_per9 = if_else(outs > 0, 9 * runs_prevented / (outs / 3), NA_real_),
      era = if_else(outs > 0, 9 * earned_runs / (outs / 3), NA_real_),
      era_minus = 100 * era / (lg_era * pf_era),
      k_pct = strikeouts / batters_faced, bb_pct = walks / batters_faced,
      babip = if_else(bip > 0, hits_bip / bip, NA_real_),
      hr_per_fb = if_else(fly_balls > 0, home_runs / fly_balls, NA_real_),
      # Strand rate: (H + BB + HBP - R) / (H + BB + HBP - 1.4 HR)
      on_base = hits + walks + hit_batters,
      lob_pct = if_else(on_base - 1.4 * home_runs > 0,
                        pmin(1, pmax(0, (on_base - runs) / (on_base - 1.4 * home_runs))), NA_real_)
    ) |>
    arrange(pitcher, game_date, game_pk) |>
    mutate(
      days_rest    = as.numeric(game_date - lag(game_date)),
      new_season   = is.na(lag(season)) | lag(season) != season,
      team_changed = !is.na(lag(team)) & !is.na(team) & lag(team) != team,
      career_outing = row_number(),
      .by = pitcher) |>
    mutate(season_outing = row_number(), .by = c(pitcher, season))

  # Injured list stint since his previous outing
  hits <- outings |>
    transmute(pitcher, game_pk, game_date, prev_date = game_date - days_rest) |>
    inner_join(il, by = "pitcher", relationship = "many-to-many") |>
    filter(placed < game_date, is.na(prev_date) | placed >= prev_date) |>
    distinct(pitcher, game_pk) |>
    mutate(il_return = TRUE)
  outings <- outings |>
    left_join(hits, by = c("pitcher", "game_pk")) |>
    mutate(il_return = coalesce(il_return, FALSE)) |>
    select(
      # who, when, where
      pitcher, name, season, game_date, game_pk, role, team, team_name, opponent, opponent_name,
      is_home, park, park_name,
      # length
      outs, innings, batters_faced, pitches,
      # runs
      runs_saved, runs_saved_per_bf, runs_prevented, rp_per9, runs, earned_runs, era, era_minus,
      # results
      strikeouts, walks, hit_batters, hits, home_runs, k_pct, bb_pct,
      woba_allowed, xwoba_allowed, babip, lob_pct, hr_per_fb,
      bip, hits_bip, fly_balls, on_base,   # raw counts, so blocks of outings can be added up
      # grades
      stuff_grade, pitching_grade, stuff_runs, pitching_runs, stuff_x_whiff, graded_pitches,
      # how he threw
      fb_type, fb_velo,
      # context
      days_rest, il_return, age, team_changed, new_season, career_outing, season_outing,
      opp_xwoba_to_date, lineup_xwoba, pf_gap, pf_woba, pf_runs, pf_era, statcast_pa, lg_era, lg_ra9
    )

  saveRDS(outings, forecast_file("outings.rds"))
  message("Saved outings: ", format(nrow(outings), big.mark = ","), " rows (",
          format(sum(outings$role == "start"), big.mark = ","), " starts)")
  invisible(outings)
}


# ---- Step 4: checks --------------------------------------------------------------------------

# One pitcher's outings. `pitcher` is an MLBAM ID or (part of) a name; if a
# name matches more than one pitcher, it stops and lists them.
pitcher_outings <- function(pitcher, season_to_show = NULL, o = readRDS(forecast_file("outings.rds"))) {
  rows <- if (is.numeric(pitcher)) filter(o, .data$pitcher == !!pitcher)
          else filter(o, str_detect(str_to_lower(name), str_to_lower(!!pitcher)))
  if (!is.null(season_to_show)) rows <- filter(rows, season %in% season_to_show)
  found <- distinct(rows, pitcher, name)
  if (nrow(found) == 0) stop("No outings for '", pitcher, "'.", call. = FALSE)
  if (nrow(found) > 1) {
    stop("'", pitcher, "' matches ", nrow(found), " pitchers: ",
         paste0(found$name, " (", found$pitcher, ")", collapse = ", "),
         ". Use a fuller name or the ID.", call. = FALSE)
  }
  arrange(rows, game_date, game_pk)
}

check_outings <- function(pitcher_name = "Paul Skenes", season_to_show = 2024) {
  o  <- readRDS(forecast_file("outings.rds"))
  pf <- readRDS(forecast_file("park_factors.rds"))
  mine <- pitcher_outings(pitcher_name, season_to_show, o)

  cat("\n== 1. ", mine$name[1], " ", paste(season_to_show, collapse = ", "), ", row by row ==\n", sep = "")
  mine |>
    transmute(date = game_date, role, opp = opponent, ip = round(innings, 1),
              bf = batters_faced, r = runs, er = earned_runs, k = strikeouts, bb = walks,
              rv = round(runs_saved, 1), stuff = stuff_grade, pitching = pitching_grade,
              velo = round(fb_velo, 1), rest = days_rest) |>
    print(n = 80, width = Inf)
  cat("\n== 2. Totals vs official ==\n")
  cat("Season totals come from MLB's own game logs; these check the Statcast side lines up.\n")
  o |>
    summarise(outings = n(), starts = sum(role == "start"),
              innings = round(sum(innings, na.rm = TRUE)),
              lg_era = round(9 * sum(earned_runs, na.rm = TRUE) / sum(innings, na.rm = TRUE), 2),
              `Statcast PAs = official BF` = scales::percent(mean(statcast_pa == batters_faced, na.rm = TRUE), 0.1),
              .by = season) |>
    arrange(season) |>
    print(width = Inf)
  cat("\n", mine$name[1], ", every season:\n", sep = "")
  pitcher_outings(mine$pitcher[1], o = o) |>
    summarise(starts = sum(role == "start"), ip = round(sum(innings), 1),
              era = round(9 * sum(earned_runs) / sum(innings), 2), k = sum(strikeouts),
              .by = season) |>
    print()

  cat("\n== 3. Park factors, ", max(pf$season), " (higher = better for hitters) ==\n", sep = "")
  pf |>
    filter(season == max(season), home_games >= 81) |>
    arrange(desc(pf_gap)) |>
    transmute(park = park_name, team = home_team, pf_gap = round(pf_gap, 3), pf_woba = round(pf_woba, 3),
              pf_runs = round(pf_runs, 2), pf_era = round(pf_era, 2), home_pa) |>
    print(n = 40)

  cat("\n== 4. Missing data ==\n")
  o |>
    summarise(rows = n(),
              no_statcast = sum(is.na(statcast_pa)),
              no_grade = sum(is.na(stuff_grade)),
              no_fb_velo = sum(is.na(fb_velo)),
              no_lineup = sum(is.na(lineup_xwoba)),
              no_opp_offense = sum(is.na(opp_xwoba_to_date)),
              zero_outs = sum(outs == 0, na.rm = TRUE),
              .by = c(season, role)) |>
    arrange(season, role) |>
    print(n = 30, width = Inf)
  cat("no_opp_offense is expected for each team's first game of a season;\n",
      "no_fb_velo for pitchers who threw no fastball that outing;\n",
      "zero_outs outings have no ERA (but still count for everything else).\n", sep = "")
  invisible(mine)   # that pitcher's rows, e.g. rows <- check_outings(...); View(rows)
}
