# ============================================================================
# 16  USAGE: every rostered pitcher, every game day
# ============================================================================
# Which pitchers will pitch today, and how much? One row per pitcher on a
# team's active roster (pitchers and two-way players) for each of that team's
# games, 2020-2026. The listed starter is known before the game; everyone
# else is a reliever who may or may not pitch.
#
# Built step by step:
#   build_pitcher_days()   the table: what happened + what was known before
#   check_pitcher_days()   a reliever's week, base rates, coverage
#   (models come next, in 17_usage_models.R)
#
# Known before the game, for each pitcher-day:
#   fatigue        days since he last pitched, pitched yesterday, days in a
#                  row, pitches in the last 1 / 3 / 7 days, pitched earlier
#                  today (doubleheaders)
#   recent usage   share of his team's games he's pitched in (last 14 days,
#                  season so far), his usual relief length, share of starts
#   role/leverage  the leverage index when he enters in relief (average, and
#                  share of entries at 1.5 or higher), average entry
#                  inning; this season so far and last season
#   team context   the listed starter's usual length (last 5 starts),
#                  bullpen innings the last 1 and 3 days, pitchers on the
#                  roster, home/away, doubleheader, days since opening day
#   quality        added in 17_usage_models.R: the full model's run value
#                  forecast for him that day (run_day_forecasts())
#
# What happened: pitched or not, role, innings, batters faced, pitches, run
# value. Pitchers who appeared but weren't on the listed roster (position
# players pitching, roster quirks) are kept, flagged on_roster = FALSE, so
# team totals add up; they're not part of the prediction set.

usage_settings <- list(
  seasons = 2020:2026,     # rosters are downloaded for these
  li_years = 3,            # the leverage table uses the 3 seasons before
  li_shrink = 50,          # plate appearances of pull toward the coarser state
  high_leverage = 1.5      # "high leverage" entry
)

read_rosters <- function(seasons = usage_settings$seasons) {
  files <- list.files(file.path(forecast_settings$extra_root, "mlb", "rosters"), pattern = "\\.rds$",
                      full.names = TRUE)
  files <- files[as.integer(substr(basename(files), 1, 4)) %in% seasons]
  if (length(files) == 0) stop("No rosters. Run download_rosters() first.", call. = FALSE)
  bind_rows(map(files, readRDS)) |>
    filter(position_type == "Pitcher" | position == "TWP") |>
    distinct(date, team_id, player, .keep_all = TRUE)
}

# ---- Leverage index ---------------------------------------------------------------
# How much a game state matters: the average size of the swing in win
# probability over a plate appearance in that state, divided by the average
# over all plate appearances (1 = average; a tie game in the 9th is ~2-3).
# A state is inning (9 = 9th or later), top/bottom, the batting team's margin
# (-5 to +5), outs and runners. Sparse states are pulled toward the coarser
# state (inning, top/bottom, margin). Each season's table is learned from the
# 3 seasons before it (seasons with no earlier data use their own).

game_state <- function(df) {
  df |> mutate(
    st_inning = pmin(inning, 9L), st_half = inning_topbot,
    st_margin = pmax(-5L, pmin(5L, as.integer(bat_score - fld_score))),
    st_base = paste0(outs_when_up, if_else(is.na(on_1b), "x", "1"), if_else(is.na(on_2b), "x", "2"),
                     if_else(is.na(on_3b), "x", "3")))
}

# One season's plate appearances: their state and win-probability swing (cached)
li_season <- function(year) {
  cache <- forecast_file(paste0("li_pa_", year, ".rds"))
  if (file.exists(cache)) return(readRDS(cache))
  pa <- read_extra_season(year) |>
    filter(!is.na(delta_home_win_exp)) |>
    arrange(game_pk, at_bat_number, pitch_number) |>
    summarise(inning = first(inning), inning_topbot = first(inning_topbot),
              bat_score = first(bat_score), fld_score = first(fld_score),
              outs_when_up = first(outs_when_up), on_1b = first(on_1b), on_2b = first(on_2b),
              on_3b = first(on_3b), swing = abs(sum(delta_home_win_exp)), .by = c(game_pk, at_bat_number)) |>
    game_state() |>
    summarise(swing = sum(swing), n = n(), .by = c(st_inning, st_half, st_margin, st_base)) |>
    mutate(season = year)
  saveRDS(pa, cache)
  pa
}

leverage_table <- function(season) {
  have <- seq(2015, max(usage_settings$seasons))
  have <- have[dir.exists(file.path(forecast_settings$extra_root, "statcast_extra", have))]
  window <- intersect(seq(season - usage_settings$li_years, season - 1), have)
  if (length(window) == 0) window <- season
  cells <- bind_rows(map(window, li_season)) |>
    summarise(swing = sum(swing), n = sum(n), .by = c(st_inning, st_half, st_margin, st_base))
  overall <- sum(cells$swing) / sum(cells$n)
  coarse <- cells |> summarise(c_mean = sum(swing) / sum(n), .by = c(st_inning, st_half, st_margin))
  k <- usage_settings$li_shrink
  cells |>
    left_join(coarse, by = c("st_inning", "st_half", "st_margin")) |>
    transmute(st_inning, st_half, st_margin, st_base,
              li = ((swing + k * c_mean) / (n + k)) / overall)
}

# How each pitcher entered each game: inning, score and leverage index when he
# threw his first pitch (from the extra Statcast columns)
entry_states <- function(seasons) {
  map(seasons, function(y) {
    li <- leverage_table(y)
    read_extra_season(y) |>
      arrange(game_pk, at_bat_number, pitch_number) |>
      slice_head(n = 1, by = c(pitcher, game_pk)) |>
      game_state() |>
      left_join(li, by = c("st_inning", "st_half", "st_margin", "st_base")) |>
      transmute(pitcher, game_pk, entry_inning = inning, entry_margin = fld_score - bat_score,
                entry_li = li)
  }) |> bind_rows()
}

# Sum a per-day quantity over the window (from, to] days before each target date
window_sum <- function(event_dates, event_values, target_dates, from_days, to_days) {
  o <- order(event_dates); d <- as.numeric(event_dates[o]); v <- event_values[o]
  cs <- c(0, cumsum(v))
  t <- as.numeric(target_dates)
  hi <- findInterval(t - from_days - 1e-9, d)   # events strictly before t - from_days... (from=0: strictly before t)
  lo <- findInterval(t - to_days - 1e-9, d)
  cs[hi + 1] - cs[lo + 1]
}

build_pitcher_days <- function(seasons = usage_settings$seasons) {
  o <- readRDS(forecast_file("outings.rds"))
  sched <- bind_rows(map(file.path(forecast_settings$extra_root, "mlb", "schedule", paste0(seasons, ".rds")), readRDS))

  # MLB team id -> Statcast team code, from the game logs and outings
  logs <- bind_rows(map(seasons, read_game_logs)) |> select(pitcher, game_pk, team_id)
  id_to_code <- o |> select(pitcher, game_pk, season, team) |>
    inner_join(logs, by = c("pitcher", "game_pk")) |>
    count(season, team_id, team) |>
    slice_max(n, n = 1, by = c(season, team_id), with_ties = FALSE) |>
    select(season, team_id, team)

  # Every team-game that was actually played (has outings)
  played <- unique(o$game_pk)
  team_games <- bind_rows(
    sched |> transmute(game_pk, date = game_date, season = game_year, team_id = home_team_id, is_home = 1L,
                       doubleheader = as.integer(double_header %in% c("Y", "S"))),
    sched |> transmute(game_pk, date = game_date, season = game_year, team_id = away_team_id, is_home = 0L,
                       doubleheader = as.integer(double_header %in% c("Y", "S")))
  ) |>
    filter(game_pk %in% played) |>
    distinct(game_pk, team_id, .keep_all = TRUE) |>
    left_join(id_to_code, by = c("season", "team_id")) |>
    arrange(team_id, date, game_pk) |>
    mutate(game_of_day = row_number(), .by = c(team_id, date))

  message("Rosters ...")
  rosters <- read_rosters(seasons) |> select(date, team_id, pitcher = player, roster_name = name, position)

  # Who pitched for whom: outings with the team id
  pitched <- o |>
    inner_join(logs, by = c("pitcher", "game_pk")) |>
    transmute(pitcher, game_pk, team_id, role, innings, batters_faced, pitches, runs_saved,
              rs_per_bf = runs_saved_per_bf, name)

  message("Pitcher-days ...")
  days <- team_games |>
    inner_join(rosters, by = c("date", "team_id"), relationship = "many-to-many") |>
    mutate(on_roster = TRUE) |>
    full_join(pitched, by = c("game_pk", "team_id", "pitcher")) |>
    mutate(on_roster = coalesce(on_roster, FALSE))
  # rows that only exist because he pitched (not on the listed roster): fill game info
  gi <- team_games |> select(game_pk, team_id, date, season, is_home, doubleheader, team, game_of_day)
  days <- days |>
    select(-date, -season, -is_home, -doubleheader, -team, -game_of_day) |>
    left_join(gi, by = c("game_pk", "team_id")) |>
    filter(!is.na(date)) |>
    mutate(pitched = as.integer(!is.na(role)),
           is_starter = as.integer(role %in% "start"),
           # who gets a forecast: everyone on the listed roster, plus the
           # announced starter even if he was added to the roster that day
           in_prediction_set = on_roster | role %in% "start",
           innings = coalesce(innings, 0), batters_faced = coalesce(batters_faced, 0L),
           pitches = coalesce(pitches, 0L), runs_saved = coalesce(runs_saved, 0),
           name = coalesce(name, roster_name)) |>
    select(-roster_name)

  # ---- fatigue and recent usage (from his own appearances, any team) ----
  message("Fatigue and usage ...")
  entries <- entry_states(seasons)
  apps <- o |>
    left_join(entries, by = c("pitcher", "game_pk")) |>
    transmute(pitcher, date = game_date, season, game_pk, role, innings, pitches,
              relief = as.integer(role == "relief"),
              entry_li = if_else(role == "relief", entry_li, NA_real_),
              entry_inning = if_else(role == "relief", entry_inning, NA_integer_))
  apps_by_day <- apps |>
    summarise(app = 1L, pitches = sum(pitches, na.rm = TRUE), .by = c(pitcher, date))

  feats <- days |> distinct(pitcher, date, season)
  feats <- feats |>
    group_by(pitcher) |>
    group_modify(function(d, key) {
      a <- apps_by_day[apps_by_day$pitcher == key$pitcher, ]
      if (nrow(a) == 0) {
        return(mutate(d, days_since_last = NA_real_, pitched_yesterday = 0L, consecutive_days = 0L,
                      pitches_last1 = 0, pitches_last3 = 0, pitches_last7 = 0, apps_last14 = 0))
      }
      ad <- sort(a$date)
      last_before <- ad[pmax(1, findInterval(as.numeric(d$date) - 1e-9, as.numeric(ad)))]
      has_before <- findInterval(as.numeric(d$date) - 1e-9, as.numeric(ad)) > 0
      streak <- vapply(d$date, function(t) {
        n <- 0L; k <- t - 1
        while (k %in% ad) { n <- n + 1L; k <- k - 1 }
        n
      }, integer(1))
      mutate(d,
        days_since_last = if_else(has_before, as.numeric(date - last_before), NA_real_),
        pitched_yesterday = as.integer(has_before & days_since_last == 1),
        consecutive_days = streak,
        pitches_last1 = window_sum(a$date, a$pitches, date, 0, 1),
        pitches_last3 = window_sum(a$date, a$pitches, date, 0, 3),
        pitches_last7 = window_sum(a$date, a$pitches, date, 0, 7),
        apps_last14   = window_sum(a$date, a$app, date, 0, 14))
    }) |>
    ungroup()

  # Season-so-far and last-season role lines, from relief and start appearances before the day
  role_line <- function(a) {
    a |> summarise(
      apps = n(), starts = sum(role == "start"),
      relief_ip_per_app = sum(innings[role == "relief"], na.rm = TRUE) / max(1, sum(role == "relief")),
      avg_entry_li = mean(entry_li, na.rm = TRUE),
      high_lev_share = sum(entry_li >= usage_settings$high_leverage, na.rm = TRUE) / max(1, sum(relief)),
      avg_entry_inning = mean(entry_inning, na.rm = TRUE))
  }
  last_season <- apps |> group_by(pitcher, season) |> role_line() |> ungroup() |>
    mutate(season = season + 1L) |> rename_with(function(n) paste0("ls_", n), -c(pitcher, season))
  this_season <- feats |> select(pitcher, season, date) |>
    inner_join(apps |> select(-game_pk), by = c("pitcher", "season"), suffix = c("", "_app"),
               relationship = "many-to-many") |>
    filter(date_app < date) |>
    group_by(pitcher, season, date) |>
    role_line() |>
    ungroup() |>
    rename_with(function(n) paste0("ts_", n), -c(pitcher, season, date))

  # Roster games so far this season and his appearance rate on them
  days <- days |>
    arrange(pitcher, date, game_of_day) |>
    mutate(roster_games_so_far = cumsum(on_roster) - on_roster,
           apps_so_far = cumsum(pitched) - pitched,
           season_app_rate = if_else(roster_games_so_far > 0, apps_so_far / roster_games_so_far, NA_real_),
           .by = c(pitcher, season))
  # Pitched earlier today (doubleheaders)
  days <- days |>
    mutate(pitched_earlier_today = as.integer(cumsum(pitched) - pitched > 0), .by = c(pitcher, date))

  # ---- team context ----
  message("Team context ...")
  starters <- days |> filter(is_starter == 1) |> select(game_pk, team_id, starter = pitcher)
  starter_length <- o |>
    filter(role == "start") |>
    arrange(pitcher, game_date, game_pk) |>
    mutate(starter_recent_ip = {
      v <- lag(innings); out <- rep(NA_real_, length(v))
      for (i in seq_along(v)) { w <- v[max(1, i - 4):i]; if (any(!is.na(w))) out[i] <- mean(w, na.rm = TRUE) }
      out
    }, .by = pitcher) |>
    select(starter = pitcher, game_pk, starter_recent_ip)
  bullpen <- days |>
    filter(pitched == 1, is_starter == 0) |>
    summarise(bullpen_ip = sum(innings), .by = c(team_id, date)) |>
    arrange(team_id, date)
  team_ctx <- team_games |>
    select(game_pk, team_id, date, season) |>
    left_join(starters, by = c("game_pk", "team_id")) |>
    left_join(starter_length, by = c("starter", "game_pk")) |>
    group_by(team_id) |>
    group_modify(function(d, key) {
      b <- bullpen[bullpen$team_id == key$team_id, ]
      mutate(d, bullpen_ip_last1 = window_sum(b$date, b$bullpen_ip, date, 0, 1),
                bullpen_ip_last3 = window_sum(b$date, b$bullpen_ip, date, 0, 3))
    }) |>
    ungroup() |>
    select(game_pk, team_id, starter_recent_ip, bullpen_ip_last1, bullpen_ip_last3)
  roster_size <- days |> filter(on_roster) |> count(game_pk, team_id, name = "roster_pitchers")
  openers <- o |> distinct(season, game_date, game_pk) |> count(season, game_date) |> filter(n >= 8) |>
    summarise(opening_day = min(game_date), .by = season)

  out <- days |>
    left_join(feats, by = c("pitcher", "date", "season")) |>
    left_join(this_season, by = c("pitcher", "season", "date")) |>
    left_join(last_season, by = c("pitcher", "season")) |>
    left_join(team_ctx, by = c("game_pk", "team_id")) |>
    left_join(roster_size, by = c("game_pk", "team_id")) |>
    left_join(openers, by = "season") |>
    mutate(days_since_opening = as.numeric(date - opening_day), opening_day = NULL)

  out <- out |> arrange(date, game_pk, team_id, desc(is_starter), pitcher)
  saveRDS(out, forecast_file("pitcher_days.rds"))
  message("Saved pitcher-days: ", format(nrow(out), big.mark = ","), " rows (",
          format(sum(out$on_roster), big.mark = ","), " on a listed roster)")
  invisible(out)
}

check_pitcher_days <- function(pitcher_name = "Ryan Helsley", season_to_show = 2024, from = "2024-06-01", n_days = 10) {
  d <- readRDS(forecast_file("pitcher_days.rds"))
  mine <- d |> filter(str_detect(str_to_lower(name), str_to_lower(pitcher_name)), season == season_to_show)
  found <- distinct(mine, pitcher, name)
  if (nrow(found) != 1) stop("'", pitcher_name, "' matches ", nrow(found), " pitchers: ",
                             paste(found$name, collapse = ", "), call. = FALSE)
  cat("\n== 1. ", found$name, ": ", n_days, " game days from ", from, " ==\n", sep = "")
  mine |> filter(date >= as.Date(from)) |> head(n_days) |>
    transmute(date, team, pitched, ip = round(innings, 1), pitches,
              rest = days_since_last, yday = pitched_yesterday, in_a_row = consecutive_days,
              p_last3 = pitches_last3, app_rate = round(season_app_rate, 2),
              entry_li = round(ts_avg_entry_li, 2), high_lev = round(ts_high_lev_share, 2)) |>
    print(width = Inf)

  cat("\n== 2. How often a rostered pitcher pitches ==\n")
  d |> filter(in_prediction_set) |>
    mutate(kind = if_else(is_starter == 1, "listed starter", "reliever")) |>
    summarise(pitcher_days = n(), pitched = scales::percent(mean(pitched), 0.1),
              innings_per_day = round(mean(innings), 2), .by = c(season, kind)) |>
    arrange(kind, season) |> print(n = 20)

  cat("\n== 3. Coverage: are all innings accounted for by rostered pitchers? ==\n")
  d |> summarise(team_games = n_distinct(paste(game_pk, team_id)),
                 by_rostered = scales::percent(sum(innings[on_roster]) / sum(innings), 0.1),
                 in_prediction_set = scales::percent(sum(innings[in_prediction_set]) / sum(innings), 0.1),
                 total_innings = round(sum(innings)),
                 appearances_off_roster = sum(pitched == 1 & !on_roster),
                 pitchers_per_team_game = round(sum(on_roster) / n_distinct(paste(game_pk, team_id)), 1),
                 .by = season) |>
    arrange(season) |> print()
  cat("Off-roster appearances are mostly position players pitching in blowouts and same-day\n",
      "call-ups. Announced starters are always in the prediction set.\n", sep = "")
  invisible(mine)
}
