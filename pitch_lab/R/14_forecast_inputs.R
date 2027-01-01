# ============================================================================
# 14  FORECAST INPUTS: what we knew before each outing
# ============================================================================
# One row per outing (from 13_outings.R). Each row holds:
#
#   the answers (y_*)   what happened in that outing: innings, run value,
#                       Stuff and Pitching grades, K%, BB%, ERA-; and the
#                       multi-outing versions (this + next 4 starts, or this
#                       + next 9 relief appearances), which we may train on
#   the inputs          everything known BEFORE the outing:
#     time blocks       his outings this season, in separate blocks that
#                       never overlap: 1-7 days before, 8-30, 31-60, 61-100,
#                       and 101 days back to opening day. Blocks never reach
#                       into last season.
#     earlier seasons   last season (whole, and in 60-day chunks), 2 seasons
#                       ago, and 3+ seasons ago (back to 2015), each a block
#     every block has   Stuff and Pitching grades (weighted by batters
#                       faced), runs saved per batter, ERA-, K%, BB%, xwOBA,
#                       BABIP, strand rate, HR per fly ball, innings and
#                       pitches per outing, outings, batters faced, and the
#                       share of outings that were starts
#     velo change       his last outing's main-fastball velo vs. his season
#                       so far, and vs. his 5 outings before that
#     workload          pitches last outing, days of rest, pitches in the
#                       last 3 / 7 / 30 days, innings and pitches so far this
#                       season, last season's totals
#     game-day facts    role, home/away, park factors, opponent offense to
#                       date, the lineup he faced, IL return, team change,
#                       new season, age, days since opening day
#
# No history means blank (NA), not a made-up number. Nothing about an outing
# is used in its own inputs: blocks only hold EARLIER outings.
#
#   build_forecast_inputs()   saves extra_data/forecast/forecast_inputs.rds
#   check_forecast_inputs()   one pitcher's rows, and how full each input is
#   build_day_inputs()        the same inputs for every rostered pitcher on
#                             every game day (for the usage model in 17), as
#                             of that morning: saves day_inputs.rds

season_blocks <- tibble(
  block = c("d1_7", "d8_30", "d31_60", "d61_100", "d101_on"),
  from  = c(0, 8, 31, 61, 101),
  to    = c(7, 30, 60, 100, Inf)
)

# The first day with a full slate (8+ games), so Seoul/Tokyo openers don't count
opening_days <- function(o) {
  o |>
    distinct(season, game_date, game_pk) |>
    count(season, game_date) |>
    filter(n >= 8) |>
    summarise(opening_day = min(game_date), .by = season)
}

# Add up a set of outings into one line. Everything is summed first, then
# turned into rates, so a 25-batter start counts more than a 3-batter outing.
block_line <- function(df) {
  df |>
    summarise(
      outings = n(),
      bf = sum(batters_faced, na.rm = TRUE),
      ip = sum(innings, na.rm = TRUE),
      pitches_total = sum(pitches, na.rm = TRUE),
      ip_per_outing = ip / outings,
      pitches_per_outing = pitches_total / outings,
      start_share = mean(role == "start"),
      stuff = sum(stuff_grade * batters_faced, na.rm = TRUE) /
              sum(batters_faced[!is.na(stuff_grade)], na.rm = TRUE),
      pitching = sum(pitching_grade * batters_faced, na.rm = TRUE) /
                 sum(batters_faced[!is.na(pitching_grade)], na.rm = TRUE),
      rs_per_bf = sum(runs_saved, na.rm = TRUE) / bf,
      rp_per9 = 9 * sum(runs_prevented, na.rm = TRUE) / ip,
      era_minus = 100 * 9 * sum(earned_runs, na.rm = TRUE) / sum(innings * lg_era * pf_era, na.rm = TRUE),
      k_pct = sum(strikeouts, na.rm = TRUE) / bf,
      bb_pct = sum(walks, na.rm = TRUE) / bf,
      xwoba = sum(xwoba_allowed * statcast_pa, na.rm = TRUE) /
              sum(statcast_pa[!is.na(xwoba_allowed)], na.rm = TRUE),
      babip = sum(hits_bip, na.rm = TRUE) / sum(bip, na.rm = TRUE),
      lob_pct = {
        on <- sum(on_base, na.rm = TRUE); r <- sum(runs, na.rm = TRUE); hr <- sum(home_runs, na.rm = TRUE)
        if (on - 1.4 * hr > 0) min(1, max(0, (on - r) / (on - 1.4 * hr))) else NA_real_
      },
      hr_per_fb = sum(home_runs, na.rm = TRUE) / sum(fly_balls, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(across(where(is.double), function(x) if_else(is.finite(x), x, NA_real_)))
}

name_block <- function(df, prefix, keys) {
  rename_with(df, function(n) paste0(prefix, "_", n), -all_of(keys))
}

# This season's blocks, for every outing: pair each outing with his earlier
# outings that season and add them up by block
this_season_blocks <- function(o, targets = NULL) {
  slim <- o |> select(pitcher, season, game_date, career_outing, role, batters_faced, innings, pitches,
                      stuff_grade, pitching_grade, runs_saved, runs_prevented, earned_runs, lg_era, pf_era,
                      strikeouts, walks, xwoba_allowed, statcast_pa, hits_bip, bip, on_base, runs,
                      home_runs, fly_balls)
  if (is.null(targets)) targets <- o |> select(pitcher, season, game_pk, t_date = game_date, t_order = career_outing)
  pairs <- targets |>
    inner_join(slim, by = c("pitcher", "season"), relationship = "many-to-many") |>
    filter(career_outing < t_order) |>
    mutate(days_ago = as.numeric(t_date - game_date))

  blocks <- map(seq_len(nrow(season_blocks)), function(i) {
    b <- season_blocks[i, ]
    pairs |>
      filter(days_ago >= b$from, days_ago <= b$to) |>
      group_by(pitcher, game_pk) |>
      block_line() |>
      select(-pitches_total) |>
      name_block(b$block, c("pitcher", "game_pk"))
  })
  # Recent workload, and the season so far
  load <- pairs |>
    summarise(pitches_last3 = sum(pitches[days_ago <= 3], na.rm = TRUE),
              pitches_last7 = sum(pitches[days_ago <= 7], na.rm = TRUE),
              pitches_last30 = sum(pitches[days_ago <= 30], na.rm = TRUE),
              season_ip_so_far = sum(innings, na.rm = TRUE),
              season_pitches_so_far = sum(pitches, na.rm = TRUE),
              season_outings_so_far = n(),
              .by = c(pitcher, game_pk))
  reduce(c(blocks, list(load)), left_join, by = c("pitcher", "game_pk"), .init = targets |> select(pitcher, game_pk))
}

# Earlier seasons: last season (whole, and in 60-day chunks), 2 seasons ago,
# and 3+ seasons ago, each added up once per pitcher-season
earlier_season_blocks <- function(o, openers) {
  o <- o |> left_join(openers, by = "season") |>
    mutate(day = as.numeric(game_date - opening_day),
           chunk = case_when(day <= 60 ~ "ls60_1", day <= 120 ~ "ls60_2", TRUE ~ "ls60_3"))
  whole <- o |> group_by(pitcher, season) |> block_line()

  last  <- whole |> mutate(season = season + 1L) |>
    rename(total_ip = ip, total_pitches = pitches_total) |>
    name_block("last", c("pitcher", "season"))
  two   <- whole |> mutate(season = season + 2L) |> select(-pitches_total) |>
    name_block("s2", c("pitcher", "season"))
  chunks <- map(c("ls60_1", "ls60_2", "ls60_3"), function(ch) {
    o |> filter(chunk == ch) |> group_by(pitcher, season) |> block_line() |>
      select(-pitches_total) |> mutate(season = season + 1L) |> name_block(ch, c("pitcher", "season"))
  })
  older <- map(sort(unique(o$season)), function(s) {
    o |> filter(season <= s - 3) |> group_by(pitcher) |> block_line() |> mutate(season = s)
  }) |> bind_rows() |> select(-pitches_total) |> name_block("s3plus", c("pitcher", "season"))

  reduce(c(list(last, two, older), chunks), full_join, by = c("pitcher", "season"))
}

# The answers: this outing, and this + the next few in the same role
targets_for <- function(o) {
  window_line <- function(df, n_ahead, prefix) {
    # for each outing, add up it and the next (n_ahead - 1) outings in the same
    # role that season
    df |>
      arrange(pitcher, game_date, game_pk) |>
      group_by(pitcher, season, role) |>
      mutate(idx = row_number()) |>
      ungroup() |>
      (\(d) {
        d |> select(pitcher, season, role, game_pk, idx) |>
          inner_join(d |> select(-game_pk) |> rename(j = idx), by = c("pitcher", "season", "role"),
                     relationship = "many-to-many") |>
          filter(j >= idx, j < idx + n_ahead)
      })() |>
      group_by(pitcher, game_pk) |>
      block_line() |>
      transmute(pitcher, game_pk,
                "{prefix}_outings" := outings, "{prefix}_ip_per_outing" := ip_per_outing,
                "{prefix}_rs_per_bf" := rs_per_bf, "{prefix}_rp_per9" := rp_per9, "{prefix}_stuff" := stuff,
                "{prefix}_pitching" := pitching, "{prefix}_k_pct" := k_pct,
                "{prefix}_bb_pct" := bb_pct, "{prefix}_era_minus" := era_minus,
                "{prefix}_bf" := bf, "{prefix}_ip" := ip)
  }
  starts <- window_line(filter(o, role == "start"), 5, "y_next5")
  relief <- window_line(filter(o, role == "relief"), 10, "y_next10")
  o |>
    transmute(pitcher, game_pk,
              y_innings = innings, y_runs_saved = runs_saved, y_rs_per_bf = runs_saved_per_bf,
              y_runs_prevented = runs_prevented, y_rp_per9 = rp_per9,
              y_stuff = stuff_grade, y_pitching = pitching_grade, y_k_pct = k_pct,
              y_bb_pct = bb_pct, y_era_minus = era_minus,
              w_bf = batters_faced, w_ip = innings) |>
    left_join(starts, by = c("pitcher", "game_pk")) |>
    left_join(relief, by = c("pitcher", "game_pk"))
}

build_forecast_inputs <- function() {
  o <- readRDS(forecast_file("outings.rds"))
  openers <- opening_days(o)

  message("This season's blocks ...")
  this_season <- this_season_blocks(o)
  message("Earlier seasons ...")
  earlier <- earlier_season_blocks(o, openers)
  message("Velo changes ...")
  velo <- o |>
    arrange(pitcher, game_date, game_pk) |>
    group_by(pitcher) |>
    mutate(
      last_velo = lag(fb_velo),
      last_pitches = lag(pitches),
      # the 5 outings before his last one (any season)
      prior5_velo = {
        v <- lag(fb_velo, 2)
        zoo_mean <- function(x, k) {
          out <- rep(NA_real_, length(x))
          for (i in seq_along(x)) {
            w <- x[max(1, i - k + 1):i]
            if (sum(!is.na(w)) >= 1) out[i] <- mean(w, na.rm = TRUE)
          }
          out
        }
        zoo_mean(v, 5)
      }
    ) |>
    group_by(pitcher, season) |>
    mutate(
      # season so far, before his last outing
      season_velo_before_last = {
        v <- lag(fb_velo, 2)
        v[seq_len(min(2, n()))] <- NA
        cumsum_na <- cumsum(replace_na(v, 0)); cnt <- cumsum(!is.na(v))
        if_else(cnt > 0, cumsum_na / cnt, NA_real_)
      },
      last_velo_this_season = if_else(row_number() == 1, NA_real_, last_velo)
    ) |>
    ungroup() |>
    transmute(pitcher, game_pk,
              last_velo,
              velo_vs_season = last_velo_this_season - season_velo_before_last,
              velo_vs_prior5 = last_velo - prior5_velo,
              last_pitches)
  message("Answers ...")
  answers <- targets_for(o)

  inputs <- o |>
    left_join(openers, by = "season") |>
    transmute(
      pitcher, name, season, game_date, game_pk, role, team, opponent,
      # game-day facts (known before the first pitch)
      is_start = as.integer(role == "start"), is_home = as.integer(is_home),
      days_since_opening = as.numeric(game_date - opening_day),
      days_rest, il_return = as.integer(il_return), team_changed = as.integer(team_changed),
      new_season = as.integer(new_season), age,
      pf_gap, pf_woba, pf_runs, pf_era, opp_xwoba_to_date, lineup_xwoba
    ) |>
    left_join(answers, by = c("pitcher", "game_pk")) |>
    left_join(velo, by = c("pitcher", "game_pk")) |>
    left_join(this_season, by = c("pitcher", "game_pk")) |>
    left_join(earlier, by = c("pitcher", "season"))

  saveRDS(inputs, forecast_file("forecast_inputs.rds"))
  message("Saved forecast inputs: ", format(nrow(inputs), big.mark = ","), " outings x ",
          ncol(inputs), " columns")
  invisible(inputs)
}

check_forecast_inputs <- function(pitcher = "Paul Skenes", season_to_show = 2024, n = 6) {
  x <- readRDS(forecast_file("forecast_inputs.rds"))
  mine <- if (is.numeric(pitcher)) filter(x, .data$pitcher == !!pitcher)
          else filter(x, str_detect(str_to_lower(name), str_to_lower(!!pitcher)))
  found <- distinct(mine, pitcher, name)
  if (nrow(found) != 1) stop("'", pitcher, "' matches ", nrow(found), " pitchers: ",
                             paste(found$name, collapse = ", "), call. = FALSE)
  mine <- filter(mine, season == season_to_show) |> arrange(game_date)

  cat("\n== ", mine$name[1], " ", season_to_show, ": his first ", n, " outings ==\n", sep = "")
  cat("The answer (y_*) next to a few of the inputs known beforehand.\n")
  mine |>
    head(n) |>
    transmute(date = game_date, y_ip = round(y_innings, 1), y_stuff,
              d1_7_stuff = round(d1_7_stuff), d8_30_stuff = round(d8_30_stuff),
              last_stuff = round(last_stuff), last_era_minus = round(last_era_minus),
              velo_vs_prior5 = round(velo_vs_prior5, 1), rest = days_rest,
              lineup = round(lineup_xwoba, 3)) |>
    print(width = Inf)

  cat("\n== How full each group of inputs is (share of outings with a value) ==\n")
  groups <- c(this_season_last_week = "d1_7_stuff", this_season_8_30_days = "d8_30_stuff",
              last_season = "last_stuff", last_season_first_60_days = "ls60_1_stuff",
              two_seasons_ago = "s2_stuff", three_plus_seasons_ago = "s3plus_stuff",
              velo_vs_prior5 = "velo_vs_prior5", lineup = "lineup_xwoba", park = "pf_gap")
  full <- map_dfr(names(groups), function(g) {
    x |> summarise(share = mean(!is.na(.data[[groups[[g]]]])), .by = role) |>
      mutate(group = g, example = groups[[g]])
  })
  full |>
    mutate(share = scales::percent(share, 1)) |>
    pivot_wider(names_from = role, values_from = share) |>
    print(n = 20)
  cat("Earlier-season blocks are empty in 2015 (no grades before 2015) and for rookies;\n",
      "the last-week block is empty when he didn't pitch in the previous 7 days.\n", sep = "")
  invisible(mine)
}


# ---- The same inputs for any pitcher on any game day ------------------------------------------
# For the usage model: every rostered pitcher (pitcher_days.rds, from
# 16_usage.R) on every game day, as of that morning, whether or not he ends up
# pitching. Uses only outings on EARLIER dates. Same columns as
# forecast_inputs.rds, minus the answers.
#
# lineup_xwoba (the batters he ended up facing) can't be known ahead, so it's
# filled with the opponent's team xwOBA to date; the models don't use it as
# an input anyway (they use opp_xwoba_to_date).

build_day_inputs <- function() {
  o <- readRDS(forecast_file("outings.rds"))
  days <- readRDS(forecast_file("pitcher_days.rds")) |> filter(in_prediction_set)
  openers <- opening_days(o)
  pf <- readRDS(forecast_file("park_factors.rds"))
  teams <- readRDS(forecast_file("team_xwoba.rds"))
  seasons <- sort(unique(days$season))
  sched <- bind_rows(map(file.path(forecast_settings$extra_root, "mlb", "schedule", paste0(seasons, ".rds")), readRDS))

  # Each day's game: the park, and the opponent's code
  game_teams <- days |> distinct(game_pk, team_id, team)
  opponents <- game_teams |>
    inner_join(game_teams, by = "game_pk", suffix = c("", "_opp"), relationship = "many-to-many") |>
    filter(team_id != team_id_opp) |>
    distinct(game_pk, team_id, opponent = team_opp)
  parks <- sched |> distinct(game_pk, park = venue_id)

  # His last outing before the day (any season)
  last <- days |>
    distinct(pitcher, season, game_pk, date) |>
    left_join(o |> select(pitcher, last_date = game_date, last_order = career_outing, last_season = season,
                          last_team = team, last_age = age, last_velo = fb_velo, last_pitches = pitches),
              by = join_by(pitcher, closest(date > last_date))) |>
    slice_max(coalesce(last_order, 0L), n = 1, by = c(pitcher, game_pk), with_ties = FALSE)

  # Velo before his last outing: his 5 outings before it, and this season before it
  velo_ref <- o |>
    arrange(pitcher, career_outing) |>
    mutate(prior5 = {
      v <- lag(fb_velo); out <- rep(NA_real_, length(v))
      for (i in seq_along(v)) { w <- v[max(1, i - 4):i]; if (any(!is.na(w))) out[i] <- mean(w, na.rm = TRUE) }
      out
    }, .by = pitcher) |>
    mutate(season_before = {
      v <- lag(fb_velo); s <- cumsum(replace_na(v, 0)); n <- cumsum(!is.na(v))
      if_else(n > 0, s / n, NA_real_)
    }, .by = c(pitcher, season)) |>
    select(pitcher, last_order = career_outing, prior5, season_before)

  # Injured list stint since his last outing
  il <- il_placements(seq(min(seasons) - 1, max(seasons)))
  il_hits <- last |>
    select(pitcher, game_pk, date, last_date) |>
    inner_join(il, by = "pitcher", relationship = "many-to-many") |>
    filter(placed < date, is.na(last_date) | placed >= last_date) |>
    distinct(pitcher, game_pk) |>
    mutate(il_return = 1L)

  base <- days |>
    select(pitcher, name, season, date, game_pk, team_id, team, is_starter, is_home) |>
    left_join(last, by = c("pitcher", "season", "game_pk", "date")) |>
    left_join(velo_ref, by = c("pitcher", "last_order")) |>
    left_join(il_hits, by = c("pitcher", "game_pk")) |>
    left_join(opponents, by = c("game_pk", "team_id")) |>
    left_join(parks, by = "game_pk") |>
    left_join(pf |> select(season, park, pf_gap, pf_woba, pf_runs, pf_era), by = c("season", "park")) |>
    left_join(teams, by = c("opponent" = "team", "season", "date" = "game_date")) |>
    left_join(openers, by = "season") |>
    transmute(
      pitcher, name, season, game_date = date, game_pk,
      role = if_else(is_starter == 1, "start", "relief"), team, opponent,
      is_start = as.integer(is_starter), is_home = as.integer(is_home),
      days_since_opening = as.numeric(date - opening_day),
      days_rest = as.numeric(date - last_date),
      il_return = coalesce(il_return, 0L),
      team_changed = as.integer(!is.na(last_team) & !is.na(team) & last_team != team),
      new_season = as.integer(is.na(last_season) | last_season != season),
      age = last_age,
      pf_gap = coalesce(pf_gap, 0), pf_woba = coalesce(pf_woba, 0), pf_runs = coalesce(pf_runs, 1),
      pf_era = coalesce(pf_era, 1),
      opp_xwoba_to_date = team_xwoba_to_date, lineup_xwoba = team_xwoba_to_date,
      last_velo,
      velo_vs_season = if_else(last_season == season, last_velo - season_before, NA_real_),
      velo_vs_prior5 = last_velo - prior5,
      last_pitches,
      t_order = coalesce(last_order, 0L) + 0.5
    )

  message("This season's blocks ...")
  # In pieces (one season and an eighth of the pitchers at a time): every day
  # pairs with all his earlier outings, which is too big to do at once
  targets <- base |> select(pitcher, season, game_pk, t_date = game_date, t_order) |>
    mutate(piece = paste(season, pitcher %% 8))
  this_season <- map(split(targets, targets$piece), function(tg) {
    this_season_blocks(semi_join(o, distinct(tg, pitcher, season), by = c("pitcher", "season")),
                       select(tg, -piece))
  }) |> bind_rows()
  message("Earlier seasons ...")
  earlier <- earlier_season_blocks(o, openers)

  out <- base |>
    select(-t_order) |>
    left_join(this_season, by = c("pitcher", "game_pk")) |>
    left_join(earlier, by = c("pitcher", "season"))
  saveRDS(out, forecast_file("day_inputs.rds"))
  message("Saved day inputs: ", format(nrow(out), big.mark = ","), " pitcher-days x ", ncol(out), " columns")
  invisible(out)
}
