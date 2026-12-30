# ============================================================================
# DOWNLOAD THE EXTRA DATA FOR THE NEXT-START FORECASTS
# ============================================================================
# Run it with one line (from RStudio, with the Pitch Quality Model project open):
#
#   source("data_download/download_extra.R"); download_everything()
#
# It gets three things, saving each piece the moment it arrives, so you can
# stop it any time (or the laptop can sleep) and run the same line again to
# pick up where it left off:
#
#   1. Statcast 2015-2026: the columns the pitch models didn't need. Results
#      of each plate appearance (for wOBA), inning, outs, score, which team is
#      batting, base runners, exit velocity and launch angle.
#      -> data_download/statcast_extra/<year>/<first date>.rds
#      Only these columns plus the keys that link them to your existing
#      pitches (game, at-bat and pitch number). Your existing season files
#      are never touched.
#   2. MLB game logs for every pitcher-season: innings, earned runs, runs,
#      batters faced, games started, opponent, home/away.
#      -> data_download/mlb/game_logs/<year>/<pitcher>.rds
#   3. MLB transactions (injured list placements and activations).
#      -> data_download/mlb/transactions/<year>.rds
#   4. The schedule: which ballpark every game was really played in.
#      -> data_download/mlb/schedule/<year>.rds
#   5. Daily active rosters (2020-2026): who was available each game day.
#      Run separately: download_rosters()
#      -> data_download/mlb/rosters/<year>_<team>.rds
#
# Roughly: Statcast is the slow part (about 650 requests to Baseball Savant;
# overnight). Game logs are ~10,000 quick requests to MLB's stats feed
# (about an hour). Transactions take a minute.
#
# Before bed: plug in the laptop and turn on Amphetamine so it doesn't sleep.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(jsonlite)
  library(curl)
})

# Works whether you're in the project's top folder or in pitch_lab/
extra_root <- if (dir.exists("data_download")) "data_download" else
              if (dir.exists("../data_download")) "../data_download" else
              stop("Run this from the Pitch Quality Model folder (or pitch_lab/).")
lab_data <- if (dir.exists("pitch_lab/data")) "pitch_lab/data" else
            if (dir.exists("data")) "data" else "../pitch_lab/data"


# ---- Fetching, patiently ---------------------------------------------------------
# Connection problems (wifi, server busy) wait and retry; anything else is
# reported and skipped, and gets another try the next time you run it.

fetch <- function(url, tries = 10, first_wait = 20, longest_wait = 600) {
  wait <- first_wait
  for (attempt in seq_len(tries)) {
    response <- tryCatch(
      curl_fetch_memory(url, handle = new_handle(connecttimeout = 30, timeout = 600,
                                                 useragent = "pitch-model-lab")),
      error = function(e) NULL)
    if (!is.null(response) && response$status_code == 200) return(response$content)
    code <- if (is.null(response)) "no connection" else paste("code", response$status_code)
    if (!is.null(response) && response$status_code %in% c(400, 404)) {
      message("    refused (", code, "): skipping for now")
      return(NULL)
    }
    message(sprintf("    %s; waiting %d s (try %d of %d)", code, wait, attempt, tries))
    Sys.sleep(wait)
    wait <- min(wait * 2, longest_wait)
  }
  NULL
}

fetch_json <- function(url) {
  raw <- fetch(url)
  if (is.null(raw)) return(NULL)
  tryCatch(fromJSON(rawToChar(raw), flatten = TRUE), error = function(e) NULL)
}


# ---- 1. Statcast extras ----------------------------------------------------------

extra_columns <- c(
  # keys: link to your existing pitches
  "game_pk", "game_date", "game_year", "game_type", "at_bat_number", "pitch_number",
  "pitcher", "batter", "home_team", "away_team",
  # game state
  "inning", "inning_topbot", "outs_when_up", "balls", "strikes",
  "on_1b", "on_2b", "on_3b", "bat_score", "fld_score", "post_bat_score",
  "home_score", "away_score",
  # plate appearance results (wOBA, BABIP, ...)
  "events", "woba_value", "woba_denom", "babip_value", "iso_value",
  "estimated_woba_using_speedangle", "estimated_ba_using_speedangle",
  "bb_type", "launch_speed", "launch_angle", "hit_location",
  "delta_run_exp", "delta_home_win_exp", "n_thruorder_pitcher",
  "pitcher_days_since_prev_game", "batter_days_since_prev_game", "age_pit", "age_bat"
)

integer_columns <- c("game_pk", "game_year", "at_bat_number", "pitch_number", "pitcher",
                     "batter", "inning", "outs_when_up", "balls", "strikes", "on_1b", "on_2b",
                     "on_3b", "bat_score", "fld_score", "post_bat_score", "home_score",
                     "away_score", "woba_denom", "babip_value", "iso_value", "hit_location",
                     "n_thruorder_pitcher", "pitcher_days_since_prev_game",
                     "batter_days_since_prev_game", "age_pit", "age_bat")
double_columns <- c("woba_value", "estimated_woba_using_speedangle", "estimated_ba_using_speedangle",
                    "launch_speed", "launch_angle", "delta_run_exp", "delta_home_win_exp")

savant_url <- function(from, to) {
  paste0("https://baseballsavant.mlb.com/statcast_search/csv?",
         "all=true&type=details&player_type=pitcher",
         "&game_date_gt=", from, "&game_date_lt=", to)
}

# Read Savant's CSV, keep the extra columns, regular season only
parse_savant <- function(raw) {
  if (is.null(raw)) return(NULL)
  text <- rawToChar(raw)
  if (!nzchar(text)) return(tibble())                       # no games those days
  if (!str_detect(substr(text, 1, 2000), "pitch_type")) return(NULL)   # not a Statcast file
  df <- suppressWarnings(read_csv(I(text), col_types = cols(.default = col_character()),
                                  progress = FALSE))
  df[setdiff(extra_columns, names(df))] <- NA_character_
  df |>
    select(all_of(extra_columns)) |>
    filter(game_type == "R") |>
    mutate(across(any_of(integer_columns), function(x) suppressWarnings(as.integer(x))),
           across(any_of(double_columns), function(x) suppressWarnings(as.numeric(x))),
           game_date = as.Date(game_date))
}

season_dates <- function(year) {
  start <- as.Date(if (year == 2020) "2020-07-20" else paste0(year, "-03-15"))
  end   <- min(as.Date(paste0(year, "-10-10")), Sys.Date() - 1)
  if (end < start) return(as.Date(character()))
  seq(start, end, by = "day")
}

# Savant cuts a search off at about 25,000 pitches, so a chunk that comes back
# that big is re-downloaded one day at a time
savant_cap <- 24000

download_statcast_extra <- function(years = 2015:2026, days_per_chunk = 3, pause = 2) {
  for (year in years) {
    dates  <- season_dates(year)
    starts <- dates[seq(1, length(dates), by = days_per_chunk)]
    folder <- file.path(extra_root, "statcast_extra", year)
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    todo <- starts[!file.exists(file.path(folder, paste0(starts, ".rds")))]
    message(sprintf("Statcast %d: %d of %d chunks to go", year, length(todo), length(starts)))
    for (i in seq_along(todo)) {
      from <- todo[i]
      to   <- min(from + days_per_chunk - 1, max(dates))
      chunk <- parse_savant(fetch(savant_url(from, to)))
      if (!is.null(chunk) && nrow(chunk) >= savant_cap) {
        message("    big chunk; getting those days one at a time")
        days <- map(seq(from, to, by = "day"), function(d) parse_savant(fetch(savant_url(d, d))))
        chunk <- if (any(map_lgl(days, is.null))) NULL else bind_rows(days)
      }
      if (is.null(chunk)) {
        message(sprintf("  [%d/%d] %s to %s: skipped, will retry next run", i, length(todo), from, to))
      } else {
        saveRDS(chunk, file.path(folder, paste0(from, ".rds")))
        message(sprintf("  [%d/%d] %s to %s: %s pitches", i, length(todo), from, to,
                        format(nrow(chunk), big.mark = ",")))
      }
      Sys.sleep(pause)
    }
  }
}

#' Stack a season's extra Statcast chunks
read_statcast_extra <- function(year) {
  files <- list.files(file.path(extra_root, "statcast_extra", year), pattern = "\\.rds$",
                      full.names = TRUE)
  bind_rows(map(files, readRDS)) |> distinct(game_pk, at_bat_number, pitch_number, .keep_all = TRUE)
}


# ---- 2. MLB game logs ------------------------------------------------------------

# Every pitcher who threw a pitch that season, from your existing season files
pitchers_in <- function(year) {
  file <- file.path(lab_data, paste0("statcast_", year, ".rds"))
  if (!file.exists(file)) return(integer())
  unique(readRDS(file)$pitcher)
}

parse_game_log <- function(json, pitcher, year) {
  splits <- json$stats$splits
  if (is.null(splits) || length(splits) == 0 || is.null(splits[[1]]) || NROW(splits[[1]]) == 0) {
    return(tibble(pitcher = integer(), game_year = integer()))
  }
  s <- as_tibble(splits[[1]])
  pick <- function(col, f = identity) if (col %in% names(s)) f(s[[col]]) else NA
  tibble(
    pitcher = as.integer(pitcher), game_year = as.integer(year),
    game_date = as.Date(pick("date")), game_pk = as.integer(pick("game.gamePk")),
    is_home = as.logical(pick("isHome")),
    team = pick("team.name"), team_id = as.integer(pick("team.id")),
    opponent = pick("opponent.name"), opponent_id = as.integer(pick("opponent.id")),
    games_started = as.integer(pick("stat.gamesStarted")),
    outs = as.integer(pick("stat.outs")),
    innings = as.integer(pick("stat.outs")) / 3,
    batters_faced = as.integer(pick("stat.battersFaced")),
    pitches = as.integer(pick("stat.numberOfPitches")),
    runs = as.integer(pick("stat.runs")), earned_runs = as.integer(pick("stat.earnedRuns")),
    hits = as.integer(pick("stat.hits")), home_runs = as.integer(pick("stat.homeRuns")),
    strikeouts = as.integer(pick("stat.strikeOuts")), walks = as.integer(pick("stat.baseOnBalls")),
    hit_batters = as.integer(pick("stat.hitByPitch"))
  )
}

download_game_logs <- function(years = 2015:2026, pause = 0.1) {
  for (year in years) {
    folder <- file.path(extra_root, "mlb", "game_logs", year)
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    ids <- pitchers_in(year)
    todo <- ids[!file.exists(file.path(folder, paste0(ids, ".rds")))]
    message(sprintf("Game logs %d: %d of %d pitchers to go", year, length(todo), length(ids)))
    for (i in seq_along(todo)) {
      id <- todo[i]
      url <- paste0("https://statsapi.mlb.com/api/v1/people/", id,
                    "/stats?stats=gameLog&group=pitching&gameType=R&season=", year)
      json <- fetch_json(url)
      if (!is.null(json)) saveRDS(parse_game_log(json, id, year), file.path(folder, paste0(id, ".rds")))
      if (i %% 100 == 0) message(sprintf("  %d/%d", i, length(todo)))
      Sys.sleep(pause)
    }
  }
}

read_game_logs <- function(year) {
  files <- list.files(file.path(extra_root, "mlb", "game_logs", year), pattern = "\\.rds$",
                      full.names = TRUE)
  bind_rows(map(files, readRDS))
}


# ---- 3. Transactions (injured list) ------------------------------------------------

parse_transactions <- function(json, year) {
  t <- json$transactions
  if (is.null(t) || NROW(t) == 0) return(tibble())
  t <- as_tibble(t)
  pick <- function(col) if (col %in% names(t)) t[[col]] else NA
  tibble(
    year = as.integer(year), player = as.integer(pick("person.id")),
    name = pick("person.fullName"), date = as.Date(pick("date")),
    effective_date = as.Date(pick("effectiveDate")), type = pick("typeCode"),
    type_description = pick("typeDesc"), description = pick("description"),
    team = pick("toTeam.name")
  ) |>
    mutate(injured_list = str_detect(str_to_lower(description), "injured list|disabled list"))
}

download_transactions <- function(years = 2015:2026) {
  folder <- file.path(extra_root, "mlb", "transactions")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (year in years) {
    file <- file.path(folder, paste0(year, ".rds"))
    if (file.exists(file) && year < as.integer(format(Sys.Date(), "%Y"))) next
    url <- paste0("https://statsapi.mlb.com/api/v1/transactions?sportId=1",
                  "&startDate=", year, "-01-01&endDate=", year, "-12-31")
    json <- fetch_json(url)
    if (is.null(json)) { message("Transactions ", year, ": skipped, will retry next run"); next }
    tx <- parse_transactions(json, year)
    saveRDS(tx, file)
    message(sprintf("Transactions %d: %s (%s injured-list moves)", year,
                    format(nrow(tx), big.mark = ","), format(sum(tx$injured_list, na.rm = TRUE), big.mark = ",")))
  }
}


# ---- 4. Ballparks: which stadium each game was really played in ------------------
# Team codes don't always mean one park: the A's moved to Sacramento (2025),
# the Rays played 2025 in Tampa after the hurricane, the Blue Jays played
# 2020-21 in Buffalo and Dunedin, and some games are at neutral sites.

parse_schedule <- function(json, year) {
  dates <- json$dates
  if (is.null(dates) || NROW(dates) == 0) return(tibble())
  games <- bind_rows(dates$games)
  pick <- function(col) if (col %in% names(games)) games[[col]] else NA
  tibble(
    game_year = as.integer(year), game_pk = as.integer(pick("gamePk")),
    game_date = as.Date(substr(pick("officialDate"), 1, 10)),
    venue_id = as.integer(pick("venue.id")), venue = pick("venue.name"),
    home_team_id = as.integer(pick("teams.home.team.id")), home_team_name = pick("teams.home.team.name"),
    away_team_id = as.integer(pick("teams.away.team.id")), away_team_name = pick("teams.away.team.name"),
    status = pick("status.detailedState"), double_header = pick("doubleHeader"),
    day_night = pick("dayNight")
  ) |> distinct(game_pk, .keep_all = TRUE)
}

download_venues <- function(years = 2015:2026) {
  folder <- file.path(extra_root, "mlb", "schedule")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (year in years) {
    file <- file.path(folder, paste0(year, ".rds"))
    if (file.exists(file) && year < as.integer(format(Sys.Date(), "%Y"))) next
    json <- fetch_json(paste0("https://statsapi.mlb.com/api/v1/schedule?sportId=1&gameType=R&season=", year))
    if (is.null(json)) { message("Schedule ", year, ": skipped, will retry next run"); next }
    s <- parse_schedule(json, year)
    saveRDS(s, file)
    message(sprintf("Schedule %d: %s games at %d ballparks", year, format(nrow(s), big.mark = ","),
                    n_distinct(s$venue_id)))
  }
}


# ---- 5. Daily active rosters: who was available each game day ---------------------
# One request per team per game date (~34,000 for 2020-2026). Saved one file
# per team-season, so a stopped run picks up at the next unfinished team.

parse_roster <- function(json, team_id, date) {
  r <- json$roster
  if (is.null(r) || NROW(r) == 0) return(tibble())
  r <- as_tibble(r)
  pick <- function(col) if (col %in% names(r)) r[[col]] else NA
  tibble(
    date = as.Date(date), team_id = as.integer(team_id),
    player = as.integer(pick("person.id")), name = pick("person.fullName"),
    position = pick("position.abbreviation"), position_type = pick("position.type"),
    status = pick("status.code")
  )
}

download_rosters <- function(years = 2020:2026, pause = 0.05) {
  folder <- file.path(extra_root, "mlb", "rosters")
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  for (year in years) {
    sched_file <- file.path(extra_root, "mlb", "schedule", paste0(year, ".rds"))
    if (!file.exists(sched_file)) { message("Run download_venues() first (", year, ")"); next }
    s <- readRDS(sched_file)
    team_dates <- bind_rows(
      s |> transmute(team_id = home_team_id, date = game_date),
      s |> transmute(team_id = away_team_id, date = game_date)
    ) |> filter(!is.na(team_id), !is.na(date)) |> distinct()
    teams <- sort(unique(team_dates$team_id))
    todo <- teams[!file.exists(file.path(folder, paste0(year, "_", teams, ".rds")))]
    message(sprintf("Rosters %d: %d of %d teams to go", year, length(todo), length(teams)))
    for (tm in todo) {
      dates <- sort(team_dates$date[team_dates$team_id == tm])
      got <- map(dates, function(d) {
        url <- paste0("https://statsapi.mlb.com/api/v1/teams/", tm, "/roster?rosterType=active&date=", d)
        json <- fetch_json(url)
        Sys.sleep(pause)
        if (is.null(json)) NULL else parse_roster(json, tm, d)
      })
      missing <- sum(map_lgl(got, is.null))
      if (missing > 0) {
        message(sprintf("  team %d: %d dates failed; will retry next run", tm, missing))
        next
      }
      saveRDS(bind_rows(got), file.path(folder, paste0(year, "_", tm, ".rds")))
      message(sprintf("  team %d: %d game days", tm, length(dates)))
    }
  }
}


# ---- Everything ------------------------------------------------------------------

download_everything <- function(years = 2015:2026) {
  started <- Sys.time()
  message("== Transactions ==");  download_transactions(years)
  message("== Ballparks ==");     download_venues(years)
  message("== Game logs ==");     download_game_logs(years)
  message("== Statcast extras (the slow part) =="); download_statcast_extra(years)
  message(sprintf("\nDone in %.1f hours. Anything skipped gets retried if you run it again.",
                  as.numeric(difftime(Sys.time(), started, units = "hours"))))
  download_status(years)
}

# What's downloaded so far
download_status <- function(years = 2015:2026) {
  map(years, function(year) {
    chunks <- length(season_dates(year)[seq(1, length(season_dates(year)), by = 3)])
    tibble(
      year = year,
      statcast_chunks = sprintf("%d / %d", length(list.files(file.path(extra_root, "statcast_extra", year), "\\.rds$")), chunks),
      game_log_pitchers = length(list.files(file.path(extra_root, "mlb", "game_logs", year), "\\.rds$")),
      transactions = file.exists(file.path(extra_root, "mlb", "transactions", paste0(year, ".rds")))
    )
  }) |> bind_rows() |> print()
  invisible(NULL)
}
