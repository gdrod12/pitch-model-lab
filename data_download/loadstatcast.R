# Statcast pitch quality model: download and build the data, one day at a time
# ============================================================================
#
# WHAT THIS SCRIPT DOES
#
#   For every season you list, it goes day by day:
#     1. Download that day's pitches from Baseball Savant
#     2. Clean them and keep only the columns the model needs
#     3. Save the day to its own small file right away
#
#   Then, once every day of a season is saved, it stacks the days into one
#   season file and adds each pitcher's fastball comparisons.
#
# WHAT HAPPENS WHEN SOMETHING GOES WRONG
#
#   There are two very different kinds of problems, and the script treats
#   them differently:
#
#   * CONNECTION problems: your wifi drops, or Baseball Savant is down or
#     busy. Nothing is wrong with the data; we just can't reach it right now.
#     -> The script PAUSES, waits, and tries the SAME day again, over and
#        over, until the connection comes back. Then it carries on.
#
#   * DATA problems: we reached Savant fine, but what came back is broken
#     (an error page instead of a spreadsheet, values that won't read, etc.).
#     Waiting won't fix that.
#     -> The script FLAGS the day in a log file, SKIPS it, and moves on to
#        the next day.
#
# STOPPING AND STARTING AGAIN
#
#   Every finished day is already saved, so you can stop the script at any
#   time (press Esc or the red stop sign in RStudio). When you run it again,
#   it skips every day that's already saved and picks up where it left off.
#   Flagged days were NOT saved, so they get tried again on the next run.

library(tidyverse)


# ---- Settings you might change ----------------------------------------------

seasons  <- 2015:2026

days_folder  <- "statcast_days"             # one small file per day goes here
flag_log     <- "statcast_flagged_days.csv" # list of days with data problems

pause_between_days <- 1     # seconds to wait between downloads (be polite)
first_wait         <- 30    # seconds to wait after the first connection failure
longest_wait       <- 600   # never wait longer than this (10 minutes) between tries


# ---- Columns to read from Savant (everything else is never loaded) ----------

statcast_cols <- cols_only(
  # IDs and context
  game_pk = col_integer(), game_date = col_date(), game_year = col_integer(),
  game_type = col_character(), pitcher = col_integer(),
  player_name = col_character(), batter = col_integer(),
  at_bat_number = col_integer(), pitch_number = col_integer(),
  pitch_type = col_character(), p_throws = col_character(),
  stand = col_character(), home_team = col_character(),
  # Pitch characteristics
  release_speed = col_double(), release_spin_rate = col_double(),
  spin_axis = col_double(), pfx_x = col_double(), pfx_z = col_double(),
  release_pos_x = col_double(), release_pos_z = col_double(),
  release_extension = col_double(), arm_angle = col_double(),
  vx0 = col_double(), vy0 = col_double(), vz0 = col_double(),
  ax = col_double(), ay = col_double(), az = col_double(),
  # Location and count
  plate_x = col_double(), plate_z = col_double(),
  sz_top = col_double(), sz_bot = col_double(),
  balls = col_integer(), strikes = col_integer(),
  n_thruorder_pitcher = col_integer(),
  # Outcomes
  description = col_character(), delta_run_exp = col_double(),
  estimated_woba_using_speedangle = col_double()
)


# ---- Columns kept in the final data ------------------------------------------

id_vars <- c(
  "game_pk", "game_date", "game_year", "pitcher", "player_name", "batter",
  "at_bat_number", "pitch_number", "pitch_type", "pitch_group",
  "p_throws", "stand", "home_team"
)

stuff_vars <- c(
  "release_speed", "ivb", "hb", "release_spin_rate", "spin_axis",
  "spin_per_mph", "release_pos_x", "release_pos_z", "release_extension",
  "arm_angle", "vaa", "haa"
)

# Added once the whole season is in
fb_diff_vars <- c("velo_diff", "hb_diff", "ivb_diff", "axis_diff")

location_vars <- c(
  "plate_x", "plate_z", "plate_z_norm", "sz_top", "sz_bot",
  "balls", "strikes", "n_thruorder_pitcher"
)

target_vars <- c(
  "description", "swing", "whiff", "called_strike", "in_play",
  "delta_run_exp",                       # run value (batter's perspective)
  "estimated_woba_using_speedangle"      # xwOBA on contact
)


# ============================================================================
# PART 1: SMALL HELPER FUNCTIONS
# ============================================================================

# Which dates to download for a season
season_dates <- function(year) {
  # Wide enough to catch early international openers and late finales.
  # Spring training and playoff games get filtered out later.
  start <- as.Date(paste0(year, "-03-15"))
  end   <- as.Date(paste0(year, "-10-10"))
  
  # 2020 was a 60-game season that started in late July
  if (year == 2020) {
    start <- as.Date("2020-07-20")
  }
  
  # If the season is still going on, stop at yesterday
  end <- min(end, Sys.Date() - 1)
  
  if (end < start) {
    return(as.Date(character()))   # no dates at all
  }
  seq(start, end, by = "day")
}

# Where a day's file lives, e.g. "statcast_days/2025/2025-04-01.rds"
day_file <- function(date) {
  file.path(days_folder, format(date, "%Y"), paste0(date, ".rds"))
}

# Where a full season's file lives, e.g. "statcast_2025.rds"
season_file <- function(year) {
  paste0("statcast_", year, ".rds")
}

# The web address for one day of Statcast data
savant_url <- function(date) {
  paste0(
    "https://baseballsavant.mlb.com/statcast_search/csv?",
    "all=true&type=details&player_type=pitcher",
    "&game_date_gt=", date, "&game_date_lt=", date
  )
}

# Is this computer connected to the internet at all?
internet_is_up <- function() {
  curl::has_internet()
}

# Ask Savant for the file. This either returns a "response" (Savant answered,
# even if the answer is an error code) or stops with an error (we couldn't
# reach Savant at all). Gives up on any single attempt after 5 minutes.
download_from_savant <- function(url) {
  curl::curl_fetch_memory(
    url,
    handle = curl::new_handle(connecttimeout = 30, timeout = 300)
  )
}

# Every attempt to get a day ends in one of four ways. This little function
# packages up the outcome so the rest of the code can check it easily.
#   status is one of: "ok", "no_games", "connection_problem", "data_problem"
day_result <- function(status, data = NULL, message = "") {
  list(status = status, data = data, message = message)
}

# Older seasons don't have some columns (e.g. arm_angle). Add any missing
# ones as empty (NA) so every day has the same columns and stacks cleanly.
add_missing_columns <- function(day) {
  missing <- setdiff(names(statcast_cols$cols), names(day))
  day[missing] <- NA
  day
}


# ============================================================================
# PART 2: CLEAN ONE DAY OF PITCHES
# ============================================================================

process_day <- function(day) {
  day |>
    filter(
      game_type == "R",                       # regular season only
      #!str_detect(description, "bunt"),       drop bunt attempts, null for now
      !is.na(release_speed), !is.na(pfx_x), !is.na(plate_x)
    ) |>
    mutate(
      # Pitch families
      pitch_group = case_when(
        pitch_type %in% c("FF", "SI", "FC")                   ~ "fastball",
        pitch_type %in% c("SL", "ST", "SV", "CU", "KC", "CS") ~ "breaking",
        pitch_type %in% c("CH", "FS", "FO", "SC")             ~ "offspeed",
        .default = NA_character_                 # KN, EP, PO, FA, etc.
      ),
      
      # Approach angles at the front of the plate
      vy_f = -sqrt(vy0^2 - 2 * ay * (50 - 17 / 12)),
      t_f  = (vy_f - vy0) / ay,
      vaa  = -atan((vz0 + az * t_f) / vy_f) * 180 / pi,
      haa  = -atan((vx0 + ax * t_f) / vy_f) * 180 / pi,
      
      # Movement in inches (pfx is in feet, gravity removed)
      hb  = pfx_x * 12,
      ivb = pfx_z * 12,
      
      # Mirror lefties so one model covers both arms
      is_lhp        = p_throws == "L",
      release_pos_x = if_else(is_lhp, -release_pos_x, release_pos_x),
      hb            = if_else(is_lhp, -hb, hb),
      haa           = if_else(is_lhp, -haa, haa),
      spin_axis     = if_else(is_lhp, 360 - spin_axis, spin_axis),
      
      # Extra stuff features
      spin_per_mph = release_spin_rate / release_speed,
      
      # Pitch height relative to the batter's zone (0 = bottom, 1 = top)
      plate_z_norm = (plate_z - sz_bot) / (sz_top - sz_bot),
      
      # Outcome targets
      swing = description %in% c("swinging_strike", "swinging_strike_blocked",
                                 "foul", "foul_tip", "hit_into_play"),
      whiff = description %in% c("swinging_strike", "swinging_strike_blocked"),
      called_strike = description == "called_strike",
      in_play       = description == "hit_into_play"
    ) |>
    filter(!is.na(pitch_group)) |>
    select(all_of(c(id_vars, stuff_vars, location_vars, target_vars)))
}


# ============================================================================
# PART 3: TRY TO GET ONE DAY, AND FIGURE OUT WHAT WENT WRONG IF IT FAILS
# ============================================================================

try_one_day <- function(date) {
  
  # --- Step 1: try to reach Savant ------------------------------------------
  # tryCatch() runs the code, and if it crashes, runs the "error" part
  # instead of stopping the whole script.
  response <- tryCatch(
    download_from_savant(savant_url(date)),
    error = function(e) NULL       # NULL means "we couldn't reach Savant"
  )
  
  if (is.null(response)) {
    # We couldn't reach Savant. Is it our wifi, or is it Savant?
    if (internet_is_up()) {
      reason <- "Baseball Savant isn't responding"
    } else {
      reason <- "your internet connection is down"
    }
    return(day_result("connection_problem", message = reason))
  }
  
  # --- Step 2: Savant answered. Did it say "OK"? -----------------------------
  # Web servers answer with a status code: 200 means OK. 429 means "too many
  # requests, slow down" and 500-599 mean "the server is having trouble".
  # Those are temporary, so we treat them like a connection problem and wait.
  code <- response$status_code
  
  if (code == 429 || code >= 500) {
    return(day_result("connection_problem",
                      message = paste0("Savant is busy or down (code ", code, ")")))
  }
  if (code != 200) {
    return(day_result("data_problem",
                      message = paste0("Savant refused the request (code ", code, ")")))
  }
  
  # --- Step 3: look at what came back ---------------------------------------
  # Save the download to a temporary file so readr can read it
  temp_csv <- tempfile(fileext = ".csv")
  writeBin(response$content, temp_csv)
  
  # Nothing at all came back: no games that day
  if (file.size(temp_csv) == 0) {
    return(day_result("no_games", data = tibble()))
  }
  
  # A real Statcast file starts with a header row that includes "pitch_type".
  # If it doesn't, Savant sent something else (like an error web page).
  first_line <- read_lines(temp_csv, n_max = 1)
  if (!str_detect(first_line, "pitch_type")) {
    return(day_result("data_problem",
                      message = "Savant sent back something that isn't a Statcast file"))
  }
  
  # --- Step 4: read and clean the pitches -----------------------------------
  # suppressWarnings() hides readr's note about columns older seasons don't
  # have (we add those back ourselves). Real reading errors are checked next.
  pitches <- tryCatch(
    {
      raw_day <- suppressWarnings(read_csv(temp_csv, col_types = statcast_cols,
                                           progress = FALSE))
      
      # problems() lists any values readr couldn't read (e.g. text where a
      # number should be). If there are any, the file is damaged.
      if (nrow(problems(raw_day)) > 0) {
        stop(nrow(problems(raw_day)), " values could not be read")
      }
      
      raw_day |>
        add_missing_columns() |>
        process_day()
    },
    error = function(e) conditionMessage(e)   # keep the error text
  )
  
  # If reading or cleaning crashed, pitches is the error text, not a table
  if (is.character(pitches)) {
    return(day_result("data_problem", message = pitches))
  }
  
  # --- Step 5: success -------------------------------------------------------
  # Zero pitches is normal: an off day, or only spring training games
  if (nrow(pitches) == 0) {
    return(day_result("no_games", data = pitches))
  }
  day_result("ok", data = pitches)
}


# ============================================================================
# PART 4: KEEP TRYING THROUGH CONNECTION PROBLEMS
# ============================================================================
# If the problem is the connection, wait and try the same day again. Each
# wait is twice as long as the last (30s, 1 min, 2 min, ...) up to 10 minutes,
# so we don't hammer Savant while it's down. Any other outcome is returned.

get_day_patiently <- function(date) {
  wait <- first_wait
  
  repeat {
    result <- try_one_day(date)
    
    if (result$status != "connection_problem") {
      return(result)
    }
    
    message(sprintf("  %s: %s. Waiting %d seconds, then trying again...",
                    date, result$message, wait))
    Sys.sleep(wait)
    wait <- min(wait * 2, longest_wait)
  }
}


# ============================================================================
# PART 5: FLAG A DAY WITH A DATA PROBLEM
# ============================================================================
# Adds one row to the flag log (and creates the log the first time).

flag_day <- function(date, problem) {
  new_row <- tibble(
    date      = date,
    problem   = problem,
    flagged_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  write_csv(new_row, flag_log, append = file.exists(flag_log))
}

# Show flagged days that still haven't been downloaded successfully
show_flagged_days <- function() {
  if (!file.exists(flag_log)) {
    message("No days have been flagged.")
    return(invisible(tibble()))
  }
  read_csv(flag_log, show_col_types = FALSE) |>
    mutate(fixed_since = file.exists(day_file(date))) |>
    filter(!fixed_since) |>
    distinct(date, .keep_all = TRUE)
}


# ============================================================================
# PART 6: DOWNLOAD A WHOLE SEASON, SAVING EACH DAY AS IT GOES
# ============================================================================

download_season <- function(year) {
  dates <- season_dates(year)
  dir.create(file.path(days_folder, year), recursive = TRUE, showWarnings = FALSE)
  
  for (i in seq_along(dates)) {
    date     <- dates[i]
    progress <- sprintf("[%d  %d/%d]", year, i, length(dates))
    
    # Already saved on an earlier run? Skip it.
    if (file.exists(day_file(date))) {
      next
    }
    
    result <- get_day_patiently(date)
    
    if (result$status == "data_problem") {
      # Don't save anything, so the next run tries this day again
      flag_day(date, result$message)
      message(progress, " ", date, ": FLAGGED (", result$message, "), skipping")
    } else {
      # "ok" or "no_games": save it. An empty file for an off day means
      # "checked, nothing there", so it isn't downloaded again next time.
      saveRDS(result$data, day_file(date))
      message(progress, " ", date, ": ", nrow(result$data), " pitches saved")
    }
    
    Sys.sleep(pause_between_days)
  }
}


# ============================================================================
# PART 7: STACK THE SAVED DAYS INTO ONE SEASON
# ============================================================================

# Each pitcher's most-thrown fastball, and how every pitch differs from it
add_fastball_diffs <- function(pitches) {
  
  primary_fb <- pitches |>
    filter(pitch_group == "fastball") |>
    count(pitcher, game_year, pitch_type) |>
    slice_max(n, n = 1, by = c(pitcher, game_year), with_ties = FALSE) |>
    select(pitcher, game_year, fb_type = pitch_type)
  
  fb_avgs <- pitches |>
    semi_join(primary_fb,
              by = join_by(pitcher, game_year, pitch_type == fb_type)) |>
    summarise(
      fb_velo = mean(release_speed, na.rm = TRUE),
      fb_hb   = mean(hb, na.rm = TRUE),
      fb_ivb  = mean(ivb, na.rm = TRUE),
      fb_axis = mean(spin_axis, na.rm = TRUE),
      .by = c(pitcher, game_year)
    )
  
  # Pitchers with no fastball get NA differences (XGBoost handles NA)
  pitches |>
    left_join(fb_avgs, by = c("pitcher", "game_year")) |>
    mutate(
      velo_diff = release_speed - fb_velo,
      hb_diff   = hb - fb_hb,
      ivb_diff  = ivb - fb_ivb,
      # wrapped to -180..180 so 350 vs 10 degrees is a 20 degree gap
      axis_diff = ((spin_axis - fb_axis + 180) %% 360) - 180
    ) |>
    select(all_of(c(id_vars, stuff_vars, fb_diff_vars,
                    location_vars, target_vars)))
}

build_season_file <- function(year) {
  dates   <- season_dates(year)
  missing <- dates[!file.exists(day_file(dates))]
  
  # Warn (but keep going) if some days are still missing, e.g. flagged days
  if (length(missing) > 0) {
    message(year, ": ", length(missing), " day(s) not downloaded yet: ",
            paste(head(missing, 5), collapse = ", "),
            if (length(missing) > 5) ", ..." else "")
  }
  
  season_data <- dates[file.exists(day_file(dates))] |>
    day_file() |>
    map(readRDS) |>
    # Off days are saved as empty tables (so they aren't downloaded again).
    # Leave them out here: they have no pitches, and their empty columns
    # don't have the right types, which would stop the days stacking.
    keep(function(day) nrow(day) > 0) |>
    list_rbind()
  
  if (nrow(season_data) == 0) {
    message(year, ": no pitches found, nothing saved")
    return(invisible(NULL))
  }
  
  season_data <- add_fastball_diffs(season_data)
  saveRDS(season_data, season_file(year))
  message(year, ": saved ", format(nrow(season_data), big.mark = ","),
          " pitches to ", season_file(year))
}


# ============================================================================
# PART 8: RUN IT
# ============================================================================
# About 210 downloads per season (about 80 for 2020), roughly 10-15 minutes
# each the first time. Re-runs skip saved days, so they're fast.

for (season in seasons) {
  message("\n===== ", season, " =====")
  download_season(season)
  build_season_file(season)
}

# Any days that still need attention?
show_flagged_days()

# Pitches per season
tibble(season = seasons, file = season_file(seasons)) |>
  filter(file.exists(file)) |>
  mutate(pitches = map_int(file, function(f) nrow(readRDS(f))))


# ============================================================================
# TRAIN / TEST SPLIT: run after the seasons have been built
# ============================================================================
# All 12 seasons together is roughly 8 million pitches and a few GB of RAM.
# Load only the seasons you need for a given model.

model_seasons <- 2015:2026

season_data <- model_seasons |>
  season_file() |>
  keep(file.exists) |>
  map(readRDS) |>
  list_rbind()

# Split by pitcher, not by pitch, so the model can't memorize individual
# pitchers. A test pitcher is held out in every season he appears in.
set.seed(42)
test_pitchers <- season_data |>
  distinct(pitcher) |>
  slice_sample(prop = 0.2)

train <- season_data |> anti_join(test_pitchers, by = "pitcher")
test  <- season_data |> semi_join(test_pitchers, by = "pitcher")