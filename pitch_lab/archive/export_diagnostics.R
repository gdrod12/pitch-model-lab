# Export a small pitcher-season file for diagnosing why Pitching+ predicts
# next-season ERA- better than our grades.
#
#   source("export_diagnostics.R")
#
# Writes extra_data/diagnostics_pitcher_seasons.csv (one row per
# pitcher-season, a few MB): every 2020-2026 run's grade and its breakdown by
# component (swing, called strike, whiff, contact, xwOBA), expected vs actual
# rates, plus pitcher context from the pitches (zone rate, velocity, mix...).

source("lab.R")

runs <- c(
  full   = "all_seasons_20_folds",          # current full model
  blind  = "all_seasons_20_folds_blind",    # no-location model
  full_z = "all_seasons_20_folds_edges_z",  # current + raw plate_z
  in_sample = "all_seasons_in_sample"       # diagnostic: no pitcher folds
)
runs <- runs[map_lgl(runs, function(name) run_is_complete(run_id_for(name, "quick")))]
message("Exporting: ", paste(runs, collapse = ", "))

# ---- Each run's grade and component breakdown --------------------------------
breakdowns <- imap(runs, function(name, tag) {
  rating_breakdown(name, min_pitches = 100) |>
    select(-player_name, -pitches) |>
    rename_with(function(col) paste0(tag, "__", col), -c(game_year, pitcher))
}) |>
  reduce(full_join, by = c("game_year", "pitcher"))

# ---- Pitcher context, straight from the pitches ------------------------------
pitches <- load_run(resolve_run(runs[[1]]))$predictions

context <- pitches |>
  mutate(
    in_zone      = abs(plate_x) <= 17 / 24 + 0.121 & plate_z_norm >= 0 & plate_z_norm <= 1,
    first_pitch  = balls == 0 & strikes == 0,
    is_fastball  = pitch_type %in% c("FF", "SI"),
    is_breaking  = pitch_type %in% c("SL", "ST", "SV", "CU", "KC", "CS"),
    is_offspeed  = pitch_type %in% c("CH", "FS", "FO", "SC")
  ) |>
  summarise(
    pitches          = n(),
    player_name      = first(player_name),
    zone_rate        = mean(in_zone, na.rm = TRUE),
    chase_rate       = mean(swing[!in_zone], na.rm = TRUE),
    zone_swing_rate  = mean(swing[in_zone], na.rm = TRUE),
    first_pitch_zone = mean(in_zone[first_pitch], na.rm = TRUE),
    fastball_velo    = mean(release_speed[is_fastball], na.rm = TRUE),
    fastball_ivb     = mean(ivb[pitch_type == "FF"], na.rm = TRUE),
    extension        = mean(release_extension, na.rm = TRUE),
    arm_angle        = mean(arm_angle, na.rm = TRUE),
    fastball_share   = mean(is_fastball),
    breaking_share   = mean(is_breaking),
    offspeed_share   = mean(is_offspeed),
    pitch_types_5pct = sum(table(pitch_type) / n() >= 0.05),
    run_value_actual = -100 * mean(delta_run_exp, na.rm = TRUE),
    run_value_xrv    = -100 * mean(xrv, na.rm = TRUE),
    .by = c(game_year, pitcher)
  )

diagnostics <- context |>
  left_join(breakdowns, by = c("game_year", "pitcher"))

out_file <- file.path(lab$extra_folder, "diagnostics_pitcher_seasons.csv")
write_csv(diagnostics, out_file)
message("Wrote ", out_file, ": ", nrow(diagnostics), " pitcher-seasons, ",
        ncol(diagnostics), " columns")
