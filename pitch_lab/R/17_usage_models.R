# ============================================================================
# 17  USAGE MODELS: who pitches today, how much, and how many runs
# ============================================================================
# For every pitcher on today's roster (from 16_usage.R):
#
#   chance he pitches     starters: 1 (they're announced); relievers: an
#                         XGBoost model on fatigue, usage, role and team
#                         context
#   innings if he pitches one model for starters and relievers together
#   batters if he pitches same, for the run value below
#   expected innings      chance x innings if he pitches
#   expected run value    chance x batters if he pitches x his run value
#                         forecast per batter: the full XGBoost model from
#                         15_forecast_models.R, run for every pitcher-day
#                         (run_day_forecasts())
#
# Starters' innings two ways, compared: the usage model's own, and the full
# outing model's innings forecast for that day.
#
# Scaling comes last, after every prediction: each team's relievers are
# scaled so they add up to its expected bullpen innings that day (the team's
# usual total innings minus the starter's forecast). Expected innings,
# batters and run value are kept both as predicted and scaled.
#
# Tested like everything else: each season 2022-2026 predicted only from the
# seasons before it.
#
#   run_day_forecasts()   the full model's run value (and starters' innings)
#                         forecast for every pitcher-day; needs
#                         build_day_inputs() from 14
#   run_usage_models()    fits and saves the predictions
#   usage_scoreboard()    scores, starters and relievers separately, plus a
#                         calibration table for "chance he pitches"
#   usage_today(team, date)  one team's day, pitcher by pitcher

usage_model_settings <- list(
  test_seasons = 2022:2026,
  xgb = list(eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8, min_child_weight = 1)
)

usage_inputs <- c(
  "is_starter", "is_home", "doubleheader", "game_of_day", "pitched_earlier_today", "days_since_opening",
  # fatigue
  "days_since_last", "pitched_yesterday", "consecutive_days", "pitches_last1", "pitches_last3",
  "pitches_last7", "apps_last14",
  # usage this season / last season
  "roster_games_so_far", "apps_so_far", "season_app_rate",
  "ts_apps", "ts_starts", "ts_relief_ip_per_app", "ts_avg_entry_li", "ts_high_lev_share", "ts_avg_entry_inning",
  "ls_apps", "ls_starts", "ls_relief_ip_per_app", "ls_avg_entry_li", "ls_high_lev_share", "ls_avg_entry_inning",
  # team context
  "starter_recent_ip", "bullpen_ip_last1", "bullpen_ip_last3", "roster_pitchers",
  # quality: the full model's run value forecast for him that day
  "rs_forecast"
)

# The full outing model (15_forecast_models.R), run for every pitcher-day:
# run value per batter for everyone, innings for listed starters. Trained on
# real outings from the seasons before, separately for starts and relief.
run_day_forecasts <- function() {
  x <- load_forecast_inputs()
  days <- readRDS(forecast_file("day_inputs.rds"))
  inputs <- full_inputs(names(x))
  missing <- setdiff(inputs, names(days))
  if (length(missing) > 0) stop("day_inputs.rds lacks: ", paste(missing, collapse = ", "),
                                ". Rebuild it with build_day_inputs().", call. = FALSE)
  file <- forecast_file(file.path("usage", "day_forecasts.rds"))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  done <- if (file.exists(file)) readRDS(file) else tibble()
  # every season with earlier outings to learn from (so the usage model's
  # training seasons have the forecast too, not just its test seasons)
  for (s in sort(unique(days$season[days$season > min(x$season)]))) {
    if (nrow(done) && any(done$season == s)) next
    message("Day forecasts for ", s, " ...")
    out <- list()
    for (r in c("start", "relief")) {
      train <- x[x$role == r & x$season < s, ]
      test <- days[days$role == r & days$season == s, ]
      if (nrow(test) == 0) next
      rs_m <- xgb_fit(train, inputs, "y_rs_per_bf", "w_bf")
      piece <- test |> select(season, pitcher, game_pk) |>
        mutate(rs_forecast = xgb_predict(rs_m, test, inputs))
      if (r == "start") {
        ip_m <- xgb_fit(train, inputs, "y_innings")
        piece$ip_forecast_outing_model <- pmax(0, xgb_predict(ip_m, test, inputs))
      }
      out[[r]] <- piece
    }
    done <- bind_rows(done, bind_rows(out))
    saveRDS(done, file)
  }
  invisible(done)
}

usage_fit <- function(train, y, objective, w = NULL) {
  set.seed(1)
  hold <- train$pitcher %in% sample(unique(train$pitcher), ceiling(0.15 * length(unique(train$pitcher))))
  inputs <- intersect(usage_inputs, names(train))
  dm <- function(i) xgb.DMatrix(as.matrix(train[i, inputs]), label = train[[y]][i],
                                weight = if (is.null(w)) NULL else train[[w]][i],
                                missing = NA, nthread = lab$n_threads)
  m <- xgb.train(params = c(list(objective = objective, nthread = lab$n_threads, seed = 1), usage_model_settings$xgb),
                 data = dm(!hold), nrounds = 5000, evals = list(stopping = dm(hold)),
                 early_stopping_rounds = 50, verbose = 0)
  list(model = m, inputs = inputs)
}
usage_predict <- function(fit, df) {
  predict(fit$model, xgb.DMatrix(as.matrix(df[, fit$inputs]), missing = NA, nthread = lab$n_threads))
}

run_usage_models <- function() {
  fc_file <- forecast_file(file.path("usage", "day_forecasts.rds"))
  if (!file.exists(fc_file)) stop("Run build_day_inputs() and run_day_forecasts() first.", call. = FALSE)
  d <- readRDS(forecast_file("pitcher_days.rds")) |> filter(in_prediction_set) |>
    left_join(readRDS(fc_file) |> select(-season), by = c("pitcher", "game_pk"))
  file <- forecast_file(file.path("usage", "predictions.rds"))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  done <- if (file.exists(file)) readRDS(file) else tibble()

  for (s in usage_model_settings$test_seasons) {
    if (nrow(done) && any(done$season == s)) next
    started <- Sys.time()
    message("Usage models for ", s, " ...")
    train <- d |> filter(season < s)
    test  <- d |> filter(season == s)
    relief_train <- train |> filter(is_starter == 0)

    # 1. Chance he pitches (relievers); starters pitch for sure
    p_fit <- usage_fit(relief_train, "pitched", "binary:logistic")
    test$p_pitch <- if_else(test$is_starter == 1, 1, usage_predict(p_fit, test))

    # 2. Innings and batters if he pitches (starters and relievers together)
    pitched_train <- train |> filter(pitched == 1)
    ip_fit <- usage_fit(pitched_train, "innings", "reg:squarederror")
    bf_fit <- usage_fit(pitched_train, "batters_faced", "reg:squarederror")
    test$ip_if_pitch <- pmax(0, usage_predict(ip_fit, test))
    test$bf_if_pitch <- pmax(0, usage_predict(bf_fit, test))

    # 3. Expected innings, batters and run value: chance x amount if he pitches
    league_rs <- train |> filter(pitched == 1) |>
      summarise(lg_rs = sum(runs_saved) / sum(batters_faced), .by = is_starter)
    test <- test |>
      left_join(league_rs, by = "is_starter") |>
      mutate(exp_ip = p_pitch * ip_if_pitch,
             rs_per_bf_forecast = coalesce(rs_forecast, lg_rs),
             exp_bf = p_pitch * bf_if_pitch,
             exp_runs_saved = exp_bf * rs_per_bf_forecast) |>
      select(-lg_rs)

    # 4. Last: scale each team's relievers to its expected bullpen innings
    team_total <- train |> summarise(total = sum(innings), .by = c(game_pk, team_id, is_home)) |>
      summarise(team_innings = mean(total), .by = is_home)
    test <- test |>
      left_join(team_total, by = "is_home") |>
      mutate(
        starter_exp = sum(exp_ip[is_starter == 1]),
        relief_sum = sum(exp_ip[is_starter == 0]),
        bullpen_target = pmax(0, team_innings - starter_exp),
        factor = if_else(is_starter == 0 & relief_sum > 0, bullpen_target / relief_sum, 1),
        exp_ip_scaled = exp_ip * factor,
        exp_bf_scaled = exp_bf * factor,
        exp_runs_saved_scaled = exp_runs_saved * factor,
        .by = c(game_pk, team_id)) |>
      select(-starter_exp, -relief_sum, -bullpen_target, -team_innings, -factor)

    # Baselines for scoring
    lg_rate <- mean(relief_train$pitched)
    lg_ip <- train |> summarise(lg_ip = mean(innings), .by = is_starter)
    lg_rs_day <- train |> summarise(lg_rs_day = mean(runs_saved), .by = is_starter)
    test <- test |>
      left_join(lg_ip, by = "is_starter") |>
      left_join(lg_rs_day, by = "is_starter") |>
      mutate(base_p_league = if_else(is_starter == 1, 1, lg_rate),
             base_p_rate = if_else(is_starter == 1, 1, coalesce(season_app_rate, lg_rate)))

    keep <- c("season", "date", "game_pk", "team_id", "team", "pitcher", "name", "is_starter",
              "pitched", "innings", "batters_faced", "runs_saved",
              "p_pitch", "ip_if_pitch", "bf_if_pitch", "exp_ip", "exp_ip_scaled", "exp_bf", "exp_bf_scaled",
              "rs_per_bf_forecast", "exp_runs_saved", "exp_runs_saved_scaled", "ip_forecast_outing_model",
              "base_p_league", "base_p_rate", "lg_ip", "lg_rs_day")
    done <- bind_rows(done, test[, keep])
    saveRDS(done, file)
    message(sprintf("  %d: %s pitcher-days (%.1f min)", s, format(nrow(test), big.mark = ","),
                    as.numeric(difftime(Sys.time(), started, units = "mins"))))
  }
  invisible(done)
}

usage_scoreboard <- function() {
  p <- readRDS(forecast_file(file.path("usage", "predictions.rds")))
  skill <- function(y, pred, base) 1 - sum((y - pred)^2) / sum((y - base)^2)
  logloss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }

  cat("\n=================================================\n")
  cat("== RELIEVERS: will he pitch today? ==\n")
  cat("=================================================\n")
  r <- p |> filter(is_starter == 0)
  tibble(
    model = c("league rate (everyone the same)", "his appearance rate so far", "usage model"),
    log_loss = c(logloss(r$pitched, r$base_p_league), logloss(r$pitched, r$base_p_rate), logloss(r$pitched, r$p_pitch)),
    skill_vs_league = c(0, skill(r$pitched, r$base_p_rate, r$base_p_league), skill(r$pitched, r$p_pitch, r$base_p_league))
  ) |> mutate(log_loss = round(log_loss, 4), skill_vs_league = sprintf("%.1f%%", 100 * skill_vs_league)) |> print()
  cat("(skill here is on squared error, i.e. the Brier score; lower log loss is better)\n")

  cat("\nCalibration: when the model says X%, how often did he pitch?\n")
  r |> mutate(bucket = cut(p_pitch, c(0, .05, .1, .2, .3, .4, .5, .6, .7, .8, 1), include.lowest = TRUE)) |>
    summarise(pitcher_days = n(), predicted = sprintf("%.0f%%", 100 * mean(p_pitch)),
              actual = sprintf("%.0f%%", 100 * mean(pitched)), .by = bucket) |>
    arrange(bucket) |> print(n = 20)

  for (who in c("starter", "reliever")) {
    q <- p |> filter(is_starter == as.integer(who == "starter"))
    cat("\n=================================================\n")
    cat("== ", toupper(who), "S: expected innings and run value, every pitcher-day ==\n", sep = "")
    cat("=================================================\n")
    rows <- list(
      tibble(target = "innings", model = "league average", skill = 0),
      tibble(target = "innings", model = "usage model", skill = skill(q$innings, q$exp_ip, q$lg_ip)),
      tibble(target = "runs saved", model = "league average", skill = 0),
      tibble(target = "runs saved", model = "usage model", skill = skill(q$runs_saved, q$exp_runs_saved, q$lg_rs_day))
    )
    if (who == "starter") {
      both <- q |> filter(!is.na(ip_forecast_outing_model))
      rows <- append(rows, list(
        tibble(target = "innings", model = sprintf("  same %s starts: usage model", format(nrow(both), big.mark = ",")),
               skill = skill(both$innings, both$exp_ip, both$lg_ip)),
        tibble(target = "innings", model = "  same starts: full outing model (15)",
               skill = skill(both$innings, both$ip_forecast_outing_model, both$lg_ip))), 2)
    }
    if (who == "reliever") {
      rows <- append(rows, list(tibble(target = "runs saved", model = "usage model, scaled to team bullpen",
                                       skill = skill(q$runs_saved, q$exp_runs_saved_scaled, q$lg_rs_day))))
      rows <- append(rows, list(tibble(target = "innings", model = "usage model, scaled to team bullpen",
                                       skill = skill(q$innings, q$exp_ip_scaled, q$lg_ip))), 2)
      rows <- append(rows, list(tibble(target = "innings", model = "his appearance rate x league length",
                                       skill = skill(q$innings, q$base_p_rate * q$lg_ip / mean(q$pitched), q$lg_ip))), 1)
    }
    bind_rows(rows) |> mutate(skill = sprintf("%5.1f%%", 100 * skill)) |> print()
  }
  cat("\nskill = % of the league-average guess's squared error removed, over every pitcher-day\n",
      "(relievers' days include the ~73% of days they don't pitch, where the answer is 0).\n", sep = "")

  cat("\n== Team check: predicted bullpen innings vs. what happened, per team-game ==\n")
  p |> filter(is_starter == 0) |>
    summarise(actual = sum(innings), raw = sum(exp_ip), scaled = sum(exp_ip_scaled), .by = c(game_pk, team_id)) |>
    summarise(avg_actual = mean(actual), avg_predicted_raw = mean(raw), avg_predicted_scaled = mean(scaled),
              skill_raw = 1 - sum((actual - raw)^2) / sum((actual - mean(actual))^2),
              skill_scaled = 1 - sum((actual - scaled)^2) / sum((actual - mean(actual))^2)) |>
    mutate(across(everything(), function(x) round(x, 3))) |> print()
  invisible(p)
}

# One team's day: every pitcher, his chance of pitching, expected innings and runs saved
usage_today <- function(team_code, day) {
  p <- readRDS(forecast_file(file.path("usage", "predictions.rds")))
  p |> filter(team == team_code, date == as.Date(day)) |>
    arrange(game_pk, desc(is_starter), desc(p_pitch)) |>
    transmute(name, starter = is_starter == 1, chance = sprintf("%.0f%%", 100 * p_pitch),
              ip_if_pitch = round(ip_if_pitch, 1), exp_ip = round(exp_ip, 2), exp_ip_scaled = round(exp_ip_scaled, 2),
              exp_runs_saved = round(exp_runs_saved, 2),
              actual = if_else(pitched == 1, sprintf("%.1f IP, %.2f runs saved", innings, runs_saved), "did not pitch"))
}
