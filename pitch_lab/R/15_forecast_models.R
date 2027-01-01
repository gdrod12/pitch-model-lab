# ============================================================================
# 15  FORECAST MODELS: predicting the next outing, tested honestly
# ============================================================================
# Every test season (2019-2026) is predicted only from the seasons before it
# (training starts in 2015),
# starters and relievers separately. Scored on the next outing itself.
#
# Run step by step (each saves its results and skips what's already done):
#
#   run_baselines()          league average, season so far, last season, career
#   run_time_series()        each pitcher's drifting true level (a Kalman filter)
#   run_xgboost()            the full model, trained on the next outing AND on
#                            the next 5 starts / 10 relief outings
#   run_what_helps()         inputs added in groups, career first
#   run_stuff_vs_results()   grades-only history vs results-only vs both
#   run_ranges()             full forecast distributions (1st, 10th ... 90th,
#                            99th percentiles), each checked for calibration
#   run_ceilings()           NOT forecasts: what if we knew his whole season
#                            (with and without the outing)? Shows how much of
#                            one outing is predictable at all
#   run_future_bar()         the full model PLUS his whole-season number: what
#                            knowing the future is worth
#   run_grade_translation()  train on future Stuff/Pitching, test on run value
#   run_windows()            all of the above, scored on the next 5 starts /
#                            next 10 relief outings instead of one
#   forecast_scoreboard()    every model side by side, starters and relievers
#                            in separate tables
#
# Headline targets: innings, and run value per batter faced. Everything else
# (runs saved, Stuff, Pitching, K%, BB%, ERA-) is scored the same way.

forecast_model_settings <- list(
  test_seasons = 2019:2026,
  roles = c("start", "relief"),
  headline = c("innings", "rp_per9"),
  xgb = list(eta = 0.05, max_depth = 6, subsample = 0.8, colsample_bytree = 0.8, lambda = 1),
  # Every leaf of every tree must cover about this many batters' worth of
  # outings, whatever the target's weights are (batters, innings, or one per
  # outing), so no leaf can learn from a handful of outings
  leaf_bf = 2000
)

# What we predict. y = the answer for the outing; alt = the longer version
# we can also train on; w = how much each outing counts when scoring.
forecast_targets <- list(
  innings    = list(y = "y_innings",    alt = "ip_per_outing", w = NULL),
  # Runs prevented (real runs; Dec 31): the main run forecast. Per 9 innings
  # (weighted by innings) and for the outing.
  rp_per9        = list(y = "y_rp_per9",        alt = "rp_per9", w = "w_ip"),
  runs_prevented = list(y = "y_runs_prevented", alt = NULL,      w = NULL),
  # Statcast run value (every out priced the same), kept for comparison
  rs_per_bf  = list(y = "y_rs_per_bf",  alt = "rs_per_bf",     w = "w_bf"),
  runs_saved = list(y = "y_runs_saved", alt = NULL,            w = NULL),
  stuff      = list(y = "y_stuff",      alt = "stuff",         w = "w_bf"),
  pitching   = list(y = "y_pitching",   alt = "pitching",      w = "w_bf"),
  k_pct      = list(y = "y_k_pct",      alt = "k_pct",         w = "w_bf"),
  bb_pct     = list(y = "y_bb_pct",     alt = "bb_pct",        w = "w_bf"),
  era_minus  = list(y = "y_era_minus",  alt = "era_minus",     w = "w_ip")
)

# Which outings a score is about: "next" = the next outing; "window" = the
# next 5 starts (starters) or next 10 relief outings (relievers), counting
# the one being forecast
forecast_state <- new.env()
forecast_state$horizon <- "next"

# The answer and scoring weight for a target, at the current horizon
tcols <- function(target, role) {
  spec <- forecast_targets[[target]]
  if (forecast_state$horizon == "next") return(list(y = spec$y, w = spec$w))
  y <- alt_column(target, role)
  list(y = y, w = if (is.null(y) || target == "innings") NULL
                  else if (target == "rp_per9") paste0(if (role == "start") "y_next5_" else "y_next10_", "ip")
                  else alt_weight(role))
}

alt_column <- function(target, role) {
  a <- forecast_targets[[target]]$alt
  if (is.null(a)) return(NULL)
  paste0(if (role == "start") "y_next5_" else "y_next10_", a)
}
alt_weight <- function(role) if (role == "start") "y_next5_bf" else "y_next10_bf"


# ---- Input groups ---------------------------------------------------------------------

input_groups <- function(cols) {
  pick <- function(pattern, exclude = "^$") cols[grepl(pattern, cols) & !grepl(exclude, cols)]
  list(
    basics   = intersect(c("days_since_opening", "age", "new_season", "team_changed"), cols),
    older    = pick("^(s2|s3plus)_"),
    last     = pick("^(last|ls60_[123])_", "^last_(velo|pitches)$"),
    this     = c(pick("^d[0-9]+_"), intersect("season_outings_so_far", cols)),
    velo     = intersect(c("last_velo", "velo_vs_season", "velo_vs_prior5"), cols),
    workload = intersect(c("last_pitches", "days_rest", "pitches_last3", "pitches_last7", "pitches_last30",
                           "season_ip_so_far", "season_pitches_so_far", "il_return"), cols),
    # The main forecast is NEUTRAL to the opponent: home/away and the park
    # (the gap park factor; pf_woba / pf_runs stay in the table for
    # reference), no lineup. The version with the opponent's lineup strength
    # is run alongside (opponent_input, below). The batters he ended up facing
    # (lineup_xwoba) are never an input: for a reliever that's only known
    # afterwards and goes with the result (Dec 30 review).
    gameday  = intersect(c("is_home", "pf_gap"), cols)
  )
}

# Block stats by kind, for the stuff-vs-results test
stat_kind <- function(col) {
  case_when(
    grepl("_(stuff|pitching)$", col) ~ "grades",
    grepl("_(rs_per_bf|rp_per9|era_minus|k_pct|bb_pct|xwoba|babip|lob_pct|hr_per_fb)$", col) ~ "results",
    TRUE ~ "neutral"
  )
}

full_inputs <- function(cols) unlist(input_groups(cols), use.names = FALSE)

# The side-by-side version adds the opponent's lineup strength before the game
opponent_input <- "opp_xwoba_to_date"
with_opponent <- function(cols) c(full_inputs(cols), intersect(opponent_input, cols))

load_forecast_inputs <- function() readRDS(forecast_file("forecast_inputs.rds"))


# ---- Scoring -------------------------------------------------------------------------------

score <- function(y, pred, w = NULL) {
  ok <- !is.na(y) & !is.na(pred)
  if (is.null(w)) w <- rep(1, length(y))
  ok <- ok & !is.na(w) & w > 0
  y <- y[ok]; pred <- pred[ok]; w <- w[ok]
  tibble(n = length(y), rmse = sqrt(sum(w * (y - pred)^2) / sum(w)),
         mae = sum(w * abs(y - pred)) / sum(w))
}

results_file <- function(name) {
  f <- forecast_file(file.path("models", paste0(name, ".rds")))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  f
}

# Run fit_fun for every target x role x test season not done yet, saving as it goes.
# fit_fun(train, test, target, role) returns a vector of predictions for test.
run_grid <- function(name, fit_fun, targets = names(forecast_targets),
                     roles = forecast_model_settings$roles,
                     seasons = forecast_model_settings$test_seasons, x = load_forecast_inputs(),
                     horizon = forecast_state$horizon) {
  old <- forecast_state$horizon
  forecast_state$horizon <- horizon
  on.exit(forecast_state$horizon <- old)
  if (horizon == "window") name <- paste0(name, "__window")
  file <- results_file(name)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  done <- if (file.exists(file)) readRDS(file) else list(scores = tibble(), predictions = tibble())
  for (target in targets) for (role in roles) for (s in seasons) {
    key <- paste(target, role, s)
    if (nrow(done$scores) && any(done$scores$key == key)) next
    spec <- tcols(target, role)
    if (is.null(spec$y)) next
    rows <- x[x$role == role & !is.na(x[[spec$y]]), ]
    train <- rows[rows$season < s, ]
    test  <- rows[rows$season == s, ]
    if (nrow(test) == 0 || nrow(train) == 0) next
    started <- Sys.time()
    pred <- fit_fun(train, test, target, role)
    w <- if (is.null(spec$w)) NULL else test[[spec$w]]
    sc <- score(test[[spec$y]], pred, w) |>
      mutate(key = key, model = sub("__window$", "", name), horizon = horizon,
             target = target, role = role, season = s,
             minutes = round(as.numeric(difftime(Sys.time(), started, units = "mins")), 2))
    done$scores <- bind_rows(done$scores, sc)
    done$predictions <- bind_rows(done$predictions,
      tibble(model = sub("__window$", "", name), horizon = horizon, target = target, role = role, season = s,
             pitcher = test$pitcher, game_pk = test$game_pk, y = test[[spec$y]], pred = pred))
    saveRDS(done, file)
    message(sprintf("  %-22s %-10s %-6s %d  rmse %.4f  (%.1f min)", name, target, role, s, sc$rmse, sc$minutes))
  }
  invisible(done$scores)
}


# ---- Baselines -------------------------------------------------------------------------------
# Add up block lines (weighted by batters faced, or innings / outings for
# length), falling back to the league average for the role.

combine_blocks <- function(df, prefixes, stat) {
  num <- 0; den <- 0
  for (p in prefixes) {
    v <- df[[paste0(p, "_", stat)]]
    wcol <- if (stat %in% c("ip_per_outing", "pitches_per_outing")) paste0(p, "_outings")
            else if (stat == "rp_per9") (if (p == "last") "last_total_ip" else paste0(p, "_ip"))
            else paste0(p, "_bf")
    w <- df[[wcol]]
    if (is.null(v) || is.null(w)) next
    use <- !is.na(v) & !is.na(w)
    num <- num + ifelse(use, v * w, 0)
    den <- den + ifelse(use, w, 0)
  }
  ifelse(den > 0, num / den, NA_real_)
}

baseline_stat <- function(target) {
  switch(target, innings = "ip_per_outing", runs_saved = "rs_per_bf", runs_prevented = "rp_per9", target)
}

run_baselines <- function(x = load_forecast_inputs(), horizon = "next") {
  this <- c("d1_7", "d8_30", "d31_60", "d61_100", "d101_on")
  versions <- list(
    league_average = NULL,
    season_so_far  = this,
    last_season    = "last",
    career         = c(this, "last", "s2", "s3plus")
  )
  for (v in names(versions)) {
    message("Baseline: ", v)
    run_grid(paste0("baseline_", v), function(train, test, target, role) {
      spec <- tcols(target, role)
      w <- if (is.null(spec$w)) rep(1, nrow(train)) else train[[spec$w]]
      league <- sum(train[[spec$y]] * w, na.rm = TRUE) / sum(w[!is.na(train[[spec$y]])], na.rm = TRUE)
      if (is.null(versions[[v]])) return(rep(league, nrow(test)))
      p <- combine_blocks(test, versions[[v]], baseline_stat(target))
      if (target == "runs_saved") {
        # runs saved = run value per batter x his usual batters per outing
        bf_per <- combine_blocks(test, versions[[v]], "bf") / pmax(1, combine_blocks(test, versions[[v]], "outings"))
        p <- p * bf_per
      }
      if (target == "runs_prevented") {
        # runs prevented = per 9 innings / 9 x his usual innings per outing
        p <- p / 9 * combine_blocks(test, versions[[v]], "ip_per_outing")
      }
      coalesce(p, league)
    }, x = x, horizon = horizon)
  }
}


# ---- Time series: a drifting true level for each pitcher ---------------------------------------
# A Kalman filter ("local level"): each pitcher has a true level that drifts a
# little after every outing (and more over an offseason). Each outing is a
# noisy look at it: noisier with fewer batters. The forecast is his level
# before the outing. The drift sizes are learned from the training seasons;
# they say how fast old outings stop mattering (the "learned decay").
#
# Grades and rates follow one level across roles; innings and runs saved
# follow a separate level per role.

kalman_predict <- function(df, y_col, w_col, q, q_off, p0, prior) {
  # df sorted by series then time; vectorised over series, stepping through outing numbers
  n <- nrow(df)
  pred <- rep(NA_real_, n)
  sid <- match(df$.series, unique(df$.series))
  k <- ave(seq_len(n), sid, FUN = seq_along)
  level <- numeric(max(sid)); var <- numeric(max(sid))
  first <- which(k == 1)
  level[sid[first]] <- prior[first]; var[sid[first]] <- p0
  yy <- df[[y_col]]; ww <- if (is.null(w_col)) rep(1, n) else df[[w_col]]
  by_step <- split(seq_len(n), k)
  for (step in seq_along(by_step)) {
    i <- by_step[[step]]
    s <- sid[i]
    # drift before this outing (more after an offseason)
    if (step > 1) var[s] <- var[s] + q + q_off * df$new_season[i]
    pred[i] <- level[s]
    y <- yy[i]; w <- ww[i]
    seen <- !is.na(y) & !is.na(w) & w > 0
    if (any(seen)) {
      ss <- s[seen]
      gain <- var[ss] / (var[ss] + 1 / w[seen])
      level[ss] <- level[ss] + gain * (y[seen] - level[ss])
      var[ss] <- (1 - gain) * var[ss]
    }
  }
  pred
}

run_time_series <- function(x = load_forecast_inputs(), horizon = "next",
                            grid = expand.grid(q = c(0.0001, 0.0005, 0.002, 0.01, 0.05, 0.2),
                                               q_off = c(0, 0.02, 0.1, 0.5),
                                               p0 = c(0.02, 0.1, 0.5, 2))) {
  x <- arrange(x, pitcher, game_date, game_pk)
  learned <- list()
  run_grid("time_series", function(train, test, target, role) {
    spec <- forecast_targets[[target]]   # the filter always learns from single outings
    per_role <- target %in% c("innings", "runs_saved", "runs_prevented")
    all <- x |> filter(season <= max(test$season), if (per_role) role == !!role else TRUE) |>
      mutate(.series = if (per_role) paste(pitcher, role) else as.character(pitcher))
    # Work in standard units so one grid fits every target: noise = 1 per weight unit
    w <- if (is.null(spec$w)) rep(1, nrow(train)) else train[[spec$w]]
    mu <- sum(train[[spec$y]] * w, na.rm = TRUE) / sum(w[!is.na(train[[spec$y]])], na.rm = TRUE)
    noise <- sqrt(sum(w * (train[[spec$y]] - mu)^2, na.rm = TRUE) / sum(w[!is.na(train[[spec$y]])]) *
                  mean(w, na.rm = TRUE))
    all$.y <- (all[[spec$y]] - mu) / noise
    w_col <- spec$w
    if (!is.null(w_col)) all[[w_col]] <- all[[w_col]] / mean(w, na.rm = TRUE)
    prior <- rep(0, nrow(all))
    is_train <- all$season < min(test$season) & all$role == role
    best <- NULL
    for (g in seq_len(nrow(grid))) {
      p <- kalman_predict(all, ".y", w_col, grid$q[g], grid$q_off[g], grid$p0[g], prior)
      ww <- if (is.null(w_col)) rep(1, sum(is_train)) else all[[w_col]][is_train]
      err <- sum(ww * (all$.y[is_train] - p[is_train])^2, na.rm = TRUE)
      if (is.null(best) || err < best$err) best <- list(err = err, g = g, p = p)
    }
    learned[[paste(target, role, max(test$season))]] <<- grid[best$g, ]
    p <- best$p * noise + mu
    p[match(paste(test$pitcher, test$game_pk), paste(all$pitcher, all$game_pk))]
  }, x = x, horizon = horizon)
  if (horizon == "next") saveRDS(learned, forecast_file(file.path("models", "time_series_settings.rds")))
  invisible(learned)
}


# ---- XGBoost -------------------------------------------------------------------------------------
# Lab defaults; the number of trees is chosen by early stopping on held-out
# pitchers inside the training seasons. Blanks stay blank (XGBoost handles them).

xgb_fit <- function(train, inputs, y, w = NULL, objective = "reg:squarederror", extra = list()) {
  yv <- train[[y]]; wv <- if (is.null(w)) rep(1, nrow(train)) else train[[w]]
  keep <- !is.na(yv) & !is.na(wv) & wv > 0
  train <- train[keep, ]; yv <- yv[keep]; wv <- wv[keep]
  # the leaf floor in this target's weight units
  bf <- if ("w_bf" %in% names(train)) train$w_bf else NULL
  mcw <- if (!is.null(bf) && sum(bf, na.rm = TRUE) > 0) {
    forecast_model_settings$leaf_bf * sum(wv) / sum(bf, na.rm = TRUE)
  } else 1
  set.seed(1)
  hold <- train$pitcher %in% sample(unique(train$pitcher), ceiling(0.15 * length(unique(train$pitcher))))
  dm <- function(i) xgb.DMatrix(as.matrix(train[i, inputs]), label = yv[i], weight = wv[i],
                                missing = NA, nthread = lab$n_threads)
  xgb.train(
    params = modifyList(c(list(objective = objective, nthread = lab$n_threads, seed = 1, min_child_weight = mcw),
                          forecast_model_settings$xgb), extra),
    data = dm(!hold), nrounds = 5000, evals = list(stopping = dm(hold)),
    early_stopping_rounds = 50, verbose = 0
  )
}

xgb_predict <- function(model, test, inputs) {
  predict(model, xgb.DMatrix(as.matrix(test[, inputs]), missing = NA, nthread = lab$n_threads))
}

# train_on = "next" (the outing itself) or "longer" (next 5 starts / 10 relief outings)
xgb_runner <- function(inputs, train_on = "next") {
  function(train, test, target, role) {
    spec <- tcols(target, role)
    y <- spec$y; w <- spec$w
    if (train_on == "longer") {
      y <- alt_column(target, role); w <- alt_weight(role)
      if (target == "innings") w <- NULL
    }
    m <- xgb_fit(train, inputs, y, w)
    xgb_predict(m, test, inputs)
  }
}

run_xgboost <- function(targets = names(forecast_targets), x = load_forecast_inputs(), horizon = "next") {
  inputs <- full_inputs(names(x))
  run_grid("xgb_full", xgb_runner(inputs, "next"), targets = targets, x = x, horizon = horizon)
  # side by side: the same model, plus the opponent's lineup strength
  run_grid("xgb_full_with_opponent", xgb_runner(with_opponent(names(x)), "next"),
           targets = targets, x = x, horizon = horizon)
  if (horizon == "window") return(invisible(NULL))   # at the window horizon, xgb_full IS trained on the window
  with_alt <- targets[!vapply(targets, function(t) is.null(forecast_targets[[t]]$alt), logical(1))]
  run_grid("xgb_full_trained_longer", xgb_runner(inputs, "longer"), targets = with_alt, x = x)
}


# ---- What helps: inputs added in groups, career first -----------------------------------------

run_what_helps <- function(targets = forecast_model_settings$headline, x = load_forecast_inputs()) {
  g <- input_groups(names(x))
  steps <- list(
    "1_older_seasons"  = c(g$basics, g$older),
    "2_plus_last"      = c(g$basics, g$older, g$last),
    "3_plus_this"      = c(g$basics, g$older, g$last, g$this),
    "4_plus_velo"      = c(g$basics, g$older, g$last, g$this, g$velo),
    "5_plus_workload"  = c(g$basics, g$older, g$last, g$this, g$velo, g$workload),
    "6_plus_gameday"   = c(g$basics, g$older, g$last, g$this, g$velo, g$workload, g$gameday)
  )
  for (s in names(steps)) {
    message("What helps: ", s)
    run_grid(paste0("helps_", s), xgb_runner(steps[[s]]), targets = targets, x = x)
  }
}


# ---- Stuff vs results ---------------------------------------------------------------------------

run_stuff_vs_results <- function(targets = forecast_model_settings$headline, x = load_forecast_inputs(),
                                 horizon = "next") {
  inputs <- full_inputs(names(x))
  kind <- stat_kind(inputs)
  versions <- list(
    grades_only  = inputs[kind != "results"],
    results_only = inputs[kind != "grades"],
    both         = inputs
  )
  for (v in names(versions)) {
    message("Stuff vs results: ", v)
    run_grid(paste0("history_", v), xgb_runner(versions[[v]]), targets = targets, x = x, horizon = horizon)
  }
}


# ---- Forecast distributions: percentiles, each checked --------------------------------------
# Quantile XGBoost models for the 1st, 10th, 20th, ..., 90th and 99th
# percentile of the outcome, in one model per target, role and test season.
# Calibration: the share of real outcomes below each forecast percentile
# should match it (10% below the 10th, 99% below the 99th). Outcomes that
# come in steps (innings in thirds) pile up on single values, so an outcome
# within half a step of the percentile counts as half below, half above.
# Also the 80% range (10th to 90th) and 98% range (1st to 99th) coverage.
# The forecast percentiles themselves are saved (quantile_predictions.rds).

forecast_quantiles <- c(0.01, seq(0.1, 0.9, by = 0.1), 0.99)

run_ranges <- function(targets = names(forecast_targets), x = load_forecast_inputs()) {
  inputs <- full_inputs(names(x))
  probs <- forecast_quantiles
  file <- results_file("quantiles")
  pred_file <- results_file("quantile_predictions")
  done <- if (file.exists(file)) readRDS(file) else tibble()
  preds <- if (file.exists(pred_file)) readRDS(pred_file) else tibble()
  for (target in targets) for (role in forecast_model_settings$roles) for (s in forecast_model_settings$test_seasons) {
    if (nrow(done) && any(done$target == target & done$role == role & done$season == s)) next
    spec <- forecast_targets[[target]]
    rows <- x[x$role == role & !is.na(x[[spec$y]]), ]
    train <- rows[rows$season < s, ]; test <- rows[rows$season == s, ]
    if (nrow(test) == 0 || nrow(train) == 0) next
    m <- xgb_fit(train, inputs, spec$y, spec$w, objective = "reg:quantileerror",
                 extra = list(quantile_alpha = probs))
    q <- xgb_predict(m, test, inputs)
    q <- if (is.matrix(q) && nrow(q) == nrow(test)) q else matrix(q, nrow = nrow(test), byrow = TRUE)
    q <- t(apply(q, 1, sort))                 # percentiles can't cross
    y <- test[[spec$y]]
    w <- if (is.null(spec$w)) rep(1, nrow(test)) else test[[spec$w]]
    ok <- !is.na(y) & !is.na(w) & w > 0
    wm <- function(hit) sum(w[ok] * hit[ok]) / sum(w[ok])
    col <- function(p) which(abs(probs - p) < 1e-9)
    steps <- sort(unique(y[ok]))
    tol <- if (length(steps) < 60) min(diff(steps)) / 2 else 0
    below <- function(j) wm(y < q[, j] - tol) + 0.5 * wm(abs(y - q[, j]) <= tol)
    calib <- tibble(target = target, role = role, season = s, prob = probs,
                    share_below = vapply(seq_along(probs), below, numeric(1)),
                    coverage_80 = wm(y >= q[, col(0.1)] & y <= q[, col(0.9)]),
                    coverage_98 = wm(y >= q[, col(0.01)] & y <= q[, col(0.99)]),
                    median_width_80 = median(q[, col(0.9)] - q[, col(0.1)]),
                    n = sum(ok))
    colnames(q) <- sprintf("q%02d", round(100 * probs))
    preds <- bind_rows(preds, bind_cols(tibble(target = target, role = role, season = s,
                                               pitcher = test$pitcher, game_pk = test$game_pk), as_tibble(q)))
    done <- bind_rows(done, calib)
    saveRDS(done, file); saveRDS(preds, pred_file)
    worst <- max(abs(calib$share_below - calib$prob))
    message(sprintf("  percentiles %-10s %-6s %d  80%% range holds %.0f%%, 98%% holds %.0f%%, worst percentile off by %.1f pts",
                    target, role, s, 100 * calib$coverage_80[1], 100 * calib$coverage_98[1], 100 * worst))
  }
  invisible(done)
}

# The calibration table: for each percentile, the share of real outcomes at
# or below it (pooled over test seasons). Starters and relievers separately.
forecast_calibration <- function() {
  file <- results_file("quantiles")
  if (!file.exists(file)) { message("Run run_ranges() first."); return(invisible(NULL)) }
  d <- readRDS(file)
  for (r in c("start", "relief")) {
    cat("\n== ", if (r == "start") "STARTERS" else "RELIEVERS",
        ": share of real outcomes at or below each forecast percentile ==\n", sep = "")
    d |> filter(role == r) |>
      summarise(share = sum(share_below * n) / sum(n), .by = c(target, prob)) |>
      mutate(prob = sprintf("p%02d", round(100 * prob)), share = sprintf("%.0f%%", 100 * share)) |>
      pivot_wider(names_from = prob, values_from = share) |>
      print(n = 30, width = Inf)
    d |> filter(role == r) |>
      distinct(target, season, coverage_80, coverage_98, n) |>
      summarise(range_80 = sprintf("%.0f%%", 100 * sum(coverage_80 * n) / sum(n)),
                range_98 = sprintf("%.0f%%", 100 * sum(coverage_98 * n) / sum(n)), .by = target) |>
      print(n = 30)
  }
  invisible(d)
}


# SHAP: share of each forecast explained by each input group (full model)
forecast_shap_shares <- function(target = "rs_per_bf", role = "start", season = 2026,
                                 x = load_forecast_inputs()) {
  spec <- forecast_targets[[target]]
  inputs <- full_inputs(names(x))
  rows <- x[x$role == role & !is.na(x[[spec$y]]), ]
  m <- xgb_fit(rows[rows$season < season, ], inputs, spec$y, spec$w)
  test <- rows[rows$season == season, ]
  contrib <- predict(m, xgb.DMatrix(as.matrix(test[, inputs]), missing = NA), predcontrib = TRUE)
  contrib <- contrib[, colnames(contrib) != "(Intercept)", drop = FALSE]
  g <- input_groups(inputs)
  shares <- sapply(g, function(cols) sum(abs(contrib[, intersect(cols, colnames(contrib)), drop = FALSE])))
  tibble(group = names(shares), share = round(shares / sum(shares), 3)) |> arrange(desc(share))
}




# ---- Ceilings: what if we knew his whole season? ----------------------------------------------
# Not forecasts: they use the future on purpose, as a bar to measure against.
#
#   ceiling_incl   his whole-season number, INCLUDING the outing(s) being
#                  predicted (they're part of their own answer)
#   ceiling_excl   his whole-season number, EXCLUDING them (his level that
#                  season, without leaking the outings themselves)
#
# Each two ways:
#   _raw     the season number itself is the forecast
#   _fitted  forecast = a + b x season number, with b growing with how many
#            batters the season covers (a short season gets pulled toward
#            average); fitted on the training seasons
#
# Grades and rates use all his outings that season; innings and runs saved
# use outings in the same role.

outing_amounts <- function(o) {
  o |> transmute(
    pitcher, game_pk, season, role, game_date,
    n_out = 1L, bf = coalesce(batters_faced, 0L), ip = coalesce(innings, 0), rs = coalesce(runs_saved, 0),
    rp = coalesce(runs_prevented, 0),
    stuff_w = coalesce(stuff_grade * batters_faced, 0), stuff_bf = if_else(is.na(stuff_grade), 0L, coalesce(batters_faced, 0L)),
    pitch_w = coalesce(pitching_grade * batters_faced, 0), pitch_bf = if_else(is.na(pitching_grade), 0L, coalesce(batters_faced, 0L)),
    k = coalesce(strikeouts, 0L), bb = coalesce(walks, 0L), er = coalesce(earned_runs, 0L),
    lg = coalesce(innings * lg_era * pf_era, 0))
}
amount_cols <- c("n_out", "bf", "ip", "rs", "rp", "stuff_w", "stuff_bf", "pitch_w", "pitch_bf", "k", "bb", "er", "lg")

# Sums over this outing and the next (n - 1) in the same role that season
window_amounts <- function(m, n_start = 5, n_relief = 10) {
  m |>
    arrange(pitcher, season, role, game_date, game_pk) |>
    group_by(pitcher, season, role) |>
    mutate(across(all_of(amount_cols), function(v) {
      n <- if (first(role) == "start") n_start else n_relief
      cs <- c(0, cumsum(v)); i <- seq_along(v); j <- pmin(i + n - 1, length(v))
      cs[j + 1] - cs[i]
    })) |>
    ungroup()
}

ceiling_rates <- function(r, a) {
  rate <- function(num, den) if_else(den > 0, num / den, NA_real_)
  list(
    innings = rate(r$ip, r$n_out), runs_saved = rate(r$rs, r$n_out),
    runs_prevented = rate(r$rp, r$n_out), rp_per9 = 9 * rate(a$rp, a$ip),
    rs_per_bf = rate(a$rs, a$bf), stuff = rate(a$stuff_w, a$stuff_bf), pitching = rate(a$pitch_w, a$pitch_bf),
    k_pct = rate(a$k, a$bf), bb_pct = rate(a$bb, a$bf), era_minus = 100 * 9 * rate(a$er, a$lg),
    bf = a$bf)
}

season_ceiling_columns <- function(x, o = readRDS(forecast_file("outings.rds"))) {
  m <- outing_amounts(o)
  totals_all  <- m |> summarise(across(all_of(amount_cols), sum), .by = c(pitcher, season))
  totals_role <- m |> summarise(across(all_of(amount_cols), sum), .by = c(pitcher, season, role))
  out <- m |> select(pitcher, game_pk)
  for (h in c("next", "window")) {
    mine <- if (h == "next") m else window_amounts(m)
    mine <- mine[match(paste(out$pitcher, out$game_pk), paste(mine$pitcher, mine$game_pk)), ]
    a_tot <- left_join(mine |> select(pitcher, season), totals_all, by = c("pitcher", "season"))
    r_tot <- left_join(mine |> select(pitcher, season, role), totals_role, by = c("pitcher", "season", "role"))
    prefix <- if (h == "next") "ceil" else "ceilw"
    for (tag in c("incl", "excl")) {
      a <- a_tot; r <- r_tot
      if (tag == "excl") for (col in amount_cols) { a[[col]] <- a[[col]] - mine[[col]]; r[[col]] <- r[[col]] - mine[[col]] }
      rates <- ceiling_rates(r, a)
      for (nm in names(rates)) out[[paste0(prefix, "_", tag, "_", nm)]] <- rates[[nm]]
    }
  }
  left_join(x, out, by = c("pitcher", "game_pk"))
}

ceiling_runner <- function(tag, form) {
  function(train, test, target, role) {
    spec <- tcols(target, role)
    prefix <- if (forecast_state$horizon == "next") "ceil" else "ceilw"
    col <- paste0(prefix, "_", tag, "_", target); ncol <- paste0(prefix, "_", tag, "_bf")
    w <- if (is.null(spec$w)) rep(1, nrow(train)) else train[[spec$w]]
    league <- sum(train[[spec$y]] * w, na.rm = TRUE) / sum(w[!is.na(train[[spec$y]])], na.rm = TRUE)
    if (form == "raw") return(coalesce(test[[col]], league))
    d <- tibble(y = train[[spec$y]], s = train[[col]], n = log1p(train[[ncol]]), w = w) |>
      filter(!is.na(y), !is.na(s), !is.na(w), w > 0)
    fit <- lm(y ~ s * n, data = d, weights = w)
    coalesce(as.numeric(predict(fit, newdata = tibble(s = test[[col]], n = log1p(test[[ncol]])))), league)
  }
}

run_ceilings <- function(x = load_forecast_inputs(), horizon = "next") {
  x <- season_ceiling_columns(x)
  for (tag in c("incl", "excl")) for (form in c("raw", "fitted")) {
    message("Ceiling: ", tag, " ", form)
    run_grid(paste0("ceiling_", tag, "_", form), ceiling_runner(tag, form), x = x, horizon = horizon)
  }
}


# ---- The future-knowing bar ------------------------------------------------------------------------
# The full model with all its normal inputs PLUS his whole-season number
# (excluding the outings being predicted). The gap between this and the
# honest full model is exactly what knowing the future is worth.

run_future_bar <- function(targets = names(forecast_targets), x = load_forecast_inputs(), horizon = "next") {
  x <- season_ceiling_columns(x)
  base_inputs <- full_inputs(names(x))
  run_grid("future_bar", function(train, test, target, role) {
    prefix <- if (forecast_state$horizon == "next") "ceil" else "ceilw"
    inputs <- c(base_inputs, paste0(prefix, "_excl_", target), paste0(prefix, "_excl_bf"))
    xgb_runner(inputs)(train, test, target, role)
  }, targets = targets, x = x, horizon = horizon)
}


# ---- Longer windows: the next 5 starts / 10 relief outings -------------------------------------------
# The same tests, scored on the window instead of the single outing. Over
# more batters there's more real signal, so stuff vs. results can separate.

run_windows <- function(x = load_forecast_inputs()) {
  message("== Windows: baselines ==");        run_baselines(x = x, horizon = "window")
  message("== Windows: time series ==");      run_time_series(x = x, horizon = "window")
  message("== Windows: full model ==");       run_xgboost(x = x, horizon = "window")
  message("== Windows: stuff vs results =="); run_stuff_vs_results(targets = c("innings", "rp_per9", "rs_per_bf", "era_minus"),
                                                                    x = x, horizon = "window")
  message("== Windows: ceilings ==");         run_ceilings(x = x, horizon = "window")
  message("== Windows: future bar ==");       run_future_bar(x = x, horizon = "window")
}


# ---- Train on future grades, test on run value -------------------------------------------------------
# Gavin's two-step test. Does a pitch-quality forecast alone, turned into
# runs, predict a start's run value as well as a model aimed at run value?
#
#   1. The translation: on the training seasons, fit a flexible curve (a GAM)
#      of an outing's run value per batter given that outing's ACTUAL grade
#      (Stuff, Pitching, or both).
#   2. The forecast: the honest full model's forecast of the grade (from
#      run_xgboost(), trained to predict future grades) goes through that
#      curve to give a run value forecast.
#
# Also shown, as a reference: the curve applied to the ACTUAL grade of the
# outing ("if we knew his stuff that day"), which shows how much of run
# value the grade itself explains.

run_grade_translation <- function(x = load_forecast_inputs()) {
  fc_file <- results_file("xgb_full")
  if (!file.exists(fc_file)) stop("Run run_xgboost() first: the grade forecasts come from it.", call. = FALSE)
  fc <- readRDS(fc_file)$predictions |>
    filter(target %in% c("stuff", "pitching")) |>
    select(target, pitcher, game_pk, pred) |>
    pivot_wider(names_from = target, values_from = pred, names_prefix = "fc_")
  x <- x |> left_join(fc, by = c("pitcher", "game_pk"))
  versions <- list(stuff = "s(g_stuff)", pitching = "s(g_pitching)", both = "s(g_stuff) + s(g_pitching)")
  for (v in names(versions)) for (what in c("forecast", "actual_that_day")) {
    name <- paste0("translate_", v, if (what == "actual_that_day") "_actual_that_day" else "")
    message("Translation: ", name)
    run_grid(name, function(train, test, target, role) {
      spec <- forecast_targets[[target]]
      d <- tibble(y = train[[spec$y]], w = train[[spec$w]], g_stuff = train$y_stuff, g_pitching = train$y_pitching) |>
        filter(!is.na(y), !is.na(w), w > 0, !is.na(g_stuff), !is.na(g_pitching))
      fit <- mgcv::gam(as.formula(paste("y ~", versions[[v]])), data = d, weights = w / mean(w))
      nd <- if (what == "forecast") tibble(g_stuff = test$fc_stuff, g_pitching = test$fc_pitching)
            else tibble(g_stuff = test$y_stuff, g_pitching = test$y_pitching)
      league <- sum(d$y * d$w) / sum(d$w)
      coalesce(as.numeric(predict(fit, newdata = nd)), league)
    }, targets = c("rp_per9", "rs_per_bf"), x = x, horizon = "next")
  }
}


# ---- The scoreboard ------------------------------------------------------------------------------
# One table per role: rows = models, columns = targets, cells = skill (the
# share of the league-average guess's squared error the model removes;
# 0% = no better than guessing the average). Starters and relievers
# separately, next outing and windows separately.

model_kind <- function(model) {
  case_when(
    grepl("^baseline", model) ~ "1 baseline",
    model %in% c("time_series", "xgb_full", "xgb_full_with_opponent", "xgb_full_trained_longer") ~ "2 forecast",
    grepl("^helps_", model) ~ "3 what helps",
    grepl("^history_", model) ~ "4 stuff vs results",
    grepl("^translate_", model) & !grepl("actual_that_day", model) ~ "5 grade -> runs",
    grepl("^ceiling|^future_bar|actual_that_day", model) ~ "6 knows the future",
    TRUE ~ "7 other")
}

# The scoreboard as a table (horizon, model, target, role, skill, kind); NULL if nothing's run
forecast_board <- function() {
  files <- list.files(forecast_file("models"), pattern = "\\.rds$", full.names = TRUE)
  files <- files[!grepl("ranges|quantile|settings", files)]
  scores <- bind_rows(map(files, function(f) readRDS(f)$scores))
  if (nrow(scores) == 0) return(NULL)
  if (!"horizon" %in% names(scores)) scores$horizon <- "next"
  scores <- mutate(scores, horizon = coalesce(horizon, "next"))
  pooled <- scores |>
    summarise(mse = sum(n * rmse^2) / sum(n), n = sum(n), .by = c(horizon, model, target, role))
  base <- pooled |> filter(model == "baseline_league_average") |> select(horizon, target, role, base = mse)
  pooled |> left_join(base, by = c("horizon", "target", "role")) |>
    mutate(skill = 1 - mse / base, kind = model_kind(model))
}

forecast_scoreboard <- function(horizon = c("next", "window"), detail = FALSE) {
  board <- forecast_board()
  if (is.null(board)) { message("Nothing run yet."); return(invisible(NULL)) }
  target_order <- c("innings", "rp_per9", "runs_prevented", "rs_per_bf", "runs_saved", "stuff", "pitching",
                    "k_pct", "bb_pct", "era_minus")
  for (h in intersect(horizon, unique(board$horizon))) for (r in c("start", "relief")) {
    title <- paste0(if (r == "start") "STARTERS" else "RELIEVERS", ": ",
                    if (h == "next") "the next outing" else if (r == "start") "the next 5 starts" else "the next 10 relief outings")
    cat("\n", strrep("=", nchar(title) + 6), "\n== ", title, " ==\n", strrep("=", nchar(title) + 6), "\n", sep = "")
    cat("skill = % of the league-average guess's error removed (0% = no better than guessing)\n")
    if (!any(board$horizon == h & board$role == r)) { cat("(nothing run yet)\n"); next }
    tab <- board |>
      filter(horizon == h, role == r) |>
      mutate(skill = sprintf("%5.1f%%", 100 * skill), target = factor(target, levels = target_order)) |>
      select(kind, model, target, skill) |>
      arrange(target) |>
      pivot_wider(names_from = target, values_from = skill, values_fill = "") |>
      arrange(kind, model)
    print(as.data.frame(tab), row.names = FALSE, right = FALSE)
  }
  if (file.exists(results_file("quantiles"))) forecast_calibration()
  if (detail) {
    cat("\n== Error sizes (RMSE) ==\n")
    board |> transmute(horizon, role, target, model, rmse = signif(sqrt(mse), 4)) |>
      arrange(horizon, role, target, rmse) |> print(n = 500)
  }
  invisible(board)
}
