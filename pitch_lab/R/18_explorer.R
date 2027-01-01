# =============================================================================
# FORECAST EXPLORER: one page to go through the forecasts by day, game, pitcher
# =============================================================================
# build_forecast_explorer() writes reports/forecast_explorer.html (plus a data
# folder next to it, one file per season). Open it in a browser. Three views:
#
#   Day      pick a date: every game that day with each team's projected
#            runs allowed and innings next to what happened, and every
#            rostered pitcher across the league, sortable, with filters
#            (role, team, minimum expected innings, only if he pitched)
#   Game     click a game: both teams' pitchers, each with his chance to
#            pitch, expected innings and runs allowed, and what happened;
#            team totals at the bottom
#   Rankings every pitcher-day of the season in one list (a pitcher shows up
#            once per day he was on a roster), ranked by any column, with
#            filters (role, date range, team, minimum expected innings)
#   Pitcher  search a pitcher: every outing's next-outing forecast against
#            what happened, as a chart over the season and a table, for each
#            stat. The chart also shows "his usual" and his actual season to
#            date; the 10th-90th band is drawn when it fits the chart
#
# "vs usual" (Day, Game, Rankings, Pitcher): the ERA-equivalent forecast
# minus the average of his earlier ERA-equivalent forecasts that season in
# the same role, so only what was known that morning. Worked out in the
# page itself from the outings, so it needs nothing new from R. The Jan 1
# 2027 check (2019-2026 test seasons) found about 72% of that gap showed up
# in results for starters and about 53% for relievers; the page says so.
#
# Runs are REAL runs (Dec 31): runs prevented = what an average pitcher
# would allow in his innings (league runs per 9, times the park) minus the
# runs he allowed. Statcast run value (every out priced the same) is still
# on the Pitcher page for comparison, labelled as such.
#
# Neutral and with-opponent side by side: the main forecasts are neutral to
# the opponent; "vs opp" columns use the same model plus the opponent's
# lineup strength before the game.
#
# Test seasons only: every number on the page was forecast without seeing
# that season. Statcast-derived, so it stays on your computer (git-ignored).
#
# Projected runs allowed, per pitcher, for a day:
#   league runs per 9 / 9 x expected innings x park  -  expected runs prevented
# (league runs per 9 from the 3 seasons before; expected innings and runs
# prevented are the usage model's, scaled to the team's bullpen). A team's
# projection is the sum over its pitchers.
#
# ERA equivalent, in a neutral park: (league runs per 9 - his runs
# prevented per 9) x the league's earned share of runs, both from the 3
# seasons before. ERA in this park = that times the park factor.
#
# Needs: run_xgboost(), run_ranges() (for the ranges; optional) and
# run_usage_models().

explorer_targets <- c(innings = "Innings", rp_per9 = "Runs prevented / 9", runs_prevented = "Runs prevented",
                      era_eq = "ERA equiv.", era_eq_opp = "ERA equiv. vs opp",
                      stuff = "Stuff+", pitching = "Pitching+", k_pct = "K%", bb_pct = "BB%",
                      era_minus = "ERA-",
                      rs_per_bf = "Statcast RV / batter", runs_saved = "Statcast run value")

build_forecast_explorer <- function(file = file.path(lab$reports_folder, "forecast_explorer.html")) {
  xgb_file <- results_file("xgb_full")
  usage_file <- forecast_file(file.path("usage", "predictions.rds"))
  if (!file.exists(xgb_file)) stop("Run run_xgboost() first.", call. = FALSE)
  if (!file.exists(usage_file)) stop("Run run_usage_models() first.", call. = FALSE)

  o <- readRDS(forecast_file("outings.rds"))
  preds <- readRDS(xgb_file)$predictions
  q_file <- results_file("quantile_predictions")
  quant <- if (file.exists(q_file)) readRDS(q_file) |> select(target, pitcher, game_pk, q10, q90) else NULL
  usage <- readRDS(usage_file)
  seasons <- sort(unique(preds$season))

  # ---- league runs per 9 and earned share, from the 3 seasons before ----
  league_fit <- map_dfr(seasons, function(s) {
    before <- o |> filter(season < s, season >= s - 3)
    tibble(season = s,
           lg_ra9 = 9 * sum(before$runs, na.rm = TRUE) / sum(before$innings, na.rm = TRUE),
           er_share = sum(before$earned_runs, na.rm = TRUE) / sum(before$runs, na.rm = TRUE))
  })
  era_of <- function(rp9, lg_ra9, er_share) pmax(0, er_share * (lg_ra9 - rp9))

  # the with-opponent version of the runs prevented forecast, per outing
  opp_file <- results_file("xgb_full_with_opponent")
  opp_pred <- if (file.exists(opp_file)) {
    readRDS(opp_file)$predictions |> filter(target == "rp_per9") |> select(pitcher, game_pk, rp_opp = pred)
  } else NULL

  # ---- next-outing forecasts, one row per outing, every stat ----
  wide <- preds |>
    select(target, pitcher, game_pk, y, pred) |>
    { \(d) if (is.null(quant)) mutate(d, q10 = NA_real_, q90 = NA_real_)
           else left_join(d, quant, by = c("target", "pitcher", "game_pk")) }() |>
    pivot_wider(names_from = target, values_from = c(pred, q10, q90, y), names_glue = "{target}_{.value}")
  for (col in paste0("rp_per9_", c("pred", "q10", "q90", "y"))) if (!col %in% names(wide)) wide[[col]] <- NA_real_
  outing_rows <- o |>
    filter(season %in% seasons) |>
    select(pitcher, name, season, game_date, game_pk, role, team, opponent, is_home) |>
    inner_join(wide, by = c("pitcher", "game_pk")) |>
    left_join(league_fit, by = "season") |>
    mutate(era_eq_pred = era_of(rp_per9_pred, lg_ra9, er_share),
           era_eq_q10  = era_of(rp_per9_q90, lg_ra9, er_share),    # more runs prevented = lower ERA
           era_eq_q90  = era_of(rp_per9_q10, lg_ra9, er_share),
           era_eq_y    = era_of(rp_per9_y, lg_ra9, er_share)) |>
    { \(d) if (is.null(opp_pred)) mutate(d, rp_opp = NA_real_) else left_join(d, opp_pred, by = c("pitcher", "game_pk")) }() |>
    mutate(era_eq_opp_pred = era_of(rp_opp, lg_ra9, er_share), era_eq_opp_q10 = NA_real_,
           era_eq_opp_q90 = NA_real_, era_eq_opp_y = era_eq_y) |>
    select(-lg_ra9, -er_share, -rp_opp)

  # ---- every rostered pitcher-day: projected runs allowed ----
  game_park <- o |> distinct(game_pk, pf_era)
  actual_runs <- o |> select(pitcher, game_pk, actual_runs = runs)
  days <- usage |>
    filter(season %in% seasons) |>
    select(-any_of("runs")) |>
    left_join(league_fit, by = "season") |>
    left_join(distinct(game_park, game_pk, .keep_all = TRUE), by = "game_pk") |>
    left_join(actual_runs, by = c("pitcher", "game_pk")) |>
    mutate(pf_era = coalesce(pf_era, 1),
           avg_ra = lg_ra9 / 9 * exp_ip_scaled * pf_era,
           exp_ra = pmax(0, avg_ra - coalesce(exp_runs_prevented_scaled, 0)),
           exp_ra_opp = pmax(0, avg_ra - coalesce(exp_runs_prevented_opp_scaled, 0)),
           era_eq = era_of(rp9, lg_ra9, er_share),
           era_eq_opp = era_of(rp9_opp, lg_ra9, er_share))

  # ---- games: each team's projection and what happened ----
  teams_in_game <- days |> distinct(game_pk, team)
  teams_in_game <- teams_in_game |>
    inner_join(teams_in_game, by = "game_pk", suffix = c("", "_opp"), relationship = "many-to-many") |>
    filter(team != team_opp) |>
    distinct(game_pk, team, opponent = team_opp)
  home_flag <- o |> distinct(game_pk, team, is_home)
  games <- days |>
    summarise(date = first(date), season = first(season),
              proj_ip = sum(exp_ip_scaled, na.rm = TRUE), proj_ra = sum(exp_ra, na.rm = TRUE),
              proj_ra_opp = sum(exp_ra_opp, na.rm = TRUE),
              act_ip = sum(innings * pitched, na.rm = TRUE), act_ra = sum(actual_runs, na.rm = TRUE),
              starter = first(name[is_starter == 1]),
              .by = c(game_pk, team)) |>
    left_join(teams_in_game, by = c("game_pk", "team")) |>
    left_join(distinct(home_flag, game_pk, team, .keep_all = TRUE), by = c("game_pk", "team"))

  # ---- write: one data file per season ----
  data_folder <- sub("\\.html$", "_data", file)
  dir.create(data_folder, recursive = TRUE, showWarnings = FALSE)
  r2 <- function(x) round(x, 2)
  r3 <- function(x) round(x, 3)
  for (s in seasons) {
    os <- outing_rows |> filter(season == s) |> arrange(game_date)
    out_cols <- list(p = os$pitcher, n = os$name, d = as.character(os$game_date), g = os$game_pk,
                     r = os$role, t = os$team, o = os$opponent, h = os$is_home)
    for (tg in names(explorer_targets)) {
      rnd <- if (tg %in% c("rs_per_bf", "k_pct", "bb_pct")) r3 else r2
      for (v in c("pred", "q10", "q90", "y")) {
        col <- paste0(tg, "_", v)
        out_cols[[col]] <- if (col %in% names(os)) rnd(os[[col]]) else rep(NA_real_, nrow(os))
      }
    }
    ds <- days |> filter(season == s)
    day_cols <- list(d = as.character(ds$date), g = ds$game_pk, t = ds$team, p = ds$pitcher, n = ds$name,
                     st = ds$is_starter, ch = r3(ds$p_pitch), ip = r2(ds$exp_ip_scaled),
                     xp = r2(ds$exp_runs_prevented_scaled), ra = r2(ds$exp_ra), rp = r2(ds$rp9),
                     ipi = r2(ds$ip_if_pitch),
                     erh = r2(ds$era_eq * ds$pf_era),   # ERA equivalent in that game's park
                     er = r2(ds$era_eq), rpo = r2(ds$rp9_opp), ero = r2(ds$era_eq_opp),
                     rao = r2(ds$exp_ra_opp),
                     pt = ds$pitched, aip = r2(ds$innings), arp = r2(ds$runs_prevented), ara = ds$actual_runs)
    gs <- games |> filter(season == s)
    game_cols <- list(g = gs$game_pk, d = as.character(gs$date), t = gs$team, o = gs$opponent, h = gs$is_home,
                      sp = gs$starter, pip = r2(gs$proj_ip), pra = r2(gs$proj_ra), prao = r2(gs$proj_ra_opp),
                      aip = r2(gs$act_ip), ara = gs$act_ra)
    payload <- jsonlite::toJSON(list(outings = out_cols, days = day_cols, games = game_cols),
                                na = "null", digits = NA)
    writeLines(enc2utf8(paste0("window.FE_DATA=window.FE_DATA||{};FE_DATA[", s, "]=", enc2utf8(payload), ";")),
               file.path(data_folder, paste0(s, ".js")), useBytes = TRUE)
  }

  # ---- the scoreboards, for the Scoreboard tab ----
  board <- forecast_board()
  scoreboard <- if (is.null(board)) NULL else board |>
    filter(!is.na(skill)) |>
    transmute(horizon, role, kind, model, target, skill = round(skill, 4))
  q_file2 <- results_file("quantiles")
  percentiles <- if (file.exists(q_file2)) {
    d <- readRDS(q_file2)
    list(shares = d |> summarise(share = round(sum(share_below * n) / sum(n), 3), .by = c(role, target, prob)),
         ranges = d |> distinct(role, target, season, coverage_80, coverage_98, n) |>
           summarise(range_80 = round(sum(coverage_80 * n) / sum(n), 3),
                     range_98 = round(sum(coverage_98 * n) / sum(n), 3), .by = c(role, target)))
  } else NULL
  usage_sb <- tryCatch(usage_board(), error = function(e) NULL)
  test_seasons <- sort(unique(readRDS(xgb_file)$scores$season))

  template <- readLines(file.path("R", "templates", "forecast_explorer.html"), warn = FALSE, encoding = "UTF-8")
  info <- list(seasons = seasons, data_folder = basename(data_folder), targets = as.list(explorer_targets),
               built = format(Sys.time(), "%B %d, %Y"),
               has_ranges = !is.null(quant),
               scoreboard = scoreboard, percentiles = percentiles, usage = usage_sb,
               test_seasons = test_seasons)
  html <- sub("/*INFO*/null", jsonlite::toJSON(info, auto_unbox = TRUE), paste(template, collapse = "\n"),
              fixed = TRUE)
  writeLines(html, file, useBytes = TRUE)
  message("Wrote ", file, " (", length(seasons), " seasons: ", paste(range(seasons), collapse = "-"), ")")
  invisible(file)
}
