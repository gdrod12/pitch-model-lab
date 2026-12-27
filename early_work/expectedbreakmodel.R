# Expected movement from arm angle: validate, test an alternative, save
# -------------------------------------------------------------------
# Needs statcast_<season>.rds from statcast_pitch_quality_data.R
#
# PART 1  Model 1 (kept): one linear model per pitch type
#           hb  ~ arm_angle   (horizontal break, in; negative = arm side)
#           ivb ~ arm_angle   (induced vertical break, in)
#         Fit on training pitchers, checked on held-out test pitchers.
#
# PART 2  Model 2 (experiment, FAILED): non-fastballs only,
#           break ~ arm_angle * fb_hb * fb_ivb * fb_type, stepwise by AIC
#         Adds the pitcher's primary fastball shape and type.
#         Result (2025): no meaningful improvement in test RMSE over
#         arm angle alone, so it is NOT used. The test still runs each
#         time and writes its results to model2_fastball_test_<season>.*
#         so the finding is documented and can be re-checked on new seasons.
#
# PART 3  Final: refit Model 1 on the FULL season (all pitchers), append
#         hb_exp, ivb_exp, hb_resid, ivb_resid to the season data, and
#         overwrite statcast_<season>.rds.

library(tidyverse)
library(broom)

season      <- 2025
min_pitches <- 500     # skip pitch types with too little data to fit

# Model 2 settings
min_pitchers_per_fb_type <- 10   # pitchers needed per (pitch type, fb type)
use_bic         <- TRUE        # stepwise criterion: FALSE = AIC, TRUE = BIC
meaningful_gain <- 0.25          # inches of test RMSE improvement that would
# count as Model 2 "working"

season_file <- paste0("statcast_", season, ".rds")

# Columns this script adds; dropped on load so it can be re-run safely
# on a file it has already written to
added_cols <- c("hb_exp", "ivb_exp", "hb_resid", "ivb_resid")

season_data <- readRDS(season_file) |>
  select(-any_of(added_cols))

rmse <- function(actual, pred) sqrt(mean((actual - pred)^2))
r2   <- function(actual, pred) {
  1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2)
}

# ---- Train / test split by pitcher (same split as the data script) ---------

set.seed(42)
test_pitchers <- season_data |>
  distinct(pitcher) |>
  slice_sample(prop = 0.2)

train <- season_data |> anti_join(test_pitchers, by = "pitcher")
test  <- season_data |> semi_join(test_pitchers, by = "pitcher")


# ===========================================================================
# PART 1: Model 1, break ~ arm angle (validated on test pitchers)
# ===========================================================================

# Fit hb ~ arm_angle and ivb ~ arm_angle for each pitch type.
# Returns one row per pitch type and target with coefficients and fit stats.
fit_arm_models <- function(df) {
  df |>
    select(pitch_type, arm_angle, hb, ivb) |>
    drop_na() |>
    filter(n() >= min_pitches, .by = pitch_type) |>
    pivot_longer(c(hb, ivb), names_to = "target", values_to = "break_in") |>
    nest(data = -c(pitch_type, target)) |>
    mutate(
      fit   = map(data, \(d) lm(break_in ~ arm_angle, data = d)),
      coefs = map(fit, \(m) tidy(m) |>
                    select(term, estimate) |>
                    pivot_wider(names_from = term, values_from = estimate)),
      stats = map(fit, \(m) glance(m) |>
                    select(r_squared = r.squared, n = nobs))
    ) |>
    select(pitch_type, target, coefs, stats) |>
    unnest(c(coefs, stats)) |>
    rename(intercept = `(Intercept)`, slope = arm_angle) |>
    arrange(target, desc(n))
}

# Add expected break and residuals using a coefficient table
add_expected_break <- function(df, coef_table) {
  coef_wide <- coef_table |>
    pivot_wider(id_cols = pitch_type, names_from = target,
                values_from = c(intercept, slope),
                names_glue = "{target}_{.value}")
  
  df |>
    left_join(coef_wide, by = "pitch_type") |>   # no model -> NA
    mutate(
      hb_exp    = hb_intercept  + hb_slope  * arm_angle,
      ivb_exp   = ivb_intercept + ivb_slope * arm_angle,
      hb_resid  = hb  - hb_exp,    # break beyond what his arm slot predicts
      ivb_resid = ivb - ivb_exp
    ) |>
    select(-ends_with(c("_intercept", "_slope")))
}

# ---- Fit on training pitchers ----------------------------------------------

coef_table_train <- fit_arm_models(train)

# slope = inches of break per 1 degree of arm angle
print(coef_table_train, n = Inf)

train <- add_expected_break(train, coef_table_train)
test  <- add_expected_break(test,  coef_table_train)

# ---- How well does arm angle alone predict break? (test pitchers) ----------

test_metrics <- test |>
  filter(!is.na(hb_exp), !is.na(ivb_exp)) |>
  summarise(
    n        = n(),
    hb_rmse  = rmse(hb, hb_exp),
    hb_r2    = r2(hb, hb_exp),
    ivb_rmse = rmse(ivb, ivb_exp),
    ivb_r2   = r2(ivb, ivb_exp),
    .by = pitch_type
  ) |>
  arrange(desc(n))

print(test_metrics, n = Inf)

# ---- Plot: break vs. arm angle with fitted lines ---------------------------

plot_sample <- train |>
  filter(!is.na(hb_exp)) |>
  slice_sample(n = 2000, by = pitch_type) |>    # keep the plot light
  pivot_longer(c(hb, ivb), names_to = "target", values_to = "break_in")

arm_plot <- ggplot(plot_sample, aes(arm_angle, break_in)) +
  geom_point(alpha = 0.08, size = 0.5) +
  geom_abline(data = coef_table_train,
              aes(intercept = intercept, slope = slope),
              colour = "firebrick", linewidth = 0.8) +
  facet_grid(target ~ pitch_type, scales = "free_y") +
  labs(x = "Arm angle (degrees)", y = "Break (inches)",
       title = paste(season, "break vs. arm angle by pitch type"),
       subtitle = "hb: negative = arm side (lefties mirrored)")

print(arm_plot)


# ===========================================================================
# PART 2: Model 2 experiment, arm angle x fastball shape (FAILED, not used)
# ===========================================================================
# Hypothesis: knowing a pitcher's primary fastball shape and type should
# help predict the break of his breaking balls and offspeed pitches.
# Test: compare held-out RMSE against Model 1 on the same pitches.

# ---- Each pitcher's primary fastball profile (season average) --------------

primary_fb <- season_data |>
  filter(pitch_group == "fastball") |>
  count(pitcher, game_year, pitch_type) |>
  slice_max(n, n = 1, by = c(pitcher, game_year), with_ties = FALSE) |>
  select(pitcher, game_year, fb_type = pitch_type)

fb_profiles <- season_data |>
  semi_join(primary_fb, by = join_by(pitcher, game_year, pitch_type == fb_type)) |>
  summarise(
    fb_hb  = mean(hb, na.rm = TRUE),
    fb_ivb = mean(ivb, na.rm = TRUE),
    .by = c(pitcher, game_year)
  ) |>
  left_join(primary_fb, by = c("pitcher", "game_year"))

# ---- Model input: non-fastballs only ---------------------------------------

fb_model_input <- train |>
  filter(pitch_group != "fastball") |>
  inner_join(fb_profiles, by = c("pitcher", "game_year")) |>
  select(pitcher, pitch_type, fb_type, arm_angle, fb_hb, fb_ivb, hb, ivb) |>
  drop_na() |>
  filter(n_distinct(pitcher) >= min_pitchers_per_fb_type,
         .by = c(pitch_type, fb_type)) |>
  filter(n() >= min_pitches, .by = pitch_type)

step_k <- function(n) if (use_bic) log(n) else 2

# ---- Fit: full interaction model, then stepwise selection -------------------

fb_models <- fb_model_input |>
  pivot_longer(c(hb, ivb), names_to = "target", values_to = "break_in") |>
  nest(data = -c(pitch_type, target)) |>
  mutate(
    fit = map(data, \(df) {
      full_formula <- if (n_distinct(df$fb_type) > 1) {
        break_in ~ arm_angle * fb_hb * fb_ivb * fb_type
      } else {
        break_in ~ arm_angle * fb_hb * fb_ivb
      }
      full <- lm(full_formula, data = df)
      step(full, direction = "both", k = step_k(nrow(df)), trace = 0)
    })
  )

fb_model_summary <- fb_models |>
  mutate(
    formula   = map_chr(fit, \(m) paste(deparse(formula(m), width.cutoff = 500),
                                        collapse = "")),
    n_terms   = map_int(fit, \(m) length(coef(m)) - 1L),
    r_squared = map_dbl(fit, \(m) summary(m)$r.squared),
    n         = map_int(fit, nobs)
  ) |>
  select(pitch_type, target, formula, n_terms, r_squared, n) |>
  arrange(target, desc(n))

# ---- Predict on test pitchers ----------------------------------------------

test_fb <- test |>
  filter(pitch_group != "fastball") |>
  inner_join(fb_profiles, by = c("pitcher", "game_year")) |>
  filter(!is.na(arm_angle), !is.na(fb_hb), !is.na(fb_ivb)) |>
  mutate(.row = row_number())

fb_preds <- fb_models |>
  select(pitch_type, target, fit) |>
  inner_join(nest(test_fb, newdata = -pitch_type), by = "pitch_type") |>
  mutate(pred = map2(fit, newdata, \(m, nd) {
    seen <- m$xlevels$fb_type           # skip fastball types not fit on
    if (!is.null(seen)) nd <- filter(nd, fb_type %in% seen)
    tibble(.row = nd$.row, pred = predict(m, newdata = nd))
  })) |>
  select(target, pred) |>
  unnest(pred) |>
  pivot_wider(names_from = target, values_from = pred,
              names_glue = "{target}_exp_fb")

test_fb <- test_fb |> left_join(fb_preds, by = ".row")

# ---- Compare with Model 1 on the same pitches ------------------------------

model_comparison <- test_fb |>
  filter(!is.na(hb_exp), !is.na(ivb_exp),
         !is.na(hb_exp_fb), !is.na(ivb_exp_fb)) |>
  summarise(
    n            = n(),
    hb_rmse_arm  = rmse(hb, hb_exp),
    hb_rmse_fb   = rmse(hb, hb_exp_fb),
    ivb_rmse_arm = rmse(ivb, ivb_exp),
    ivb_rmse_fb  = rmse(ivb, ivb_exp_fb),
    .by = pitch_type
  ) |>
  mutate(
    hb_gain  = hb_rmse_arm  - hb_rmse_fb,    # positive = Model 2 better
    ivb_gain = ivb_rmse_arm - ivb_rmse_fb
  ) |>
  arrange(desc(n))

# Pitch-weighted average improvement across all non-fastballs
overall_gain <- model_comparison |>
  summarise(
    hb_gain  = weighted.mean(hb_gain,  n),
    ivb_gain = weighted.mean(ivb_gain, n)
  )

model2_worked <- any(overall_gain > meaningful_gain)
verdict <- if (model2_worked) "PASSED" else "FAILED"

# ---- Document the result ---------------------------------------------------

report <- c(
  paste0("Model 2 experiment: arm angle x fastball shape/type (", season, ")"),
  paste0("Run: ", Sys.time()),
  "",
  "Question: does the pitcher's primary fastball profile (hb, ivb, type)",
  "improve predictions of non-fastball break beyond arm angle alone?",
  "",
  paste0("Verdict: ", verdict, "  (needed > ", meaningful_gain,
         " in average test RMSE improvement)"),
  sprintf("Average improvement, hb:  %+.3f in", overall_gain$hb_gain),
  sprintf("Average improvement, ivb: %+.3f in", overall_gain$ivb_gain),
  "",
  if (model2_worked) {
    "Model 2 cleared the bar; consider switching to it in Part 3."
  } else {
    "Model 2 is not used. Final expected break comes from Model 1 (arm angle only)."
  },
  "",
  "Test RMSE by pitch type (gain = Model 1 RMSE - Model 2 RMSE):",
  capture.output(print(model_comparison, n = Inf, width = Inf)),
  "",
  "Selected stepwise models:",
  capture.output(print(fb_model_summary, n = Inf, width = Inf))
)

writeLines(report, paste0("model2_fastball_test_", season, ".txt"))
write_csv(model_comparison, paste0("model2_fastball_test_", season, ".csv"))
message(paste(report[1:12], collapse = "\n"))

# ---- Plot: test RMSE, Model 1 vs. Model 2 ----------------------------------

comparison_plot <- model_comparison |>
  select(pitch_type, contains("rmse")) |>
  pivot_longer(-pitch_type,
               names_to = c("target", "model"),
               names_pattern = "(hb|ivb)_rmse_(arm|fb)",
               values_to = "rmse") |>
  mutate(model = factor(model, levels = c("arm", "fb"),
                        labels = c("Arm angle only",
                                   "Arm angle + fastball shape"))) |>
  ggplot(aes(pitch_type, rmse, fill = model)) +
  geom_col(position = "dodge") +
  facet_wrap(~ target, labeller = as_labeller(
    c(hb = "Horizontal break", ivb = "Induced vertical break"))) +
  labs(x = NULL, y = "Test RMSE (inches)", fill = NULL,
       title = paste0("Model 2 experiment (", verdict, "): ",
                      "does knowing the fastball help?"),
       subtitle = "Non-fastballs, held-out test pitchers; lower is better") +
  theme(legend.position = "bottom")

print(comparison_plot)
ggsave(paste0("model2_fastball_test_", season, ".png"), comparison_plot,
       width = 10, height = 6, dpi = 150)


# ===========================================================================
# PART 3: Final, refit Model 1 on the full season and save
# ===========================================================================
# The test split was only for validation. The final coefficients use
# every pitcher, then expected break and residuals are added to every pitch.

coef_table_final <- fit_arm_models(season_data)
write_csv(coef_table_final, paste0("arm_angle_coefs_", season, ".csv"))

season_data <- add_expected_break(season_data, coef_table_final)

saveRDS(season_data, season_file)    # overwrites statcast_<season>.rds

message("Saved ", season_file, " with ", paste(added_cols, collapse = ", "),
        " (", format(nrow(season_data), big.mark = ","), " pitches)")
