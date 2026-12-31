# Computational Statistics Project
# UK STATS19 - Road Accident Analysis 2025
# Role 5 - Outlier Diagnostics, Robust GLM & Sensitivity Analysis
#
# Input : data/processed/train.rds (training data only - test.rds is NOT used)
# Output: outputs/p5_*.rds / outputs/p5_*.csv, figures/p5_*.png
#
# NOTE: The model formula in section 1 is identical to baseline_formula
#       (model M3) in R/03_models_links.R. If Role 3 changes the model,
#       only `p5_formula` has to be replaced; all diagnostics and
#       comparisons are re-run automatically.

# 0. Load required packages

library(dplyr)
library(ggplot2)
library(here)
library(robustbase)

dir.create(here("outputs"), showWarnings = FALSE)
dir.create(here("figures"), showWarnings = FALSE)

P5_SEED     <- 2026     # seed for MCD and quantile residuals
P5_N_SUB    <- NULL     # NULL = full training set; e.g. 20000 = stratified
                        # subsample (glmrob runs in ~1 s on the full data,
                        # so no subsample is needed at the moment)
P5_TCC      <- 1.345    # Huber tuning constant for glmrob (Mqle)

# 1. Model formula (= baseline_formula of Role 3, model M3)
#
# Leakage rule (README): collision_severity, number_of_casualties,
# casualty_count, flag_extreme_casualty and the alternative target must
# NOT be used as predictors.

p5_formula <- severity_binary ~
  speed_limit_f +
  light_conditions +
  weather_conditions +
  road_surface_conditions +
  road_type +
  urban_or_rural_area +
  time_band +
  weekend +
  has_motorcycle +
  vehicle_count +
  mean_driver_age

# 2. Helper functions

#' Wilson confidence interval for a proportion
#' @param x number of successes
#' @param n number of trials
#' @param conf confidence level
#' @return named vector (estimate, lower, upper)
wilson_ci <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(estimate = p, lower = centre - half, upper = centre + half)
}

#' Randomised quantile residuals for a binary GLM (Dunn & Smyth, 1996)
#' Under a correctly specified model they are exactly N(0, 1).
#' @param fit fitted binomial glm
#' @param seed random seed for the uniform draw
#' @return numeric vector of residuals
quantile_residuals <- function(fit, seed = P5_SEED) {
  set.seed(seed)
  y <- fit$y
  mu <- fitted(fit)
  a <- ifelse(y == 1, 1 - mu, 0)   # F(y - 1)
  b <- ifelse(y == 1, 1, 1 - mu)   # F(y)
  qnorm(runif(length(y), a, b))
}

#' Tidy coefficient table for glm / glmrob objects
#' @param fit fitted model
#' @param model label of the model
#' @return data.frame with term, estimate, SE, p-value, odds ratio
coef_table <- function(fit, model) {
  s <- coef(summary(fit))
  data.frame(
    model = model,
    term = rownames(s),
    estimate = s[, 1],
    std_error = s[, 2],
    p_value = s[, 4],
    odds_ratio = exp(s[, 1]),
    row.names = NULL
  )
}

# 3. Load training data and derive model variables

train <- readRDS(here("data", "processed", "train.rds"))

# Variable coding and reference levels are identical to
# prepare_model_data() in R/03_models_links.R (Role 3), so that the
# coefficients can be compared directly with the Role 3 tables.

train <- train %>%
  mutate(
    speed_limit_f = factor(speed_limit, levels = c(20, 30, 40, 50, 60, 70)),
    time_band = cut(
      hour,
      breaks = c(-1, 5, 9, 15, 19, 23),
      labels = c("Night 0-5", "Morning 6-9", "Day 10-15",
                 "Evening 16-19", "Late 20-23")
    ),
    time_band = relevel(time_band, ref = "Day 10-15"),
    weekend = as.integer(day_of_week %in% c("Saturday", "Sunday")),
    road_type = relevel(road_type, ref = "Single carriageway"),
    light_conditions = relevel(light_conditions, ref = "Daylight"),
    weather_conditions = relevel(weather_conditions, ref = "Fine"),
    road_surface_conditions = relevel(road_surface_conditions, ref = "Dry"),
    urban_or_rural_area = relevel(urban_or_rural_area, ref = "Urban")
  )

print(dim(train))

# 4. Data-level outliers (no model needed, full training set)

train <- train %>%
  mutate(
    flag_vehicle_age = !is.na(mean_vehicle_age) & mean_vehicle_age > 50,
    flag_young_driver = !is.na(min_driver_age) & min_driver_age < 10,
    flag_many_vehicles = vehicle_count > 8
  )

flag_vars <- c(
  "flag_speed_limit", "flag_zero_vehicles", "flag_extreme_casualty",
  "flag_vehicle_age", "flag_young_driver", "flag_many_vehicles"
)

flag_summary <- do.call(rbind, lapply(flag_vars, function(v) {
  idx <- train[[v]]
  ci <- if (sum(idx) > 0) {
    wilson_ci(sum(train$severity_binary[idx]), sum(idx))
  } else {
    c(estimate = NA, lower = NA, upper = NA)
  }
  data.frame(
    flag = v,
    n = sum(idx),
    percent = round(100 * mean(idx), 3),
    ksi_rate = round(ci["estimate"], 3),
    ksi_lower = round(ci["lower"], 3),
    ksi_upper = round(ci["upper"], 3),
    row.names = NULL
  )
}))

overall_ksi <- wilson_ci(sum(train$severity_binary), nrow(train))

print(flag_summary)
print(round(overall_ksi, 3))

write.csv(flag_summary, here("outputs", "p5_flag_summary.csv"),
          row.names = FALSE)

# 5. Robust Mahalanobis distance on continuous vehicle/driver variables

md_vars <- c("mean_driver_age", "min_driver_age", "mean_vehicle_age")

md_data <- train %>%
  filter(if_all(all_of(md_vars), ~ !is.na(.x)))

md_x <- as.matrix(md_data[, md_vars])

cutoff <- qchisq(0.975, df = length(md_vars))

md_classic <- mahalanobis(md_x, colMeans(md_x), cov(md_x))

set.seed(P5_SEED)
mcd <- covMcd(md_x, alpha = 0.75)
md_robust <- mahalanobis(md_x, mcd$center, mcd$cov)

md_data <- md_data %>%
  mutate(
    md_classic = md_classic,
    md_robust = md_robust,
    out_classic = md_classic > cutoff,
    out_robust = md_robust > cutoff
  )

md_summary <- data.frame(
  method = c("Classical", "Robust (MCD)"),
  n_outliers = c(sum(md_data$out_classic), sum(md_data$out_robust)),
  percent = round(100 * c(mean(md_data$out_classic),
                          mean(md_data$out_robust)), 2),
  ksi_rate = round(c(mean(md_data$severity_binary[md_data$out_classic]),
                     mean(md_data$severity_binary[md_data$out_robust])), 3)
)

print(nrow(md_data))
print(md_summary)
print(sum(md_data$out_classic & !md_data$out_robust))

write.csv(md_summary, here("outputs", "p5_mahalanobis_summary.csv"),
          row.names = FALSE)

p_md <- ggplot(md_data, aes(sqrt(md_classic), sqrt(md_robust))) +
  geom_point(aes(colour = out_robust), alpha = 0.3, size = 0.7) +
  geom_hline(yintercept = sqrt(cutoff), linetype = "dashed") +
  geom_vline(xintercept = sqrt(cutoff), linetype = "dashed") +
  scale_colour_manual(values = c("grey60", "#D55E00"),
                      labels = c("No", "Yes"),
                      name = "Robust outlier") +
  labs(
    title = "Classical vs robust Mahalanobis distance",
    subtitle = paste("Driver and vehicle age, cut-off: sqrt of",
                     "chi-squared 97.5% quantile (df = 3)"),
    x = "Classical distance", y = "Robust distance (MCD)"
  ) +
  theme_minimal()

ggsave(here("figures", "p5_mahalanobis.png"), p_md,
       width = 7, height = 5, dpi = 150)

# 6. Before-after comparison: flagged observations vs core data

train <- train %>%
  left_join(
    md_data %>% select(collision_index, out_robust),
    by = "collision_index"
  ) %>%
  mutate(
    out_robust = coalesce(out_robust, FALSE),
    any_outlier = flag_speed_limit | flag_zero_vehicles |
      flag_extreme_casualty | flag_vehicle_age |
      flag_young_driver | flag_many_vehicles | out_robust
  )

profile_table <- train %>%
  group_by(group = if_else(any_outlier, "Flagged", "Core")) %>%
  summarise(
    n = n(),
    ksi_rate = mean(severity_binary),
    mean_speed_limit = mean(speed_limit),
    rural_share = mean(urban_or_rural_area == "Rural", na.rm = TRUE),
    dark_share = mean(light_conditions != "Daylight", na.rm = TRUE),
    motorcycle_share = mean(has_motorcycle, na.rm = TRUE),
    mean_vehicles = mean(vehicle_count),
    mean_driver_age = mean(mean_driver_age, na.rm = TRUE),
    mean_vehicle_age = mean(mean_vehicle_age, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric) & !n, ~ round(.x, 3)))

print(as.data.frame(profile_table))

write.csv(profile_table, here("outputs", "p5_profile_flagged_vs_core.csv"),
          row.names = FALSE)

# 7. Analysis data (optional stratified subsample)

train <- train %>%
  mutate(
    implausible = flag_vehicle_age | flag_young_driver | flag_many_vehicles
  )

if (is.null(P5_N_SUB)) {
  sub <- train
} else {
  set.seed(P5_SEED)
  sub <- train %>%
    group_by(severity_ordinal) %>%
    slice_sample(prop = P5_N_SUB / nrow(train)) %>%
    ungroup()
}

print(dim(sub))
print(prop.table(table(sub$severity_ordinal)))

# 8. Baseline GLM (complete cases)

model_vars <- all.vars(p5_formula)

sub_cc <- sub %>%
  filter(if_all(all_of(model_vars), ~ !is.na(.x)))

print(nrow(sub))
print(nrow(sub_cc))

fit_glm <- glm(p5_formula, family = binomial(link = "logit"),
               data = sub_cc)

print(summary(fit_glm))
print(fit_glm$iter)

# 9. Influence diagnostics

n_obs <- nobs(fit_glm)
p_par <- length(coef(fit_glm))

diag_df <- data.frame(
  collision_index = sub_cc$collision_index,
  y = fit_glm$y,
  fitted = fitted(fit_glm),
  eta = predict(fit_glm, type = "link"),
  dev_res = residuals(fit_glm, type = "deviance"),
  pearson_std = rstandard(fit_glm, type = "pearson"),
  quantile_res = quantile_residuals(fit_glm),
  hat = hatvalues(fit_glm),
  cooks = cooks.distance(fit_glm)
)

hat_cut <- 2 * p_par / n_obs
cook_cut <- 4 / n_obs

diag_df <- diag_df %>%
  mutate(
    high_leverage = hat > hat_cut,
    resid_outlier = abs(pearson_std) > 3,
    influential = cooks > cook_cut
  )

diag_summary <- data.frame(
  criterion = c(
    paste0("Leverage h_ii > 2p/n = ", signif(hat_cut, 3)),
    "|standardised Pearson residual| > 3",
    paste0("Cook's distance > 4/n = ", signif(cook_cut, 3)),
    "Cook's distance > 1",
    "Leverage and residual outlier"
  ),
  n = c(
    sum(diag_df$high_leverage),
    sum(diag_df$resid_outlier),
    sum(diag_df$influential),
    sum(diag_df$cooks > 1),
    sum(diag_df$high_leverage & diag_df$resid_outlier)
  )
) %>%
  mutate(percent = round(100 * n / n_obs, 2))

print(diag_summary)

write.csv(diag_summary, here("outputs", "p5_influence_summary.csv"),
          row.names = FALSE)

# 10. Diagnostic plots

# 10a. Deviance residuals vs linear predictor (equal-count binned means)
dev_bins <- diag_df %>%
  mutate(bin = ntile(eta, 30)) %>%
  group_by(bin) %>%
  summarise(eta = mean(eta), mean_res = mean(dev_res),
            se = sd(dev_res) / sqrt(n()), .groups = "drop")

p_dev <- ggplot(diag_df, aes(eta, dev_res)) +
  geom_point(alpha = 0.08, size = 0.5, colour = "grey40") +
  geom_pointrange(
    data = dev_bins,
    aes(y = mean_res, ymin = mean_res - 1.96 * se,
        ymax = mean_res + 1.96 * se),
    colour = "#0072B2", size = 0.3
  ) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Deviance residuals vs linear predictor",
    subtitle = paste("Grey: observations (bands for y = 0 / 1);",
                     "blue: 30 equal-count bin means, 95% CI"),
    x = "Linear predictor (log-odds)", y = "Deviance residual"
  ) +
  theme_minimal()

ggsave(here("figures", "p5_deviance_residuals.png"), p_dev,
       width = 7, height = 5, dpi = 150)

# 10b. Q-Q plot of randomised quantile residuals
p_qq <- ggplot(diag_df, aes(sample = quantile_res)) +
  stat_qq(alpha = 0.3, size = 0.6, colour = "grey40") +
  stat_qq_line(colour = "#D55E00") +
  labs(
    title = "Normal Q-Q plot of randomised quantile residuals",
    subtitle = "Approximately N(0, 1) if the model is correctly specified",
    x = "Theoretical quantiles", y = "Sample quantiles"
  ) +
  theme_minimal()

ggsave(here("figures", "p5_qq_quantile_residuals.png"), p_qq,
       width = 6, height = 5, dpi = 150)

# 10c. Calibration by deciles of fitted probability
calib <- diag_df %>%
  mutate(decile = ntile(fitted, 10)) %>%
  group_by(decile) %>%
  summarise(mean_fitted = mean(fitted), observed = mean(y),
            n = n(), .groups = "drop") %>%
  mutate(
    se = sqrt(observed * (1 - observed) / n),
    lower = observed - 1.96 * se,
    upper = observed + 1.96 * se
  )

p_cal <- ggplot(calib, aes(mean_fitted, observed)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(ymin = lower, ymax = upper), colour = "#0072B2") +
  labs(
    title = "Calibration of the baseline GLM (deciles)",
    x = "Mean predicted KSI probability", y = "Observed KSI rate"
  ) +
  coord_equal() +
  theme_minimal()

ggsave(here("figures", "p5_calibration.png"), p_cal,
       width = 6, height = 5, dpi = 150)

# 10d. Leverage vs standardised Pearson residuals, sized by Cook's distance
p_lev <- ggplot(diag_df, aes(hat, pearson_std)) +
  geom_point(aes(size = cooks, colour = influential), alpha = 0.5) +
  geom_vline(xintercept = hat_cut, linetype = "dashed") +
  geom_hline(yintercept = c(-3, 3), linetype = "dashed") +
  scale_colour_manual(values = c("grey60", "#D55E00"),
                      labels = c("No", "Yes"),
                      name = "Cook's D > 4/n") +
  scale_size_continuous(range = c(0.3, 4), name = "Cook's D") +
  labs(
    title = "Leverage vs standardised Pearson residuals",
    x = "Leverage (hat value)", y = "Standardised Pearson residual"
  ) +
  theme_minimal()

ggsave(here("figures", "p5_leverage_residuals.png"), p_lev,
       width = 7, height = 5, dpi = 150)

# 10e. Cook's distance index plot
p_cook <- diag_df %>%
  mutate(index = seq_along(cooks),
         outcome = factor(y, levels = c(0, 1), labels = c("Slight", "KSI"))) %>%
  ggplot(aes(index, cooks, colour = outcome)) +
  geom_segment(aes(xend = index, yend = 0), linewidth = 0.2) +
  geom_hline(yintercept = cook_cut, linetype = "dashed") +
  scale_colour_manual(values = c("grey60", "#D55E00"), name = NULL) +
  labs(
    title = "Cook's distance",
    subtitle = "Dashed line: 4/n; data ordered by severity (stratified split)",
    x = "Observation index", y = "Cook's distance"
  ) +
  theme_minimal()

ggsave(here("figures", "p5_cooks_distance.png"), p_cook,
       width = 7, height = 4, dpi = 150)

# 11. Profile of influential observations

sub_cc <- sub_cc %>%
  mutate(influential = diag_df$influential)

influential_profile <- sub_cc %>%
  group_by(group = if_else(influential, "Influential", "Other")) %>%
  summarise(
    n = n(),
    ksi_rate = mean(severity_binary),
    mean_speed_limit = mean(speed_limit),
    rural_share = mean(urban_or_rural_area == "Rural"),
    dark_share = mean(light_conditions != "Daylight"),
    motorcycle_share = mean(has_motorcycle),
    mean_vehicles = mean(vehicle_count),
    mean_driver_age = mean(mean_driver_age),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric) & !n, ~ round(.x, 3)))

print(as.data.frame(influential_profile))

write.csv(influential_profile,
          here("outputs", "p5_profile_influential.csv"),
          row.names = FALSE)

# 12. Trimmed GLM (Cook's D > 4/n removed) - cautionary variant
#
# In a binary GLM with a minority class, the observations with large
# Cook's distance are mainly KSI collisions in rare factor levels.
# Removing them removes the only KSI cases of these levels and leads to
# quasi-complete separation (estimates around -16 with huge SEs).

fit_trim <- glm(p5_formula, family = binomial(link = "logit"),
                data = sub_cc %>% filter(!influential))

print(summary(fit_trim))

trim_separation <- coef_table(fit_trim, "Trimmed GLM") %>%
  filter(abs(estimate) > 10 | std_error > 10)

print(trim_separation)

# 12b. Filtered GLM (implausible records removed, outcome-independent)
#
# Only plausibility flags that do not depend on the outcome are used:
# vehicle age > 50, youngest driver < 10, more than 8 vehicles.
# flag_extreme_casualty is NOT used, as it is related to the response.

fit_filt <- glm(p5_formula, family = binomial(link = "logit"),
                data = sub_cc %>% filter(!implausible))

print(sum(sub_cc$implausible))
print(summary(fit_filt))

# 13. Robust GLM (Mallows quasi-likelihood, Huber psi)

time_rob <- system.time(
  fit_rob <- glmrob(
    p5_formula,
    family = binomial(link = "logit"),
    data = sub_cc,
    method = "Mqle",
    weights.on.x = "hat",
    control = glmrobMqle.control(tcc = P5_TCC, maxit = 100)
  )
)

print(time_rob)
print(fit_rob$converged)
print(fit_rob$iter)
print(summary(fit_rob))

rob_weights <- data.frame(
  collision_index = sub_cc$collision_index,
  w_resid = fit_rob$w.r,
  w_x = fit_rob$w.x
)

print(summary(rob_weights$w_resid))
print(sum(rob_weights$w_resid < 1))
print(sum(rob_weights$w_resid < 0.5))

# 14. Sensitivity comparison: baseline vs filtered vs robust (vs trimmed)

coef_comparison <- bind_rows(
  coef_table(fit_glm, "Baseline GLM"),
  coef_table(fit_filt, "Filtered GLM"),
  coef_table(fit_rob, "Robust GLM"),
  coef_table(fit_trim, "Trimmed GLM (Cook > 4/n)")
)

coef_wide <- coef_comparison %>%
  select(model, term, estimate) %>%
  tidyr::pivot_wider(names_from = model, values_from = estimate) %>%
  mutate(
    change_filtered = `Filtered GLM` - `Baseline GLM`,
    change_robust = `Robust GLM` - `Baseline GLM`
  )

print(as.data.frame(coef_wide %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))))

# Largest absolute change relative to the baseline standard error
se_base <- coef_comparison %>%
  filter(model == "Baseline GLM") %>%
  select(term, se_base = std_error)

shift_summary <- coef_wide %>%
  left_join(se_base, by = "term") %>%
  summarise(
    max_shift_filtered_in_se = max(abs(change_filtered) / se_base),
    max_shift_robust_in_se = max(abs(change_robust) / se_base)
  )

print(shift_summary)

# Terms whose significance (5% level) changes between models
sig_change <- coef_comparison %>%
  select(model, term, p_value) %>%
  tidyr::pivot_wider(names_from = model, values_from = p_value) %>%
  filter(
    (`Baseline GLM` < 0.05) != (`Filtered GLM` < 0.05) |
      (`Baseline GLM` < 0.05) != (`Robust GLM` < 0.05)
  )

print(as.data.frame(sig_change))

write.csv(coef_comparison, here("outputs", "p5_coef_comparison.csv"),
          row.names = FALSE)

p_coef <- coef_comparison %>%
  filter(term != "(Intercept)", model != "Trimmed GLM (Cook > 4/n)") %>%
  ggplot(aes(x = estimate, y = term, colour = model)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_pointrange(
    aes(xmin = estimate - 1.96 * std_error,
        xmax = estimate + 1.96 * std_error),
    position = position_dodge(width = 0.6), size = 0.25
  ) +
  scale_colour_manual(values = c("#0072B2", "#E69F00", "#009E73")) +
  labs(
    title = "Sensitivity of coefficients: baseline vs filtered vs robust GLM",
    subtitle = "Log-odds estimates with 95% Wald intervals",
    x = "Estimate (log-odds)", y = NULL, colour = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(here("figures", "p5_coef_sensitivity.png"), p_coef,
       width = 8, height = 8, dpi = 150)

# 15. Save model objects and diagnostics

saveRDS(
  list(
    formula = p5_formula,
    fit_glm = fit_glm,
    fit_trim = fit_trim,
    fit_filt = fit_filt,
    fit_rob = fit_rob,
    trim_separation = trim_separation,
    shift_summary = shift_summary,
    diagnostics = diag_df,
    diag_summary = diag_summary,
    flag_summary = flag_summary,
    md_summary = md_summary,
    profile_table = profile_table,
    influential_profile = influential_profile,
    coef_comparison = coef_comparison,
    robust_weights = rob_weights,
    glmrob_time = time_rob[["elapsed"]],
    settings = list(seed = P5_SEED, n_sub = P5_N_SUB, tcc = P5_TCC)
  ),
  here("outputs", "p5_outliers_robust.rds")
)

print(list.files(here("outputs"), pattern = "^p5_"))
print(list.files(here("figures"), pattern = "^p5_"))

print("Role 5 outlier and robustness analysis completed.")
