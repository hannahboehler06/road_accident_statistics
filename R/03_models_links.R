# ==============================================================================
# Computational Statistics Project (107.258)
# Topic 6: Road Safety & Crash Severity (UK STATS19, 2025)
# Module 03: Binary GLMs, Link Comparison (5-Fold CV), Ordinal CLM,
#            Statistical Inference, AMEs & IRLS Convergence Diagnostics
#
# Input  : data/processed/train.rds (training partition only)
# Outputs: outputs/03_cv_folds.rds
#          outputs/03_models_links.rds
#          outputs/03_cv_link_metrics.csv
#          outputs/03_inference_or_ame.csv
#          outputs/03_ordinal_po_summary.csv
#          outputs/03_irls_convergence_log.csv
# Figures: figures/03_link_calibration.png
#          figures/03_link_cv_comparison.png
#          figures/03_forest_or_ame.png
#          figures/03_proportional_odds.png
# ==============================================================================

# 0. Packages, Constants & Output Directories ----------------------------------

suppressPackageStartupMessages({
  library(here)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(ggplot2)
  library(broom)
  library(car)
  library(lmtest)
  library(MASS)
  library(ordinal)
  library(marginaleffects)
  library(pROC)
  library(PRROC)
  library(patchwork)
})

# Resolve namespace conflicts explicitly in favor of dplyr
select <- dplyr::select
filter <- dplyr::filter

SEED_CV <- 42L
K_FOLDS <- 5L
PROB_CLIP <- 1e-15
NOMINAL_TEST_TIMEOUT_SEC <- 90
NOMINAL_TEST_SUBSAMPLE_N <- 15000L

OKABE_ITO <- c(
  blue = "#0072B2",
  vermillion = "#D55E00",
  orange = "#E69F00",
  green = "#009E73",
  grey = "grey60"
)

LINK_COLORS <- c(
  "Logit" = "#0072B2",
  "Probit" = "#D55E00",
  "Cloglog" = "#009E73"
)

dir.create(here("outputs"), recursive = TRUE, showWarnings = FALSE)
dir.create(here("figures"), recursive = TRUE, showWarnings = FALSE)

# 1. Helper Functions ----------------------------------------------------------

#' Create Randomly Stratified Cross-Validation Folds
#'
#' Assigns observations randomly to k folds stratified by the specified target
#' column. Because the training data are ordered by severity, random shuffling
#' within each stratum guarantees balanced KSI and Fatal proportions per fold.
#'
#' @param data A data frame containing `collision_index` and `strata_col`.
#' @param strata_col Character scalar giving the stratification column name.
#' @param k Integer number of cross-validation folds.
#' @param seed Integer random seed for reproducibility.
#' @return A tibble with columns `collision_index` and `fold` (integer 1..k).
create_stratified_folds <- function(data,
                                    strata_col = "severity_ordinal",
                                    k = K_FOLDS,
                                    seed = SEED_CV) {
  set.seed(seed)
  data %>%
    select(collision_index, all_of(strata_col)) %>%
    group_by(.data[[strata_col]]) %>%
    mutate(fold = sample(rep(seq_len(k), length.out = n()))) %>%
    ungroup() %>%
    select(collision_index, fold)
}

#' Prepare Modeling Features and Reference Levels
#'
#' Applies consistent feature engineering on the training dataset: factorized
#' speed limit (reference "20"), five time-of-day bands (reference "Day 10-15"),
#' binary weekend indicator, and re-leveled road type (reference
#' "Single carriageway", the modal category at 73.1%).
#'
#' @param raw_train A data frame loaded from `data/processed/train.rds`.
#' @return A data frame augmented with modeling features and explicit reference
#'   levels.
prepare_model_data <- function(raw_train) {
  raw_train %>%
    mutate(
      speed_limit_f = factor(
        speed_limit,
        levels = c(20, 30, 40, 50, 60, 70)
      ),
      time_band = cut(
        hour,
        breaks = c(-1, 5, 9, 15, 19, 23),
        labels = c(
          "Night 0-5",
          "Morning 6-9",
          "Day 10-15",
          "Evening 16-19",
          "Late 20-23"
        )
      ),
      time_band = relevel(time_band, ref = "Day 10-15"),
      weekend = as.integer(day_of_week %in% c("Saturday", "Sunday")),
      road_type = relevel(road_type, ref = "Single carriageway"),
      light_conditions = relevel(light_conditions, ref = "Daylight"),
      weather_conditions = relevel(weather_conditions, ref = "Fine"),
      road_surface_conditions = relevel(road_surface_conditions, ref = "Dry"),
      urban_or_rural_area = relevel(urban_or_rural_area, ref = "Urban")
    )
}

#' Prepare Complete Dataset for Missingness Sensitivity Analysis
#'
#' Retains all 81,218 training observations by encoding missing categorical
#' values as an explicit `"Missing"` level, encoding `has_motorcycle` as a
#' 3-level factor (`"No"`, `"Yes"`, `"Missing"`), and imputing missing
#' `mean_driver_age` with the training-set median plus a binary missingness
#' indicator.
#'
#' @param data_prepared Output of `prepare_model_data()`.
#' @return A list with `data` (complete 81,218-row data frame) and
#'   `median_driver_age` (numeric scalar).
prepare_missingness_sensitivity_data <- function(data_prepared) {
  add_missing_level <- function(f) {
    ref_lvl <- levels(f)[1]
    x <- as.character(f)
    x[is.na(x)] <- "Missing"
    lvls <- unique(c(levels(f), "Missing"))
    relevel(factor(x, levels = lvls), ref = ref_lvl)
  }

  median_age <- median(data_prepared$mean_driver_age, na.rm = TRUE)

  sens_df <- data_prepared %>%
    mutate(
      light_conditions = add_missing_level(light_conditions),
      weather_conditions = add_missing_level(weather_conditions),
      road_surface_conditions = add_missing_level(road_surface_conditions),
      road_type = add_missing_level(road_type),
      urban_or_rural_area = add_missing_level(urban_or_rural_area),
      has_motorcycle_f = case_when(
        is.na(has_motorcycle) ~ "Missing",
        has_motorcycle == 1L ~ "Yes",
        TRUE ~ "No"
      ),
      has_motorcycle_f = factor(
        has_motorcycle_f,
        levels = c("No", "Yes", "Missing")
      ),
      mean_driver_age_missing = as.integer(is.na(mean_driver_age)),
      mean_driver_age_imp = ifelse(
        is.na(mean_driver_age),
        median_age,
        mean_driver_age
      )
    )

  list(data = sens_df, median_driver_age = median_age)
}

#' Fit a Model While Capturing All Runtime Warnings
#'
#' Evaluates an expression and collects any warning messages raised during
#' fitting without suppressing them silently.
#'
#' @param expr An unevaluated model-fitting expression.
#' @return A list with elements `fit` (returned object) and `warnings`
#'   (character vector of captured warning messages).
fit_with_warning_capture <- function(expr) {
  captured_warnings <- character(0)
  fit_obj <- withCallingHandlers(
    expr,
    warning = function(w) {
      captured_warnings <<- c(captured_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(fit = fit_obj, warnings = unique(captured_warnings))
}

#' Compute Wilson Score Confidence Interval for a Binomial Proportion
#'
#' @param x Integer number of positive events.
#' @param n Integer total number of trials.
#' @param conf Numeric confidence level (default 0.95).
#' @return Named numeric vector with elements `estimate`, `lower`, `upper`.
wilson_ci <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2)
  p <- x / n
  denom <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / denom
  half <- (z / denom) * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))
  c(estimate = p, lower = max(0, centre - half), upper = min(1, centre + half))
}

#' Compute Binary Classification and Probabilistic Performance Metrics
#'
#' Evaluates PR-AUC (primary metric), ROC-AUC, clipped log-loss, Brier score,
#' and thresholded Recall, Precision, and F1 at both 0.50 and a training-fold
#' prevalence threshold.
#'
#' @param y Integer vector of observed binary outcomes (0/1).
#' @param p_hat Numeric vector of predicted probabilities in (0, 1).
#' @param thresh_prev Numeric prevalence threshold computed solely on the
#'   training fold.
#' @return A single-row tibble of evaluation metrics.
compute_binary_metrics <- function(y, p_hat, thresh_prev) {
  p_clip <- pmin(pmax(p_hat, PROB_CLIP), 1 - PROB_CLIP)

  pr_obj <- PRROC::pr.curve(
    scores.class0 = p_hat[y == 1L],
    scores.class1 = p_hat[y == 0L],
    curve = FALSE
  )
  roc_obj <- pROC::roc(
    response = y,
    predictor = p_hat,
    levels = c(0, 1),
    direction = "<",
    quiet = TRUE
  )

  log_loss <- -mean(y * log(p_clip) + (1 - y) * log(1 - p_clip))
  brier <- mean((y - p_hat)^2)

  thresh_metrics <- function(thr) {
    pred <- as.integer(p_hat >= thr)
    tp <- sum(pred == 1L & y == 1L)
    fp <- sum(pred == 1L & y == 0L)
    fn <- sum(pred == 0L & y == 1L)
    rec <- if ((tp + fn) > 0) tp / (tp + fn) else NA_real_
    prec <- if ((tp + fp) > 0) tp / (tp + fp) else NA_real_
    f1 <- if (!is.na(rec) && !is.na(prec) && (rec + prec) > 0) {
      2 * prec * rec / (prec + rec)
    } else {
      NA_real_
    }
    list(recall = rec, precision = prec, f1 = f1)
  }

  m50 <- thresh_metrics(0.50)
  mp <- thresh_metrics(thresh_prev)

  tibble(
    pr_auc = pr_obj$auc.integral,
    roc_auc = as.numeric(pROC::auc(roc_obj)),
    log_loss = log_loss,
    brier = brier,
    prevalence = mean(y),
    recall_050 = m50$recall,
    precision_050 = m50$precision,
    f1_050 = m50$f1,
    thresh_prev = thresh_prev,
    recall_prev = mp$recall,
    precision_prev = mp$precision,
    f1_prev = mp$f1
  )
}

#' Extract IRLS / Optimization Convergence Diagnostics for GLM or CLM
#'
#' @param fit Fitted `glm` or `clm` object.
#' @param model_name Character identifier of the model.
#' @param warnings_vec Character vector of warnings captured during fitting.
#' @param cv_iter_min Optional numeric minimum CV iterations (NA if not CV).
#' @param cv_iter_max Optional numeric maximum CV iterations (NA if not CV).
#' @return A single-row tibble with standardized numerical diagnostics.
extract_convergence_row <- function(fit,
                                    model_name,
                                    warnings_vec = character(0),
                                    cv_iter_min = NA_integer_,
                                    cv_iter_max = NA_integer_) {
  warn_str <- if (length(warnings_vec) == 0L) {
    "None"
  } else {
    paste(warnings_vec, collapse = " | ")
  }

  if (inherits(fit, "glm")) {
    sm <- summary(fit)
    cf <- coef(fit)
    se <- sm$coefficients[, "Std. Error"]
    cond_num <- tryCatch(
      kappa(qr.R(fit$qr)),
      error = function(e) NA_real_
    )
    tibble(
      model = model_name,
      family_link = paste0(fit$family$family, " (", fit$family$link, ")"),
      n_obs = as.integer(nobs(fit)),
      n_params = as.integer(length(cf)),
      converged = isTRUE(fit$converged),
      iterations = as.integer(fit$iter),
      cv_iter_min = as.integer(cv_iter_min),
      cv_iter_max = as.integer(cv_iter_max),
      epsilon_tol = fit$control$epsilon,
      boundary = isTRUE(fit$boundary),
      max_abs_coef = max(abs(cf), na.rm = TRUE),
      max_se = max(se, na.rm = TRUE),
      condition_number = as.numeric(cond_num),
      warnings = warn_str
    )
  } else if (inherits(fit, "clm")) {
    cf <- coef(fit)
    se <- sqrt(diag(vcov(fit)))
    conv_code <- fit$convergence$code
    iter_val <- fit$niter
    if (is.null(iter_val) && !is.null(fit$convergence$iterations)) {
      iter_val <- fit$convergence$iterations
    }
    iter_scalar <- if (length(iter_val) >= 1L) {
      as.integer(iter_val[1])
    } else {
      NA_integer_
    }
    cond_h <- suppressWarnings(as.numeric(fit$info$cond.H))
    if (length(cond_h) == 0L || is.na(cond_h)) {
      cond_h <- suppressWarnings(as.numeric(fit$cond.H))
    }
    if (length(cond_h) == 0L) cond_h <- NA_real_
    tol_val <- if (!is.null(fit$control$gradTol)) {
      fit$control$gradTol
    } else {
      NA_real_
    }
    tibble(
      model = model_name,
      family_link = paste0("ordinal clm (", fit$link, ")"),
      n_obs = as.integer(nobs(fit)),
      n_params = as.integer(length(cf)),
      converged = isTRUE(conv_code == 0L),
      iterations = iter_scalar,
      cv_iter_min = NA_integer_,
      cv_iter_max = NA_integer_,
      epsilon_tol = as.numeric(tol_val),
      boundary = FALSE,
      max_abs_coef = max(abs(cf), na.rm = TRUE),
      max_se = max(se, na.rm = TRUE),
      condition_number = cond_h,
      warnings = warn_str
    )
  } else {
    stop("Unsupported model class in extract_convergence_row().")
  }
}

#' Strip Heavy Data Slots from Fitted GLM/CLM Objects for Compact Export
#'
#' Removes per-observation vectors, training data copies, and captured
#' environments while preserving all slots required by
#' `predict(..., newdata = ..., type = "response")` for binary GLMs and
#' parameter summaries for CLMs.
#'
#' @param fit A fitted `glm` or `clm` model object.
#' @return A lightweight stripped version of `fit`.
strip_model_for_export <- function(fit) {
  if (inherits(fit, "glm")) {
    fit$y <- NULL
    fit$model <- NULL
    fit$residuals <- NULL
    fit$fitted.values <- NULL
    fit$effects <- NULL
    fit$linear.predictors <- NULL
    fit$weights <- NULL
    fit$prior.weights <- NULL
    fit$data <- NULL
    if (!is.null(fit$qr) && is.list(fit$qr)) {
      fit$qr$qr <- NULL
    }
    if (!is.null(fit$terms)) {
      attr(fit$terms, ".Environment") <- baseenv()
    }
    if (!is.null(fit$formula)) {
      attr(fit$formula, ".Environment") <- baseenv()
    }
    return(fit)
  }

  if (inherits(fit, "clm")) {
    fit$model <- NULL
    fit$y <- NULL
    fit$fitted.values <- NULL
    fit$weights <- NULL
    fit$offset <- NULL
    fit$S <- NULL
    if (!is.null(fit$terms)) {
      attr(fit$terms, ".Environment") <- baseenv()
    }
    if (!is.null(fit$formula)) {
      attr(fit$formula, ".Environment") <- baseenv()
    }
    return(fit)
  }

  fit
}

#' Format Raw Model Term Names into Publication-Ready English Labels
#'
#' @param term Character vector of GLM/CLM coefficient names.
#' @return Character vector of readable labels.
format_term_label <- function(term) {
  label_map <- c(
    "speed_limit_f30" = "Speed limit: 30 mph (vs. 20)",
    "speed_limit_f40" = "Speed limit: 40 mph (vs. 20)",
    "speed_limit_f50" = "Speed limit: 50 mph (vs. 20)",
    "speed_limit_f60" = "Speed limit: 60 mph (vs. 20)",
    "speed_limit_f70" = "Speed limit: 70 mph (vs. 20)",
    "light_conditionsDarkness - lights lit" = "Light: Darkness, lights lit (vs. Daylight)",
    "light_conditionsDarkness - lights unlit" = "Light: Darkness, lights unlit (vs. Daylight)",
    "light_conditionsDarkness - no lighting" = "Light: Darkness, no lighting (vs. Daylight)",
    "light_conditionsDarkness - lighting unknown" = "Light: Darkness, unknown (vs. Daylight)",
    "weather_conditionsRain" = "Weather: Rain (vs. Fine)",
    "weather_conditionsFine with high winds" = "Weather: Fine + high winds (vs. Fine)",
    "weather_conditionsRain with high winds" = "Weather: Rain + high winds (vs. Fine)",
    "weather_conditionsOther" = "Weather: Other (vs. Fine)",
    "road_surface_conditionsWet or damp" = "Surface: Wet or damp (vs. Dry)",
    "road_surface_conditionsFrost or ice" = "Surface: Frost or ice (vs. Dry)",
    "road_surface_conditionsOther" = "Surface: Other (vs. Dry)",
    "road_typeRoundabout" = "Road: Roundabout (vs. Single cway)",
    "road_typeOne way street" = "Road: One-way street (vs. Single cway)",
    "road_typeDual carriageway" = "Road: Dual carriageway (vs. Single cway)",
    "road_typeSlip road" = "Road: Slip road (vs. Single cway)",
    "urban_or_rural_areaRural" = "Area: Rural (vs. Urban)",
    "time_bandNight 0-5" = "Time: Night 00-05 (vs. Day 10-15)",
    "time_bandMorning 6-9" = "Time: Morning 06-09 (vs. Day 10-15)",
    "time_bandEvening 16-19" = "Time: Evening 16-19 (vs. Day 10-15)",
    "time_bandLate 20-23" = "Time: Late 20-23 (vs. Day 10-15)",
    "weekend" = "Weekend (Sat/Sun vs. Weekday)",
    "has_motorcycle" = "Motorcycle involved (Yes vs. No)",
    "vehicle_count" = "Number of vehicles (+1 vehicle)",
    "mean_driver_age" = "Mean driver age (+1 year)"
  )
  out <- unname(label_map[term])
  ifelse(is.na(out), term, out)
}

#' Map marginaleffects `avg_slopes()` Output to GLM Term Names
#'
#' Aligns `marginaleffects::avg_slopes()` rows (`term` + `contrast`) with
#' standard `glm` coefficient names so odds ratios and AMEs can be joined
#' unambiguously.
#'
#' @param slopes_df Data frame returned by `marginaleffects::avg_slopes()`.
#' @return A tibble with `glm_term`, `variable`, `contrast`, `ame_pp`,
#'   `ame_se_pp`, `ame_low_pp`, `ame_high_pp`, and `ame_p_value`.
tidy_ame_table <- function(slopes_df) {
  factor_vars <- c(
    "speed_limit_f",
    "light_conditions",
    "weather_conditions",
    "road_surface_conditions",
    "road_type",
    "urban_or_rural_area",
    "time_band"
  )

  # Extract bare vectors to avoid carrying marginaleffects model/data attributes
  term_vec <- as.character(slopes_df$term)
  contrast_clean <- gsub("^mean\\(|\\)$", "", as.character(slopes_df$contrast))
  level_part <- sub(
    " - (20|Daylight|Fine|Dry|Single carriageway|Urban|Day 10-15)$",
    "",
    contrast_clean
  )
  glm_term <- ifelse(
    term_vec %in% factor_vars,
    paste0(term_vec, level_part),
    term_vec
  )

  tibble(
    glm_term = glm_term,
    variable = term_vec,
    contrast = contrast_clean,
    ame_pp = as.numeric(slopes_df$estimate) * 100,
    ame_se_pp = as.numeric(slopes_df$std.error) * 100,
    ame_low_pp = as.numeric(slopes_df$conf.low) * 100,
    ame_high_pp = as.numeric(slopes_df$conf.high) * 100,
    ame_p_value = as.numeric(slopes_df$p.value)
  )
}

# ==============================================================================
# 2. Data Loading, Stratified CV Folds & Final Baseline Formula
# ==============================================================================

message("[1/8] Loading training data and creating stratified 5-fold CV split...")

train_raw <- readRDS(here("data", "processed", "train.rds"))
stopifnot(nrow(train_raw) == 81218L, ncol(train_raw) == 26L)

# Draw 5 stratified folds on the full training set (n = 81,218) so that
# downstream models with or without imputation share identical fold assignments.
cv_folds <- create_stratified_folds(
  data = train_raw,
  strata_col = "severity_ordinal",
  k = K_FOLDS,
  seed = SEED_CV
)
saveRDS(cv_folds, here("outputs", "03_cv_folds.rds"))

train_prep <- prepare_model_data(train_raw) %>%
  left_join(cv_folds, by = "collision_index")

stopifnot(!anyNA(train_prep$fold))

# Data-driven predictor exclusions documented for transparency:
# - min_driver_age: excluded due to strong collinearity with mean_driver_age
#   (Pearson r = 0.8819, VIF = 5.94 vs. 5.81 in pre-modeling GVIF diagnostics).
# - mean_vehicle_age: excluded because 11.19% missing values (9,085 rows)
#   would drop an additional 5,517 complete cases (-6.79 percentage points).
# - Leakage variables (collision_severity, number_of_casualties, casualty_count,
#   flag_extreme_casualty) are strictly excluded from all predictors.
excluded_predictors_rationale <- tibble(
  predictor = c("min_driver_age", "mean_vehicle_age"),
  reason = c(
    "Strong collinearity with mean_driver_age (r = 0.8819, VIF = 5.94 vs. 5.81)",
    "High missingness (11.19%, 9,085 NAs) reducing complete cases from 90.39% to 83.60%"
  )
)

baseline_predictors <- c(
  "speed_limit_f",
  "light_conditions",
  "weather_conditions",
  "road_surface_conditions",
  "road_type",
  "urban_or_rural_area",
  "time_band",
  "weekend",
  "has_motorcycle",
  "vehicle_count",
  "mean_driver_age"
)

baseline_formula <- as.formula(
  paste("severity_binary ~", paste(baseline_predictors, collapse = " + "))
)

ordinal_formula <- as.formula(
  paste("severity_ordinal ~", paste(baseline_predictors, collapse = " + "))
)

reference_levels <- list(
  speed_limit_f = levels(train_prep$speed_limit_f)[1],
  light_conditions = levels(train_prep$light_conditions)[1],
  weather_conditions = levels(train_prep$weather_conditions)[1],
  road_surface_conditions = levels(train_prep$road_surface_conditions)[1],
  road_type = levels(train_prep$road_type)[1],
  urban_or_rural_area = levels(train_prep$urban_or_rural_area)[1],
  time_band = levels(train_prep$time_band)[1],
  weekend = "0 (Weekday)",
  has_motorcycle = "0 (No motorcycle)"
)

train_cc <- train_prep %>%
  filter(if_all(all_of(c("severity_binary", "severity_ordinal", baseline_predictors)), ~ !is.na(.x)))

stopifnot(nrow(train_cc) == 73413L)

# Verify fold stratification balance on full train and complete cases
fold_balance_full <- train_prep %>%
  group_by(fold) %>%
  summarise(
    n = n(),
    ksi_rate = mean(severity_binary),
    fatal_n = sum(severity_ordinal == "Fatal"),
    fatal_rate = mean(severity_ordinal == "Fatal"),
    .groups = "drop"
  )

fold_balance_cc <- train_cc %>%
  group_by(fold) %>%
  summarise(
    n = n(),
    ksi_rate = mean(severity_binary),
    fatal_n = sum(severity_ordinal == "Fatal"),
    fatal_rate = mean(severity_ordinal == "Fatal"),
    .groups = "drop"
  )

# ==============================================================================
# 3. Stepwise Binary GLM Ladder (M0-M3), GVIF & Missingness Sensitivity
# ==============================================================================

message("[2/8] Fitting binary GLM ladder (M0-M3), GVIF, and missingness sensitivity...")

f_m0 <- severity_binary ~ 1
f_m1 <- severity_binary ~ speed_limit_f
f_m2 <- severity_binary ~ speed_limit_f + light_conditions +
  weather_conditions + road_surface_conditions + road_type +
  urban_or_rural_area + time_band + weekend
f_m3 <- baseline_formula

res_m0 <- fit_with_warning_capture(glm(f_m0, family = binomial(link = "logit"), data = train_cc))
res_m1 <- fit_with_warning_capture(glm(f_m1, family = binomial(link = "logit"), data = train_cc))
res_m2 <- fit_with_warning_capture(glm(f_m2, family = binomial(link = "logit"), data = train_cc))
res_m3 <- fit_with_warning_capture(glm(f_m3, family = binomial(link = "logit"), data = train_cc))

fit_m0 <- res_m0$fit
fit_m1 <- res_m1$fit
fit_m2 <- res_m2$fit
fit_m3 <- res_m3$fit

lrt_ladder <- lmtest::lrtest(fit_m0, fit_m1, fit_m2, fit_m3)
ll_null <- as.numeric(logLik(fit_m0))

model_ladder <- tibble(
  model = c("M0_null", "M1_univariate", "M2_environment", "M3_baseline"),
  description = c(
    "Intercept only",
    "Speed limit only",
    "Environment, road & time predictors (8)",
    "Full baseline formula (+ vehicle & driver, 11)"
  ),
  n_obs = c(nobs(fit_m0), nobs(fit_m1), nobs(fit_m2), nobs(fit_m3)),
  n_params = c(
    length(coef(fit_m0)),
    length(coef(fit_m1)),
    length(coef(fit_m2)),
    length(coef(fit_m3))
  ),
  log_lik = c(
    as.numeric(logLik(fit_m0)),
    as.numeric(logLik(fit_m1)),
    as.numeric(logLik(fit_m2)),
    as.numeric(logLik(fit_m3))
  ),
  aic = c(AIC(fit_m0), AIC(fit_m1), AIC(fit_m2), AIC(fit_m3)),
  bic = c(BIC(fit_m0), BIC(fit_m1), BIC(fit_m2), BIC(fit_m3)),
  mcfadden_r2 = 1 - log_lik / ll_null,
  lrt_df = c(NA_real_, lrt_ladder$Df[-1]),
  lrt_chisq = c(NA_real_, lrt_ladder$Chisq[-1]),
  lrt_p_value = c(NA_real_, lrt_ladder$`Pr(>Chisq)`[-1])
)

# GVIF on M3_baseline
vif_raw <- car::vif(fit_m3)
gvif_table <- tibble(
  predictor = rownames(vif_raw),
  gvif = as.numeric(vif_raw[, "GVIF"]),
  df = as.integer(vif_raw[, "Df"]),
  gvif_adj = as.numeric(vif_raw[, "GVIF^(1/(2*Df))"])
) %>%
  arrange(desc(gvif_adj))

# Missingness sensitivity check on all n = 81,218 training observations
sens_prep <- prepare_missingness_sensitivity_data(train_prep)
train_sens <- sens_prep$data

f_missing_sens <- severity_binary ~
  speed_limit_f +
  light_conditions +
  weather_conditions +
  road_surface_conditions +
  road_type +
  urban_or_rural_area +
  time_band +
  weekend +
  has_motorcycle_f +
  vehicle_count +
  mean_driver_age_imp +
  mean_driver_age_missing

res_sens <- fit_with_warning_capture(
  glm(f_missing_sens, family = binomial(link = "logit"), data = train_sens)
)
fit_missing_sens <- res_sens$fit

# Map sensitivity terms back to M3_baseline term names for direct OR comparison
tidy_m3_base <- broom::tidy(fit_m3, conf.int = FALSE) %>%
  mutate(
    or_baseline = exp(estimate),
    p_baseline = p.value
  ) %>%
  select(term, est_baseline = estimate, se_baseline = std.error, or_baseline, p_baseline)

tidy_sens <- broom::tidy(fit_missing_sens, conf.int = FALSE) %>%
  mutate(
    term_mapped = case_when(
      term == "has_motorcycle_fYes" ~ "has_motorcycle",
      term == "mean_driver_age_imp" ~ "mean_driver_age",
      TRUE ~ term
    ),
    or_sensitivity = exp(estimate),
    p_sensitivity = p.value
  ) %>%
  select(
    term = term_mapped,
    est_sensitivity = estimate,
    se_sensitivity = std.error,
    or_sensitivity,
    p_sensitivity
  )

missingness_sensitivity <- tidy_m3_base %>%
  inner_join(tidy_sens, by = "term") %>%
  filter(term != "(Intercept)") %>%
  mutate(
    label = format_term_label(term),
    or_ratio = or_sensitivity / or_baseline,
    pct_or_diff = (or_ratio - 1) * 100,
    same_direction = sign(est_baseline) == sign(est_sensitivity),
    same_sig_05 = (p_baseline < 0.05) == (p_sensitivity < 0.05)
  )

# ==============================================================================
# 4. Empirical Link Comparison in 5-Fold CV (Logit, Probit, Cloglog)
# ==============================================================================

message("[3/8] Running 5-fold stratified CV link comparison (logit, probit, cloglog)...")

links <- c("logit", "probit", "cloglog")
link_labels <- c(logit = "Logit", probit = "Probit", cloglog = "Cloglog")

# Fit full complete-case binary GLMs for all 3 links
full_binary_fits <- list()
full_binary_warnings <- list()

full_binary_fits[["logit"]] <- fit_m3
full_binary_warnings[["logit"]] <- res_m3$warnings

for (lnk in c("probit", "cloglog")) {
  res_lnk <- fit_with_warning_capture(
    glm(baseline_formula, family = binomial(link = lnk), data = train_cc)
  )
  full_binary_fits[[lnk]] <- res_lnk$fit
  full_binary_warnings[[lnk]] <- res_lnk$warnings
}

# 5-fold CV loop
cv_fold_rows <- list()
oof_pred_list <- list()
cv_iter_tracker <- list()

for (lnk in links) {
  oof_vec <- numeric(nrow(train_cc))
  fold_iters <- integer(K_FOLDS)

  for (k in seq_len(K_FOLDS)) {
    tr_idx <- train_cc$fold != k
    va_idx <- train_cc$fold == k

    tr_df <- train_cc[tr_idx, , drop = FALSE]
    va_df <- train_cc[va_idx, , drop = FALSE]

    fit_k <- glm(
      baseline_formula,
      family = binomial(link = lnk),
      data = tr_df
    )
    fold_iters[k] <- as.integer(fit_k$iter)

    p_va <- as.numeric(predict(fit_k, newdata = va_df, type = "response"))
    oof_vec[va_idx] <- p_va

    thresh_tr <- mean(tr_df$severity_binary)
    m_k <- compute_binary_metrics(
      y = va_df$severity_binary,
      p_hat = p_va,
      thresh_prev = thresh_tr
    ) %>%
      mutate(
        link = lnk,
        link_label = unname(link_labels[lnk]),
        fold = k,
        n_val = nrow(va_df),
        iter = fit_k$iter,
        converged = isTRUE(fit_k$converged)
      ) %>%
      select(link, link_label, fold, n_val, converged, iter, everything())

    cv_fold_rows[[length(cv_fold_rows) + 1L]] <- m_k
  }

  cv_iter_tracker[[lnk]] <- fold_iters
  oof_pred_list[[lnk]] <- tibble(
    collision_index = train_cc$collision_index,
    fold = train_cc$fold,
    y = train_cc$severity_binary,
    link = lnk,
    link_label = unname(link_labels[lnk]),
    p_hat = oof_vec
  )
}

cv_folds_metrics <- bind_rows(cv_fold_rows)
oof_predictions <- bind_rows(oof_pred_list)

# Calibration analysis (OOF deciles + calibration intercept & slope)
calibration_bins <- oof_predictions %>%
  group_by(link, link_label) %>%
  mutate(decile = ntile(p_hat, 10L)) %>%
  group_by(link, link_label, decile) %>%
  summarise(
    n = n(),
    events = sum(y),
    mean_pred = mean(p_hat),
    obs_rate = mean(y),
    ci_low = wilson_ci(sum(y), n())[["lower"]],
    ci_high = wilson_ci(sum(y), n())[["upper"]],
    .groups = "drop"
  )

calibration_summary <- map_dfr(links, function(lnk) {
  sub_df <- oof_predictions %>%
    filter(link == lnk) %>%
    mutate(
      p_clip = pmin(pmax(p_hat, PROB_CLIP), 1 - PROB_CLIP),
      lp = qlogis(p_clip)
    )

  # Calibration slope (free intercept & slope)
  fit_slope <- glm(y ~ lp, family = binomial(link = "logit"), data = sub_df)
  sm_slope <- summary(fit_slope)$coefficients

  # Calibration-in-the-large (intercept with slope fixed at 1)
  fit_citl <- glm(y ~ 1 + offset(lp), family = binomial(link = "logit"), data = sub_df)
  sm_citl <- summary(fit_citl)$coefficients

  # Mean absolute calibration error across deciles
  mace <- calibration_bins %>%
    filter(link == lnk) %>%
    summarise(mace = mean(abs(mean_pred - obs_rate))) %>%
    pull(mace)

  tibble(
    link = lnk,
    link_label = unname(link_labels[lnk]),
    cal_intercept_free = sm_slope["(Intercept)", "Estimate"],
    cal_intercept_free_se = sm_slope["(Intercept)", "Std. Error"],
    cal_slope = sm_slope["lp", "Estimate"],
    cal_slope_se = sm_slope["lp", "Std. Error"],
    cal_in_the_large = sm_citl["(Intercept)", "Estimate"],
    cal_in_the_large_se = sm_citl["(Intercept)", "Std. Error"],
    decile_mace = mace
  )
})

# Pooled OOF metrics and fold mean +/- SD summary combined with AIC/BIC & calibration
pooled_oof_summary <- map_dfr(links, function(lnk) {
  sub_df <- oof_predictions %>% filter(link == lnk)
  prev_full <- mean(sub_df$y)
  compute_binary_metrics(sub_df$y, sub_df$p_hat, thresh_prev = prev_full) %>%
    transmute(
      link = lnk,
      pr_auc_oof = pr_auc,
      roc_auc_oof = roc_auc,
      log_loss_oof = log_loss,
      brier_oof = brier,
      recall_050_oof = recall_050,
      precision_050_oof = precision_050,
      f1_050_oof = f1_050,
      recall_prev_oof = recall_prev,
      precision_prev_oof = precision_prev,
      f1_prev_oof = f1_prev
    )
})

in_sample_ic <- map_dfr(links, function(lnk) {
  f_obj <- full_binary_fits[[lnk]]
  tibble(
    link = lnk,
    in_sample_loglik = as.numeric(logLik(f_obj)),
    in_sample_aic = AIC(f_obj),
    in_sample_bic = BIC(f_obj)
  )
})

cv_summary <- cv_folds_metrics %>%
  group_by(link, link_label) %>%
  summarise(
    baseline_prevalence = mean(prevalence),
    pr_auc_mean = mean(pr_auc),
    pr_auc_sd = sd(pr_auc),
    roc_auc_mean = mean(roc_auc),
    roc_auc_sd = sd(roc_auc),
    log_loss_mean = mean(log_loss),
    log_loss_sd = sd(log_loss),
    brier_mean = mean(brier),
    brier_sd = sd(brier),
    recall_050_mean = mean(recall_050),
    recall_050_sd = sd(recall_050),
    precision_050_mean = mean(precision_050),
    precision_050_sd = sd(precision_050),
    f1_050_mean = mean(f1_050),
    f1_050_sd = sd(f1_050),
    recall_prev_mean = mean(recall_prev),
    recall_prev_sd = sd(recall_prev),
    precision_prev_mean = mean(precision_prev),
    precision_prev_sd = sd(precision_prev),
    f1_prev_mean = mean(f1_prev),
    f1_prev_sd = sd(f1_prev),
    .groups = "drop"
  ) %>%
  left_join(pooled_oof_summary, by = "link") %>%
  left_join(in_sample_ic, by = "link") %>%
  left_join(calibration_summary %>% select(-link_label), by = "link") %>%
  arrange(match(link, links))

# ==============================================================================
# 5. Ordinal Regression (ordinal::clm) & Proportional Odds Verification
# ==============================================================================

message("[4/8] Fitting ordinal CLMs (logit, probit, cloglog) and testing proportional odds...")

# Standardize continuous predictors strictly for numerical Hessian conditioning
# inside ordinal::clm (reduces cond.H from ~6.8e5 to ~6e2; leaves logLik, AIC,
# BIC, factor coefficients, and LRTs mathematically invariant).
sd_veh_cc <- sd(train_cc$vehicle_count)
mean_veh_cc <- mean(train_cc$vehicle_count)
sd_age_cc <- sd(train_cc$mean_driver_age)
mean_age_cc <- mean(train_cc$mean_driver_age)

train_cc_ord <- train_cc %>%
  mutate(
    vehicle_count_z = (vehicle_count - mean_veh_cc) / sd_veh_cc,
    mean_driver_age_z = (mean_driver_age - mean_age_cc) / sd_age_cc
  )

ordinal_formula_scaled <- severity_ordinal ~
  speed_limit_f +
  light_conditions +
  weather_conditions +
  road_surface_conditions +
  road_type +
  urban_or_rural_area +
  time_band +
  weekend +
  has_motorcycle +
  vehicle_count_z +
  mean_driver_age_z

ordinal_fits <- list()
ordinal_warnings <- list()

for (lnk in links) {
  clm_call <- bquote(
    ordinal::clm(
      formula = ordinal_formula_scaled,
      data = train_cc_ord,
      link = .(lnk)
    )
  )
  res_clm <- fit_with_warning_capture(eval(clm_call))
  ordinal_fits[[lnk]] <- res_clm$fit
  ordinal_warnings[[lnk]] <- res_clm$warnings
}

ordinal_comparison <- map_dfr(links, function(lnk) {
  f_clm <- ordinal_fits[[lnk]]
  th <- f_clm$alpha
  th_se <- sqrt(diag(vcov(f_clm)))[names(th)]
  tibble(
    link = lnk,
    link_label = unname(link_labels[lnk]),
    n_obs = as.integer(nobs(f_clm)),
    n_params = as.integer(length(coef(f_clm))),
    log_lik = as.numeric(logLik(f_clm)),
    aic = AIC(f_clm),
    bic = BIC(f_clm),
    converged = isTRUE(f_clm$convergence$code == 0L),
    threshold_1_name = names(th)[1],
    threshold_1_est = unname(th[1]),
    threshold_1_se = unname(th_se[1]),
    threshold_2_name = names(th)[2],
    threshold_2_est = unname(th[2]),
    threshold_2_se = unname(th_se[2])
  )
})

# Stage 1 of PO check: Separate binary threshold GLMs vs. Ordinal Logit CLM
# Threshold 1: Serious/Fatal (1) vs. Slight (0)  [already fitted as fit_m3]
# Threshold 2: Fatal (1) vs. Slight/Serious (0)
train_cc_fatal <- train_cc %>%
  mutate(severity_fatal = as.integer(severity_ordinal == "Fatal"))

f_fatal <- as.formula(
  paste("severity_fatal ~", paste(baseline_predictors, collapse = " + "))
)
res_fatal <- fit_with_warning_capture(
  glm(f_fatal, family = binomial(link = "logit"), data = train_cc_fatal)
)
fit_fatal <- res_fatal$fit

extract_logodds_df <- function(fit_obj, model_label) {
  if (inherits(fit_obj, "glm")) {
    broom::tidy(fit_obj, conf.int = FALSE) %>%
      filter(term != "(Intercept)") %>%
      mutate(
        model = model_label,
        conf.low = estimate - 1.96 * std.error,
        conf.high = estimate + 1.96 * std.error
      ) %>%
      select(model, term, estimate, std.error, conf.low, conf.high, p.value)
  } else if (inherits(fit_obj, "clm")) {
    sm <- summary(fit_obj)$coefficients
    beta_names <- names(fit_obj$beta)
    sub_sm <- sm[beta_names, , drop = FALSE]
    tibble(
      model = model_label,
      term = rownames(sub_sm),
      estimate = as.numeric(sub_sm[, "Estimate"]),
      std.error = as.numeric(sub_sm[, "Std. Error"]),
      p.value = as.numeric(sub_sm[, "Pr(>|z|)"])
    ) %>%
      # Back-transform z-standardized continuous slopes to original 1-unit scale
      mutate(
        scale_div = case_when(
          term == "vehicle_count_z" ~ sd_veh_cc,
          term == "mean_driver_age_z" ~ sd_age_cc,
          TRUE ~ 1.0
        ),
        term = case_when(
          term == "vehicle_count_z" ~ "vehicle_count",
          term == "mean_driver_age_z" ~ "mean_driver_age",
          TRUE ~ term
        ),
        estimate = estimate / scale_div,
        std.error = std.error / scale_div,
        conf.low = estimate - 1.96 * std.error,
        conf.high = estimate + 1.96 * std.error
      ) %>%
      select(model, term, estimate, std.error, conf.low, conf.high, p.value)
  }
}

po_binary_long <- bind_rows(
  extract_logodds_df(fit_m3, "Binary: Serious/Fatal vs. Slight"),
  extract_logodds_df(fit_fatal, "Binary: Fatal vs. Slight/Serious"),
  extract_logodds_df(ordinal_fits[["logit"]], "Ordinal CLM (Logit, PO)")
) %>%
  mutate(label = format_term_label(term))

po_binary_comparison <- po_binary_long %>%
  select(term, label, model, estimate, std.error, conf.low, conf.high) %>%
  pivot_wider(
    names_from = model,
    values_from = c(estimate, std.error, conf.low, conf.high)
  ) %>%
  rename(
    est_ksi = `estimate_Binary: Serious/Fatal vs. Slight`,
    se_ksi = `std.error_Binary: Serious/Fatal vs. Slight`,
    ci_low_ksi = `conf.low_Binary: Serious/Fatal vs. Slight`,
    ci_high_ksi = `conf.high_Binary: Serious/Fatal vs. Slight`,
    est_fatal = `estimate_Binary: Fatal vs. Slight/Serious`,
    se_fatal = `std.error_Binary: Fatal vs. Slight/Serious`,
    ci_low_fatal = `conf.low_Binary: Fatal vs. Slight/Serious`,
    ci_high_fatal = `conf.high_Binary: Fatal vs. Slight/Serious`,
    est_clm = `estimate_Ordinal CLM (Logit, PO)`,
    se_clm = `std.error_Ordinal CLM (Logit, PO)`,
    ci_low_clm = `conf.low_Ordinal CLM (Logit, PO)`,
    ci_high_clm = `conf.high_Ordinal CLM (Logit, PO)`
  ) %>%
  mutate(
    diff_fatal_minus_ksi = est_fatal - est_ksi,
    abs_diff_fatal_ksi = abs(diff_fatal_minus_ksi),
    ci_overlap_ksi_fatal = (ci_low_ksi <= ci_high_fatal) & (ci_low_fatal <= ci_high_ksi)
  ) %>%
  arrange(desc(abs_diff_fatal_ksi))

# Stage 2 of PO check: Formal ordinal::nominal_test() with timeout & fallback
run_nominal_test_safe <- function(clm_fit_full, data_ord, formula_ord) {
  t0 <- proc.time()
  full_attempt <- tryCatch({
    setTimeLimit(elapsed = NOMINAL_TEST_TIMEOUT_SEC, transient = TRUE)
    on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE), add = TRUE)
    res_nt <- fit_with_warning_capture(ordinal::nominal_test(clm_fit_full))
    list(ok = TRUE, tab = res_nt$fit, warnings = res_nt$warnings)
  }, error = function(e) {
    list(ok = FALSE, error = conditionMessage(e), warnings = character(0))
  })
  elapsed_full <- (proc.time() - t0)[["elapsed"]]

  parse_nt <- function(nt_obj, sample_type, n_used, elapsed_s, warns) {
    df_nt <- as.data.frame(nt_obj)
    df_nt$predictor <- rownames(df_nt)
    rownames(df_nt) <- NULL
    df_col <- if ("Df" %in% names(df_nt)) "Df" else "df"
    df_nt %>%
      as_tibble() %>%
      filter(predictor != "<none>") %>%
      transmute(
        predictor = case_when(
          predictor == "vehicle_count_z" ~ "vehicle_count",
          predictor == "mean_driver_age_z" ~ "mean_driver_age",
          TRUE ~ predictor
        ),
        df = as.integer(.data[[df_col]]),
        aic = as.numeric(AIC),
        lrt_stat = as.numeric(LRT),
        p_value = as.numeric(`Pr(>Chi)`),
        po_violated_05 = !is.na(p_value) & p_value < 0.05,
        sample_type = sample_type,
        n_used = as.integer(n_used),
        elapsed_sec = round(elapsed_s, 2),
        warnings = if (length(warns) == 0L) "None" else paste(warns, collapse = " | ")
      )
  }

  needs_fallback <- !full_attempt$ok
  if (!needs_fallback) {
    parsed_full <- parse_nt(
      full_attempt$tab,
      sample_type = "full_complete_cases",
      n_used = nrow(data_ord),
      elapsed_s = elapsed_full,
      warns = full_attempt$warnings
    )
    if (any(is.na(parsed_full$p_value)) ||
        any(parsed_full$lrt_stat < -1e-6) ||
        elapsed_full > NOMINAL_TEST_TIMEOUT_SEC) {
      needs_fallback <- TRUE
    } else {
      return(list(
        table = parsed_full,
        used_fallback = FALSE,
        fallback_reason = NA_character_
      ))
    }
  }

  # Stratified subsample fallback (n = 15,000, set.seed(42))
  message("  -> nominal_test() fallback to stratified subsample (n = ", NOMINAL_TEST_SUBSAMPLE_N, ")...")
  set.seed(SEED_CV)
  sub_prop <- NOMINAL_TEST_SUBSAMPLE_N / nrow(data_ord)
  data_sub <- data_ord %>%
    group_by(severity_ordinal) %>%
    slice_sample(prop = sub_prop) %>%
    ungroup()

  t1 <- proc.time()
  clm_sub <- ordinal::clm(formula = formula_ord, data = data_sub, link = "logit")
  res_nt_sub <- fit_with_warning_capture(ordinal::nominal_test(clm_sub))
  elapsed_sub <- (proc.time() - t1)[["elapsed"]]

  reason <- if (!full_attempt$ok) {
    paste0("Full-data nominal_test error/timeout: ", full_attempt$error)
  } else {
    "Full-data nominal_test produced NA/negative LRTs or exceeded time limit"
  }

  list(
    table = parse_nt(
      res_nt_sub$fit,
      sample_type = "stratified_subsample",
      n_used = nrow(data_sub),
      elapsed_s = elapsed_sub,
      warns = res_nt_sub$warnings
    ),
    used_fallback = TRUE,
    fallback_reason = reason
  )
}

nominal_test_result <- run_nominal_test_safe(
  clm_fit_full = ordinal_fits[["logit"]],
  data_ord = train_cc_ord,
  formula_ord = ordinal_formula_scaled
)
po_nominal_test <- nominal_test_result$table
stopifnot(all(po_nominal_test$lrt_stat >= -1e-6), !anyNA(po_nominal_test$p_value))

# ==============================================================================
# 6. Statistical Inference, Odds Ratios & Average Marginal Effects
# ==============================================================================

message("[5/8] Computing Wald ORs, Type-II LR tests, and AMEs across all 3 links...")

# Wald inference & adjusted ORs for final binary Logit model (M3_baseline)
or_inference <- broom::tidy(fit_m3, conf.int = FALSE) %>%
  mutate(
    label = format_term_label(term),
    conf_low_logodds = estimate - 1.96 * std.error,
    conf_high_logodds = estimate + 1.96 * std.error,
    odds_ratio = exp(estimate),
    or_conf_low = exp(conf_low_logodds),
    or_conf_high = exp(conf_high_logodds)
  ) %>%
  select(
    term,
    label,
    log_odds = estimate,
    se_log_odds = std.error,
    wald_z = statistic,
    wald_p_value = p.value,
    odds_ratio,
    or_conf_low,
    or_conf_high
  )

# Type-II Likelihood-Ratio tests per predictor
anova_t2 <- car::Anova(fit_m3, type = "II", test.statistic = "LR")
type2_lr_tests <- tibble(
  predictor = rownames(anova_t2),
  lr_chisq = as.numeric(anova_t2[, "LR Chisq"]),
  df = as.integer(anova_t2[, "Df"]),
  lr_p_value = as.numeric(anova_t2[, "Pr(>Chisq)"])
) %>%
  arrange(desc(lr_chisq))

# Average Marginal Effects (AME) across logit, probit, and cloglog on full CC
ame_list <- map(links, function(lnk) {
  slp <- marginaleffects::avg_slopes(full_binary_fits[[lnk]])
  tidy_ame_table(slp) %>%
    mutate(link = lnk, link_label = unname(link_labels[lnk]))
})

ame_long <- bind_rows(ame_list) %>%
  mutate(label = format_term_label(glm_term))

ame_wide <- ame_long %>%
  select(
    glm_term,
    variable,
    contrast,
    link,
    ame_pp,
    ame_low_pp,
    ame_high_pp,
    ame_p_value
  ) %>%
  pivot_wider(
    names_from = link,
    values_from = c(ame_pp, ame_low_pp, ame_high_pp, ame_p_value),
    names_glue = "{.value}_{link}"
  ) %>%
  mutate(
    max_ame_spread_pp = pmax(
      abs(ame_pp_logit - ame_pp_probit),
      abs(ame_pp_logit - ame_pp_cloglog),
      abs(ame_pp_probit - ame_pp_cloglog)
    )
  )

inference_or_ame_csv <- or_inference %>%
  filter(term != "(Intercept)") %>%
  left_join(ame_wide, by = c("term" = "glm_term")) %>%
  left_join(
    type2_lr_tests %>% rename(type2_lr_chisq = lr_chisq, type2_df = df, type2_lr_p = lr_p_value),
    by = c("variable" = "predictor")
  ) %>%
  select(
    term,
    variable,
    label,
    log_odds,
    se_log_odds,
    wald_z,
    wald_p_value,
    odds_ratio,
    or_conf_low,
    or_conf_high,
    type2_lr_chisq,
    type2_df,
    type2_lr_p,
    ame_pp_logit,
    ame_low_pp_logit,
    ame_high_pp_logit,
    ame_pp_probit,
    ame_low_pp_probit,
    ame_high_pp_probit,
    ame_pp_cloglog,
    ame_low_pp_cloglog,
    ame_high_pp_cloglog,
    max_ame_spread_pp
  )

stopifnot(
  !anyNA(inference_or_ame_csv$ame_pp_logit),
  !anyNA(inference_or_ame_csv$ame_pp_probit),
  !anyNA(inference_or_ame_csv$ame_pp_cloglog)
)

# ==============================================================================
# 7. IRLS Convergence & Numerical Diagnostics Log
# ==============================================================================

message("[6/8] Assembling IRLS convergence & numerical diagnostics protocol...")

irls_convergence_log <- bind_rows(
  extract_convergence_row(fit_m0, "M0_null", res_m0$warnings),
  extract_convergence_row(fit_m1, "M1_univariate", res_m1$warnings),
  extract_convergence_row(fit_m2, "M2_environment", res_m2$warnings),
  extract_convergence_row(
    fit_m3,
    "M3_baseline_logit",
    full_binary_warnings[["logit"]],
    cv_iter_min = min(cv_iter_tracker[["logit"]]),
    cv_iter_max = max(cv_iter_tracker[["logit"]])
  ),
  extract_convergence_row(
    full_binary_fits[["probit"]],
    "M3_baseline_probit",
    full_binary_warnings[["probit"]],
    cv_iter_min = min(cv_iter_tracker[["probit"]]),
    cv_iter_max = max(cv_iter_tracker[["probit"]])
  ),
  extract_convergence_row(
    full_binary_fits[["cloglog"]],
    "M3_baseline_cloglog",
    full_binary_warnings[["cloglog"]],
    cv_iter_min = min(cv_iter_tracker[["cloglog"]]),
    cv_iter_max = max(cv_iter_tracker[["cloglog"]])
  ),
  extract_convergence_row(
    fit_missing_sens,
    "M3_missing_sens_logit",
    res_sens$warnings
  ),
  extract_convergence_row(
    fit_fatal,
    "Binary_fatal_threshold_logit",
    res_fatal$warnings
  ),
  extract_convergence_row(
    ordinal_fits[["logit"]],
    "Ordinal_CLM_logit",
    ordinal_warnings[["logit"]]
  ),
  extract_convergence_row(
    ordinal_fits[["probit"]],
    "Ordinal_CLM_probit",
    ordinal_warnings[["probit"]]
  ),
  extract_convergence_row(
    ordinal_fits[["cloglog"]],
    "Ordinal_CLM_cloglog",
    ordinal_warnings[["cloglog"]]
  )
)

# ==============================================================================
# 8. Publication-Ready Figures (4 PNGs, 300 dpi, Okabe-Ito, theme_minimal(12))
# ==============================================================================

message("[7/8] Generating 4 publication-ready figures...")

# --- Figure 1: OOF Calibration Reliability Diagram + Predicted Density --------
cal_annot <- calibration_summary %>%
  mutate(
    annot = sprintf(
      "%s: Intercept = %.3f, Slope = %.3f",
      link_label, cal_intercept_free, cal_slope
    )
  ) %>%
  pull(annot) %>%
  paste(collapse = "\n")

cal_bins_plot <- calibration_bins %>%
  mutate(link_label = factor(link_label, levels = c("Logit", "Probit", "Cloglog")))

oof_plot <- oof_predictions %>%
  mutate(link_label = factor(link_label, levels = c("Logit", "Probit", "Cloglog")))

p_cal_top <- ggplot(
  cal_bins_plot,
  aes(x = mean_pred, y = obs_rate, colour = link_label, shape = link_label)
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = OKABE_ITO[["grey"]],
    linewidth = 0.7
  ) +
  geom_errorbar(
    aes(ymin = ci_low, ymax = ci_high),
    width = 0.008,
    linewidth = 0.55,
    alpha = 0.8
  ) +
  geom_line(linewidth = 0.7, alpha = 0.8) +
  geom_point(size = 2.4, alpha = 0.9) +
  annotate(
    "label",
    x = 0.02,
    y = 0.60,
    label = cal_annot,
    hjust = 0,
    vjust = 1,
    size = 3.2,
    fill = "white",
    colour = "grey20"
  ) +
  scale_colour_manual(values = LINK_COLORS, name = "Link function") +
  scale_shape_manual(values = c(16, 17, 15), name = "Link function") +
  scale_x_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  scale_y_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  coord_cartesian(xlim = c(0, 0.65), ylim = c(0, 0.65)) +
  labs(
    title = "Out-of-Fold Calibration Across Binary GLM Link Functions",
    subtitle = "Decile reliability diagram with 95% Wilson intervals (5-fold CV, n = 73,413)",
    x = NULL,
    y = "Observed KSI Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

p_cal_bottom <- ggplot(
  oof_plot,
  aes(x = p_hat, colour = link_label, fill = link_label)
) +
  geom_density(alpha = 0.12, linewidth = 0.7) +
  scale_colour_manual(values = LINK_COLORS, guide = "none") +
  scale_fill_manual(values = LINK_COLORS, guide = "none") +
  scale_x_continuous(labels = function(x) paste0(round(x * 100), "%")) +
  coord_cartesian(xlim = c(0, 0.65)) +
  labs(
    x = "Predicted KSI Probability (Out-of-Fold)",
    y = "Density"
  ) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

fig_calibration <- p_cal_top / p_cal_bottom +
  plot_layout(heights = c(3.2, 1.1))

ggsave(
  filename = here("figures", "03_link_calibration.png"),
  plot = fig_calibration,
  width = 8.5,
  height = 7.2,
  dpi = 300,
  bg = "white"
)

# --- Figure 2: 5-Fold CV Metric Comparison (PR-AUC, ROC-AUC, Log-Loss, Brier) -
cv_plot_df <- cv_folds_metrics %>%
  select(link_label, fold, pr_auc, roc_auc, log_loss, brier) %>%
  pivot_longer(
    cols = c(pr_auc, roc_auc, log_loss, brier),
    names_to = "metric",
    values_to = "value"
  ) %>%
  mutate(
    metric_label = factor(
      metric,
      levels = c("pr_auc", "roc_auc", "log_loss", "brier"),
      labels = c(
        "PR-AUC (higher is better)",
        "ROC-AUC (higher is better)",
        "Log-Loss (lower is better)",
        "Brier Score (lower is better)"
      )
    ),
    link_label = factor(link_label, levels = c("Logit", "Probit", "Cloglog"))
  )

cv_plot_sum <- cv_plot_df %>%
  group_by(link_label, metric_label) %>%
  summarise(
    mean_val = mean(value),
    sd_val = sd(value),
    .groups = "drop"
  )

fig_cv_comp <- ggplot(
  cv_plot_df,
  aes(x = link_label, y = value, colour = link_label)
) +
  geom_point(
    alpha = 0.55,
    size = 2.0,
    position = position_jitter(width = 0.08, height = 0, seed = SEED_CV)
  ) +
  geom_errorbar(
    data = cv_plot_sum,
    aes(
      x = link_label,
      y = mean_val,
      ymin = mean_val - sd_val,
      ymax = mean_val + sd_val
    ),
    width = 0.14,
    linewidth = 0.8,
    inherit.aes = FALSE,
    colour = "grey20"
  ) +
  geom_point(
    data = cv_plot_sum,
    aes(x = link_label, y = mean_val, fill = link_label),
    shape = 21,
    size = 3.4,
    colour = "grey15",
    stroke = 0.7,
    inherit.aes = FALSE
  ) +
  facet_wrap(~ metric_label, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = LINK_COLORS, guide = "none") +
  scale_fill_manual(values = LINK_COLORS, guide = "none") +
  labs(
    title = "5-Fold Cross-Validation Performance by Link Function",
    subtitle = "Individual fold values (points) and fold mean +/- 1 SD (n = 73,413 complete cases)",
    x = "Link Function",
    y = "Out-of-Fold Metric Value"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = here("figures", "03_link_cv_comparison.png"),
  plot = fig_cv_comp,
  width = 9.0,
  height = 6.8,
  dpi = 300,
  bg = "white"
)

# --- Figure 3: Two-Panel Forest Plot (A: Adjusted ORs, B: AMEs across 3 links)
# Order terms by absolute Logit AME for clean visual readability
term_order <- inference_or_ame_csv %>%
  arrange(ame_pp_logit) %>%
  pull(label)

or_plot_df <- inference_or_ame_csv %>%
  mutate(
    label_f = factor(label, levels = term_order),
    effect_dir = ifelse(odds_ratio >= 1, "Higher KSI risk", "Lower KSI risk")
  )

ame_plot_df <- ame_long %>%
  mutate(
    label_f = factor(label, levels = term_order),
    link_label = factor(link_label, levels = c("Logit", "Probit", "Cloglog"))
  )

p_forest_or <- ggplot(
  or_plot_df,
  aes(x = odds_ratio, y = label_f, colour = effect_dir)
) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = OKABE_ITO[["grey"]],
    linewidth = 0.7
  ) +
  geom_errorbar(
    aes(xmin = or_conf_low, xmax = or_conf_high),
    width = 0.25,
    linewidth = 0.65,
    orientation = "y"
  ) +
  geom_point(size = 2.1) +
  scale_x_log10(
    breaks = c(0.5, 0.75, 1.0, 1.5, 2.0, 3.0, 4.0)
  ) +
  scale_colour_manual(
    values = c(
      "Higher KSI risk" = OKABE_ITO[["vermillion"]],
      "Lower KSI risk" = OKABE_ITO[["blue"]]
    ),
    name = NULL
  ) +
  labs(
    title = "(A) Adjusted Odds Ratios (Logit)",
    x = "Odds Ratio (log scale, 95% CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 11.5),
    axis.text.y = element_text(size = 9.5),
    panel.grid.minor = element_blank()
  )

p_forest_ame <- ggplot(
  ame_plot_df,
  aes(x = ame_pp, y = label_f, colour = link_label)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = OKABE_ITO[["grey"]],
    linewidth = 0.7
  ) +
  geom_errorbar(
    aes(xmin = ame_low_pp, xmax = ame_high_pp),
    width = 0.25,
    linewidth = 0.55,
    orientation = "y",
    position = position_dodge(width = 0.55)
  ) +
  geom_point(
    size = 1.8,
    position = position_dodge(width = 0.55)
  ) +
  scale_colour_manual(values = LINK_COLORS, name = "Link") +
  labs(
    title = "(B) Average Marginal Effects Across Links",
    x = "AME (Percentage Points, 95% CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold", size = 11.5),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    panel.grid.minor = element_blank()
  )

fig_forest_or_ame <- (p_forest_or | p_forest_ame) +
  plot_layout(widths = c(1.25, 1.0)) +
  plot_annotation(
    title = "Effect Sizes on KSI Severity: Odds Ratios and Average Marginal Effects",
    subtitle = "Baseline model on complete cases (n = 73,413); AMEs show close agreement across link functions",
    theme = theme(
      plot.title = element_text(face = "bold", size = 13.5),
      plot.subtitle = element_text(size = 11)
    )
  )

ggsave(
  filename = here("figures", "03_forest_or_ame.png"),
  plot = fig_forest_or_ame,
  width = 12.5,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

# --- Figure 4: Proportional Odds Diagnostic Plot ------------------------------
po_term_order <- po_binary_comparison %>%
  arrange(est_clm) %>%
  pull(label)

po_plot_df <- po_binary_long %>%
  mutate(
    label_f = factor(label, levels = po_term_order),
    model_f = factor(
      model,
      levels = c(
        "Binary: Serious/Fatal vs. Slight",
        "Ordinal CLM (Logit, PO)",
        "Binary: Fatal vs. Slight/Serious"
      )
    )
  )

po_colors <- c(
  "Binary: Serious/Fatal vs. Slight" = OKABE_ITO[["blue"]],
  "Ordinal CLM (Logit, PO)" = OKABE_ITO[["green"]],
  "Binary: Fatal vs. Slight/Serious" = OKABE_ITO[["vermillion"]]
)

fig_po <- ggplot(
  po_plot_df,
  aes(x = estimate, y = label_f, colour = model_f, shape = model_f)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = OKABE_ITO[["grey"]],
    linewidth = 0.7
  ) +
  geom_errorbar(
    aes(xmin = conf.low, xmax = conf.high),
    width = 0.25,
    linewidth = 0.55,
    orientation = "y",
    position = position_dodge(width = 0.6)
  ) +
  geom_point(
    size = 2.0,
    position = position_dodge(width = 0.6)
  ) +
  scale_colour_manual(values = po_colors, name = NULL) +
  scale_shape_manual(values = c(16, 17, 15), name = NULL) +
  labs(
    title = "Proportional Odds Assessment Across Severity Thresholds",
    subtitle = "Separate binary logit thresholds vs. common ordinal CLM log-odds (95% Wald CIs, n = 73,413)",
    x = "Log-Odds Coefficient (95% CI)",
    y = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 9.5),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = here("figures", "03_proportional_odds.png"),
  plot = fig_po,
  width = 10.5,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

# ==============================================================================
# 9. Lean, GitHub-Safe Exports (4 CSVs + 2 RDS) & Predict Verification
# ==============================================================================

message("[8/8] Writing CSV tables and lightweight RDS bundle...")

# CSV 1: CV Link Comparison (incl. Calibration & AIC/BIC)
write.csv(
  cv_summary,
  here("outputs", "03_cv_link_metrics.csv"),
  row.names = FALSE
)

# CSV 2: Odds Ratios, Wald p-values, Type-II LR & AMEs across all 3 links
write.csv(
  inference_or_ame_csv,
  here("outputs", "03_inference_or_ame.csv"),
  row.names = FALSE
)

# CSV 3: Ordinal Link Comparison & Proportional Odds Summary
ordinal_po_summary_csv <- bind_rows(
  ordinal_comparison %>%
    transmute(
      section = "ordinal_link_comparison",
      item = link_label,
      metric_1_name = "aic",
      metric_1_value = aic,
      metric_2_name = "bic",
      metric_2_value = bic,
      metric_3_name = "log_lik",
      metric_3_value = log_lik,
      metric_4_name = "threshold_1_slight_serious",
      metric_4_value = threshold_1_est,
      metric_5_name = "threshold_2_serious_fatal",
      metric_5_value = threshold_2_est,
      p_value = NA_real_,
      note = paste0("converged=", converged, "; n=", n_obs)
    ),
  po_nominal_test %>%
    transmute(
      section = "po_nominal_test",
      item = predictor,
      metric_1_name = "df",
      metric_1_value = as.numeric(df),
      metric_2_name = "lrt_stat",
      metric_2_value = lrt_stat,
      metric_3_name = "aic",
      metric_3_value = aic,
      metric_4_name = "n_used",
      metric_4_value = as.numeric(n_used),
      metric_5_name = "elapsed_sec",
      metric_5_value = elapsed_sec,
      p_value = p_value,
      note = paste0("sample=", sample_type, "; po_violated_05=", po_violated_05)
    ),
  po_binary_comparison %>%
    transmute(
      section = "po_binary_thresholds",
      item = term,
      metric_1_name = "est_ksi_logit",
      metric_1_value = est_ksi,
      metric_2_name = "est_fatal_logit",
      metric_2_value = est_fatal,
      metric_3_name = "est_ordinal_clm",
      metric_3_value = est_clm,
      metric_4_name = "diff_fatal_minus_ksi",
      metric_4_value = diff_fatal_minus_ksi,
      metric_5_name = "se_fatal_logit",
      metric_5_value = se_fatal,
      p_value = NA_real_,
      note = paste0("ci_overlap=", ci_overlap_ksi_fatal, "; label=", label)
    )
)

write.csv(
  ordinal_po_summary_csv,
  here("outputs", "03_ordinal_po_summary.csv"),
  row.names = FALSE
)

# CSV 4: IRLS Convergence & Numerical Diagnostics Log
write.csv(
  irls_convergence_log,
  here("outputs", "03_irls_convergence_log.csv"),
  row.names = FALSE
)

# Master RDS bundle with lightweight stripped models (< 10 MB)
models_stripped <- list(
  m0_null = strip_model_for_export(fit_m0),
  m1_univariate = strip_model_for_export(fit_m1),
  m2_environment = strip_model_for_export(fit_m2),
  m3_baseline_logit = strip_model_for_export(full_binary_fits[["logit"]]),
  m3_baseline_probit = strip_model_for_export(full_binary_fits[["probit"]]),
  m3_baseline_cloglog = strip_model_for_export(full_binary_fits[["cloglog"]]),
  m3_missing_sens = strip_model_for_export(fit_missing_sens),
  binary_fatal_threshold = strip_model_for_export(fit_fatal),
  ordinal_clm_logit = strip_model_for_export(ordinal_fits[["logit"]]),
  ordinal_clm_probit = strip_model_for_export(ordinal_fits[["probit"]]),
  ordinal_clm_cloglog = strip_model_for_export(ordinal_fits[["cloglog"]])
)

# Reset formula environments before saving
attr(baseline_formula, ".Environment") <- baseenv()
attr(ordinal_formula, ".Environment") <- baseenv()

models_links_bundle <- list(
  metadata = list(
    r_version = R.version.string,
    seed_cv = SEED_CV,
    k_folds = K_FOLDS,
    n_train_full = nrow(train_prep),
    n_train_cc = nrow(train_cc),
    nominal_test_used_fallback = nominal_test_result$used_fallback,
    nominal_test_fallback_reason = nominal_test_result$fallback_reason,
    ordinal_continuous_scaling = list(
      note = "vehicle_count and mean_driver_age z-standardized for ordinal::clm Hessian conditioning (logLik/AIC/BIC/LRT invariant)",
      vehicle_count_mean = mean_veh_cc,
      vehicle_count_sd = sd_veh_cc,
      mean_driver_age_mean = mean_age_cc,
      mean_driver_age_sd = sd_age_cc
    ),
    missing_sens_median_driver_age = sens_prep$median_driver_age
  ),
  baseline_formula = baseline_formula,
  ordinal_formula = ordinal_formula,
  reference_levels = reference_levels,
  excluded_predictors_rationale = excluded_predictors_rationale,
  fold_balance_full = fold_balance_full,
  fold_balance_cc = fold_balance_cc,
  model_ladder = model_ladder,
  gvif = gvif_table,
  cv_folds_metrics = cv_folds_metrics,
  cv_summary = cv_summary,
  calibration_bins = calibration_bins,
  calibration_summary = calibration_summary,
  or_inference = or_inference,
  type2_lr_tests = type2_lr_tests,
  ame_comparison = ame_long,
  ame_wide = ame_wide,
  ordinal_comparison = ordinal_comparison,
  po_binary_comparison = po_binary_comparison,
  po_nominal_test = po_nominal_test,
  irls_convergence_log = irls_convergence_log,
  missingness_sensitivity = missingness_sensitivity,
  models = models_stripped
)

bundle_path <- here("outputs", "03_models_links.rds")
saveRDS(models_links_bundle, bundle_path, compress = "xz")

# Post-export verification: file size < 10 MB & predict() on 5 training rows
bundle_size_mb <- file.info(bundle_path)$size / (1024^2)
stopifnot(bundle_size_mb < 10)

reloaded_bundle <- readRDS(bundle_path)
sample_5 <- head(train_cc, 5L)

pred_check_logit <- predict(
  reloaded_bundle$models$m3_baseline_logit,
  newdata = sample_5,
  type = "response"
)
pred_check_probit <- predict(
  reloaded_bundle$models$m3_baseline_probit,
  newdata = sample_5,
  type = "response"
)
pred_check_cloglog <- predict(
  reloaded_bundle$models$m3_baseline_cloglog,
  newdata = sample_5,
  type = "response"
)

stopifnot(
  length(pred_check_logit) == 5L,
  all(is.finite(pred_check_logit) & pred_check_logit > 0 & pred_check_logit < 1),
  all(is.finite(pred_check_probit) & pred_check_probit > 0 & pred_check_probit < 1),
  all(is.finite(pred_check_cloglog) & pred_check_cloglog > 0 & pred_check_cloglog < 1)
)

message(sprintf(
  "Module 03 completed successfully. Bundle size: %.2f MB. Predict check OK.",
  bundle_size_mb
))
