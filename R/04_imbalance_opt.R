# =============================================================================
# R/04_imbalance_opt.R
# Person 4: Class Imbalance, Regularisierung, Linear Algebra, Optimierung
#
# Input:  data/processed/train.rds     aus 01_clean_flags.R
#         outputs/03_cv_folds.rds      CV-Folds aus 03_models_links.R
#         outputs/03_models_links.rds  nur für check_against_person3()
#         (test.rds wird hier NICHT verwendet, siehe README)
# Aufruf: Die Datei definiert nur Funktionen. Beispielaufrufe stehen ganz unten.
# Pakete: glmnet, Matrix, bench, pROC, here
#         Fehlt eines davon in renv.lock, einmalig z. B.
#         renv::install(c("glmnet", "bench", "pROC")); danach renv::snapshot()
# =============================================================================

library(glmnet)
library(Matrix)
library(bench)
library(pROC)
library(here)

# =============================================================================
# 0) Modellformel, Datenaufbereitung und Folds (abgestimmt auf Person 3)
# =============================================================================

# Identisch mit baseline_formula aus 03_models_links.R (Modell M3_baseline).
# Ändert Person 3 das Modell, nur diese Formel anpassen.
p4_formula <- severity_binary ~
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

# Referenzkategorien wie in 03_models_links.R
p4_reference <- c(road_type = "Single carriageway",
                  light_conditions = "Daylight",
                  weather_conditions = "Fine",
                  road_surface_conditions = "Dry",
                  urban_or_rural_area = "Urban")

# Leakage-Regel (README): Zielgrößen, Opferzahlen und davon abgeleitete Flags
# dürfen keine Prädiktoren sein.
p4_leakage <- c("collision_severity", "severity_binary", "severity_ordinal",
                "number_of_casualties", "casualty_count",
                "flag_extreme_casualty")

# Nur für na = "missing": Eine Stufe "Missing" mit weniger Trainingsfällen wäre
# kaum schätzbar. Dann wird stattdessen die häufigste Stufe eingesetzt.
p4_min_missing <- 50

# -----------------------------------------------------------------------------
# Zweck:   Zentrale Modellformel, bricht bei Leakage-Variablen ab
# Eingabe: d  optional: aufbereitete Daten. Enthalten sie Indikatoren
#             "<name>_missing" (nur bei na = "missing"), kommen diese dazu.
# -----------------------------------------------------------------------------
model_formula <- function(d = NULL) {
  bad <- intersect(all.vars(p4_formula[[3]]), p4_leakage)
  if (length(bad) > 0)
    stop("Leakage-Variablen in p4_formula: ", paste(bad, collapse = ", "))
  ind <- grep("_missing$", names(d), value = TRUE)
  if (length(ind) == 0) return(p4_formula)
  update(p4_formula, paste(". ~ . +", paste(ind, collapse = " + ")))
}

# -----------------------------------------------------------------------------
# Zweck:   Abgeleitete Variablen, wie prepare_model_data() in 03_models_links.R
# Eingabe: d  Data Frame aus train.rds (oder später test.rds)
# -----------------------------------------------------------------------------
derive_vars <- function(d) {
  d <- as.data.frame(d)
  d$speed_limit_f <- factor(d$speed_limit, levels = c(20, 30, 40, 50, 60, 70))
  d$time_band <- cut(d$hour, breaks = c(-1, 5, 9, 15, 19, 23),
                     labels = c("Night 0-5", "Morning 6-9", "Day 10-15",
                                "Evening 16-19", "Late 20-23"))
  d$time_band <- relevel(d$time_band, ref = "Day 10-15")
  d$weekend <- as.integer(d$day_of_week %in% c("Saturday", "Sunday"))
  for (v in names(p4_reference))
    d[[v]] <- relevel(d[[v]], ref = p4_reference[[v]])
  d
}

# -----------------------------------------------------------------------------
# Zweck:   Umgang mit fehlenden Werten festlegen, NUR aus den Trainingsdaten
# Eingabe: train  Data Frame aus train.rds
#          na     "complete": nur vollständige Fälle, wie Person 3 und 5
#                             (Standard, für alle Vergleiche mit Person 3)
#                 "missing":  alle Zeilen, als Sensitivitätsanalyse:
#                             Faktoren und 0/1-Variablen mit Stufe "Missing",
#                             numerische Variablen mit Median und Indikator
# Rückgabe: Liste mit einer Regel je Variable, für apply_prep()
# -----------------------------------------------------------------------------
fit_prep <- function(train, na = c("complete", "missing")) {
  na <- match.arg(na)
  d <- derive_vars(train)
  vars <- all.vars(model_formula()[[3]])
  unknown <- setdiff(vars, names(d))
  if (length(unknown) > 0)
    stop("Nicht in den Daten vorhanden: ", paste(unknown, collapse = ", "))
  rules <- lapply(setNames(vars, vars), function(v) {
    x <- d[[v]]
    n_na <- if (na == "missing") sum(is.na(x)) else 0
    if (is.numeric(x) && !(n_na > 0 && all(x %in% c(0, 1, NA))))
      return(list(type = "numeric", indicator = n_na > 0,
                  fill = if (n_na > 0) median(x, na.rm = TRUE) else NA))
    f <- factor(x, ordered = FALSE)
    lev <- levels(f)
    fill <- NA_character_
    if (n_na >= p4_min_missing) {
      lev <- c(lev, "Missing")
      fill <- "Missing"
    } else if (n_na > 0) {
      fill <- names(which.max(table(f)))
      message(v, ": nur ", n_na, " fehlende Werte, ersetzt durch \"", fill, "\".")
    }
    list(type = "factor", levels = lev, fill = fill)
  })
  list(na = na, rules = rules)
}

# -----------------------------------------------------------------------------
# Zweck:   Gelernte Regeln anwenden (train jetzt, test.rds erst nach dem Freeze)
# Eingabe: d      Data Frame, prep  Ergebnis von fit_prep(train)
#          folds  Data Frame aus outputs/03_cv_folds.rds (für train), wird
#                 über collision_index zugeordnet
# Rückgabe: Data Frame ohne NA mit severity_binary, Prädiktoren und ggf. fold
# -----------------------------------------------------------------------------
apply_prep <- function(d, prep, folds = NULL) {
  d <- derive_vars(d)
  out <- data.frame(severity_binary = as.integer(d$severity_binary))
  for (v in names(prep$rules)) {
    r <- prep$rules[[v]]
    x <- d[[v]]
    if (r$type == "factor") {
      x <- as.character(x)
      x[!x %in% r$levels] <- r$fill      # NA und im Training unbekannte Stufen
      out[[v]] <- factor(x, levels = r$levels)
    } else {
      if (r$indicator) out[[paste0(v, "_missing")]] <- as.integer(is.na(x))
      x[is.na(x)] <- r$fill
      out[[v]] <- x
    }
  }
  if (!is.null(folds)) {
    out$fold <- folds$fold[match(d$collision_index, folds$collision_index)]
    if (anyNA(out$fold))
      stop(sum(is.na(out$fold)), " Zeilen ohne Fold: train.rds passt nicht zu ",
           "03_cv_folds.rds von Person 3.")
  }
  keep <- complete.cases(out)
  if (prep$na == "missing") stopifnot(all(keep))
  message(sum(keep), " von ", nrow(out), " Zeilen verwendet (na = \"", prep$na, "\").")
  out <- out[keep, ]
  rownames(out) <- NULL
  out
}

# Zweck: 0/1-Zielvektor (1 = Killed or Seriously Injured)
get_y <- function(d) as.integer(d$severity_binary)

# Zweck: Fold-Zuordnung von Person 3, identisch für alle Methoden
get_folds <- function(d) {
  if (is.null(d$fold))
    stop("Spalte fold fehlt: apply_prep() mit folds = 03_cv_folds.rds aufrufen.")
  d$fold
}

# -----------------------------------------------------------------------------
# Zweck:   Prüfen, ob Daten, Formel und Folds mit Person 3 übereinstimmen: Das
#          Logit ohne Imbalance-Korrektur muss je Fold dieselben Werte liefern
#          wie das Logit-Modell in 03_models_links.R (nur bei na = "complete").
# Eingabe: cv_res  Ergebnis von cv_imbalance()
#          p3      Inhalt von outputs/03_models_links.rds
# Rückgabe: Data Frame mit den Differenzen je Fold (sollten praktisch 0 sein)
# -----------------------------------------------------------------------------
check_against_person3 <- function(cv_res,
                                  p3 = readRDS(here("outputs", "03_models_links.rds"))) {
  terms_of <- function(f) sort(attr(terms(f), "term.labels"))
  if (!identical(terms_of(p4_formula), terms_of(p3$baseline_formula)))
    warning("p4_formula weicht von baseline_formula (Person 3) ab.")
  a <- cv_res[cv_res$method == "none", ]
  b <- as.data.frame(p3$cv_folds_metrics)
  b <- b[b$link == "logit", ]
  b <- b[match(a$fold, b$fold), ]
  m <- c("roc_auc", "log_loss", "brier")
  dif <- data.frame(fold = a$fold, a[m] - b[m], row.names = NULL)
  if (max(abs(dif[m])) < 1e-6) message("OK: stimmt mit Person 3 überein.")
  else warning("Abweichung von Person 3: train.rds, Formel oder Folds prüfen.")
  dif
}

# =============================================================================
# 1) Metriken
# =============================================================================

# Zweck: F1-Score für die Klasse KSI bei Schwelle t
f1_at <- function(y, p, t) {
  pred <- p >= t
  tp <- sum(pred & y == 1); fp <- sum(pred & y == 0); fn <- sum(!pred & y == 1)
  if (tp == 0) 0 else 2 * tp / (2 * tp + fp + fn)
}

# Zweck: Schwelle mit maximalem F1 (nur auf Trainingsdaten anwenden!)
best_threshold <- function(y, p, grid = seq(0.05, 0.95, by = 0.01)) {
  grid[which.max(vapply(grid, function(t) f1_at(y, p, t), numeric(1)))]
}

# Zweck: PR-AUC als Average Precision (vektorisiert, ohne Zusatzpaket)
pr_auc <- function(y, p) {
  o <- order(p, decreasing = TRUE)
  y <- y[o]
  tp <- cumsum(y)
  precision <- tp / seq_along(y)
  sum(precision[y == 1]) / sum(y)
}

# -----------------------------------------------------------------------------
# Zweck:   Alle Pflichtmetriken des Schlachtplans
# Eingabe: y (0/1), p vorhergesagte Wahrscheinlichkeiten, threshold
# Rückgabe: benannter numerischer Vektor
# -----------------------------------------------------------------------------
eval_metrics <- function(y, p, threshold = 0.5) {
  pred <- p >= threshold
  tp <- sum(pred & y == 1); fn <- sum(!pred & y == 1)
  pc <- pmin(pmax(p, 1e-15), 1 - 1e-15)
  c(roc_auc  = as.numeric(pROC::auc(pROC::roc(y, p, levels = c(0, 1), direction = "<",
                                               quiet = TRUE))),
    pr_auc   = pr_auc(y, p),
    log_loss = -mean(y * log(pc) + (1 - y) * log(1 - pc)),
    brier    = mean((p - y)^2),
    recall   = if (tp + fn == 0) 0 else tp / (tp + fn),
    f1       = f1_at(y, p, threshold))
}

# =============================================================================
# 2) Class Imbalance
# =============================================================================

# -----------------------------------------------------------------------------
# Zweck:   Prior-Korrektur nach Gewichtung/Downsampling (Achsenabschnitt
#          zurück auf die echte KSI-Quote verschieben)
# Eingabe: p Wahrscheinlichkeiten aus dem balancierten Modell,
#          pi_true echte KSI-Quote im Trainingsteil, pi_bal Quote nach Balancierung
# -----------------------------------------------------------------------------
correct_prior <- function(p, pi_true, pi_bal = 0.5) {
  odds <- p / (1 - p) * (pi_true / (1 - pi_true)) / (pi_bal / (1 - pi_bal))
  odds / (1 + odds)
}

# -----------------------------------------------------------------------------
# Zweck:   Logit-Modell mit einer Imbalance-Strategie fitten
# Eingabe: d Trainingsdaten, method "none" | "weights" | "downsample", seed
# Rückgabe: glm-Objekt
# -----------------------------------------------------------------------------
fit_imbalance_variant <- function(d, method = c("none", "weights", "downsample"),
                                  seed = 2026) {
  method <- match.arg(method)
  y <- get_y(d)
  d$severity_binary <- y
  d$.w <- 1
  if (method == "weights") {
    d$.w <- ifelse(y == 1, sum(y == 0) / sum(y == 1), 1)
  }
  if (method == "downsample") {
    set.seed(seed)
    keep <- c(which(y == 1), sample(which(y == 0), sum(y == 1)))
    d <- d[keep, ]
  }
  # quasibinomial: gleiche Schätzer, aber keine Warnung bei nicht-ganzzahligen Gewichten
  glm(model_formula(d), data = d, weights = .w,
      family = if (method == "weights") quasibinomial() else binomial())
}

# -----------------------------------------------------------------------------
# Zweck:   CV aller Imbalance-Strategien auf den Folds von Person 3
# Rückgabe: Data Frame (fold, method, Metriken, threshold)
# -----------------------------------------------------------------------------
cv_imbalance <- function(train, seed = 2026,
                         methods = c("none", "weights", "downsample")) {
  y <- get_y(train)
  folds <- get_folds(train)
  res <- lapply(sort(unique(folds)), function(f) {
    tr <- train[folds != f, ]; va <- train[folds == f, ]
    y_tr <- y[folds != f];     y_va <- y[folds == f]
    out <- t(vapply(methods, function(m) {
      fit  <- fit_imbalance_variant(tr, m, seed + f)
      p_tr <- predict(fit, newdata = tr, type = "response")
      p_va <- predict(fit, newdata = va, type = "response")
      if (m != "none") {
        p_tr <- correct_prior(p_tr, mean(y_tr))
        p_va <- correct_prior(p_va, mean(y_tr))
      }
      thr <- best_threshold(y_tr, p_tr)
      c(eval_metrics(y_va, p_va, thr), threshold = thr)
    }, numeric(7)))
    data.frame(fold = f, method = methods, out, row.names = NULL)
  })
  do.call(rbind, res)
}

# Zweck: Mittelwert und SD der CV-Metriken je Methode (für die Berichtstabelle)
summarise_cv <- function(cv_res) {
  num <- setdiff(names(cv_res), c("fold", "method"))
  m <- aggregate(cv_res[num], by = list(method = cv_res$method), FUN = mean)
  s <- aggregate(cv_res[num], by = list(method = cv_res$method), FUN = sd)
  list(mean = m, sd = s)
}

# -----------------------------------------------------------------------------
# Zweck:   Kalibrierungsplot (Reliability Diagram) in Base R
# Eingabe: y, Liste benannter Wahrscheinlichkeitsvektoren, Anzahl Bins
# -----------------------------------------------------------------------------
plot_calibration <- function(y, p_list, bins = 10,
                             cols = c("#0072B2", "#E69F00", "#009E73", "#CC79A7")) {
  plot(0:1, 0:1, type = "n", xlab = "Vorhergesagte KSI-Wahrscheinlichkeit",
       ylab = "Beobachtete KSI-Quote", main = "Kalibrierung")
  abline(0, 1, lty = 2, col = "grey50")
  for (i in seq_along(p_list)) {
    p <- p_list[[i]]
    br <- unique(quantile(p, seq(0, 1, length.out = bins + 1)))
    g <- cut(p, br, include.lowest = TRUE)
    lines(tapply(p, g, mean), tapply(y, g, mean), type = "b", pch = 19,
          col = cols[i])
  }
  legend("topleft", legend = names(p_list), col = cols[seq_along(p_list)],
         pch = 19, bty = "n")
}

# =============================================================================
# 3) Regularisierung mit glmnet
# =============================================================================

# Zweck: dünn besetzte Modellmatrix ohne Intercept-Spalte
make_sparse_X <- function(d) {
  X <- Matrix::sparse.model.matrix(model_formula(d), data = d)[, -1, drop = FALSE]
  stopifnot(nrow(X) == nrow(d))   # schlägt fehl, wenn NAs Zeilen entfernt haben
  X
}

# -----------------------------------------------------------------------------
# Zweck:   cv.glmnet für Ridge (0), Elastic Net (0.5), Lasso (1) auf den Folds
#          von Person 3
# Rückgabe: Liste von cv.glmnet-Objekten
# -----------------------------------------------------------------------------
fit_glmnet_cv <- function(train, alphas = c(0, 0.5, 1)) {
  X <- make_sparse_X(train)
  y <- get_y(train)
  folds <- get_folds(train)
  fits <- lapply(alphas, function(a)
    cv.glmnet(X, y, family = "binomial", alpha = a, foldid = folds,
              type.measure = "deviance"))
  names(fits) <- paste0("alpha_", alphas)
  fits
}

# Zweck: Übersicht lambda.min / lambda.1se / CV-Deviance je alpha
summarise_glmnet <- function(fits) {
  do.call(rbind, lapply(names(fits), function(n) {
    f <- fits[[n]]
    data.frame(model = n, lambda_min = f$lambda.min, lambda_1se = f$lambda.1se,
               cv_deviance_min = min(f$cvm),
               n_nonzero_1se = f$nzero[f$lambda == f$lambda.1se])
  }))
}

# Zweck: Koeffizienten glm vs. Ridge nebeneinander (Shrinkage sichtbar machen)
compare_glm_ridge <- function(train, ridge_cv) {
  d <- train; d$severity_binary <- get_y(d)
  b_glm <- coef(glm(model_formula(d), data = d, family = binomial()))
  b_rdg <- as.matrix(coef(ridge_cv, s = "lambda.min"))[, 1]
  common <- intersect(names(b_glm), names(b_rdg))
  data.frame(term = common, glm = b_glm[common], ridge = b_rdg[common],
             row.names = NULL)
}

# =============================================================================
# 4) Linear Algebra: dense vs. sparse, Rang, Kondition
# =============================================================================

# -----------------------------------------------------------------------------
# Zweck:   Speicher und Laufzeit von glmnet auf dichter vs. dünner Matrix
# Eingabe: train, Stichprobengrößen, Wiederholungen
# Rückgabe: Data Frame
# -----------------------------------------------------------------------------
benchmark_sparse_dense <- function(train, sizes = c(1e4, 5e4, nrow(train)),
                                   iterations = 5, seed = 2026) {
  set.seed(seed)
  sizes <- pmin(sizes, nrow(train))
  res <- lapply(sizes, function(n) {
    d  <- train[sample(nrow(train), n), ]
    y  <- get_y(d)
    Xs <- make_sparse_X(d)
    Xd <- as.matrix(Xs)
    b <- bench::mark(
      dense  = glmnet(Xd, y, family = "binomial", alpha = 1),
      sparse = glmnet(Xs, y, family = "binomial", alpha = 1),
      check = FALSE, iterations = iterations)
    data.frame(n = n, matrix = c("dense", "sparse"),
               median_sec   = as.numeric(b$median),
               mem_alloc_MB = as.numeric(b$mem_alloc) / 1024^2,
               object_MB    = c(object.size(Xd), object.size(Xs)) / 1024^2,
               share_zero   = 1 - Matrix::nnzero(Xs) / length(Xs))
  })
  do.call(rbind, res)
}

# Zweck: Rang (QR) und Konditionszahl der Designmatrix
design_condition <- function(train) {
  d <- train; d$severity_binary <- get_y(d)
  X <- model.matrix(model_formula(d), data = d)
  q <- qr(X)
  data.frame(n = nrow(X), p = ncol(X), rank = q$rank,
             kappa = kappa(X, exact = FALSE))
}

# =============================================================================
# 5) Optimierung: IRLS vs. optim vs. glmnet
# =============================================================================

# -----------------------------------------------------------------------------
# Zweck:   Eigenes IRLS (Fisher Scoring) für Logit, löst jeden Schritt per QR
# Eingabe: X Modellmatrix inkl. Intercept, y 0/1, tol, maxit
# Rückgabe: Liste (coef, iter, deviance-Pfad)
# -----------------------------------------------------------------------------
irls_logit <- function(X, y, tol = 1e-8, maxit = 25) {
  beta <- rep(0, ncol(X))
  dev_old <- Inf
  dev_path <- numeric(0)
  for (it in seq_len(maxit)) {
    eta <- drop(X %*% beta)
    p   <- plogis(eta)
    w   <- p * (1 - p)
    z   <- eta + (y - p) / w                     # Arbeitsresponse
    beta <- qr.coef(qr(X * sqrt(w)), z * sqrt(w)) # gewichtete KQ per QR
    beta[is.na(beta)] <- 0                        # aliasierte Spalten
    p   <- plogis(drop(X %*% beta))
    dev <- -2 * sum(y * log(p) + (1 - y) * log(1 - p))
    dev_path <- c(dev_path, dev)
    if (abs(dev - dev_old) / (abs(dev) + 0.1) < tol) break   # wie glm.control
    dev_old <- dev
  }
  list(coef = setNames(beta, colnames(X)), iter = it, deviance = dev_path)
}

# Zweck: negative Log-Likelihood und Gradient des Logit-Modells (für optim)
negloglik_logit <- function(beta, X, y) {
  eta <- drop(X %*% beta)
  sum(pmax(eta, 0) + log1p(exp(-abs(eta))) - y * eta)   # numerisch stabil
}
grad_logit <- function(beta, X, y) {
  drop(crossprod(X, plogis(drop(X %*% beta)) - y))
}

# -----------------------------------------------------------------------------
# Zweck:   glm, eigenes IRLS, optim (BFGS) und glmnet (lambda = 0) vergleichen
# Rückgabe: Liste (Tabelle, IRLS-Deviance-Pfad)
# -----------------------------------------------------------------------------
compare_optimizers <- function(train) {
  d <- train; d$severity_binary <- get_y(d)
  X <- model.matrix(model_formula(d), data = d)
  y <- d$severity_binary

  t_glm <- system.time(f_glm <- glm(model_formula(d), data = d, family = binomial()))
  t_irl <- system.time(f_irl <- irls_logit(X, y))
  t_opt <- system.time(f_opt <- optim(rep(0, ncol(X)), negloglik_logit, grad_logit,
                                      X = X, y = y, method = "BFGS",
                                      control = list(maxit = 2000, reltol = 1e-12)))
  t_net <- system.time(f_net <- glmnet(X[, -1], y, family = "binomial",
                                       lambda = 0, thresh = 1e-12))

  b_ref <- coef(f_glm)
  b_ref[is.na(b_ref)] <- 0
  b_net <- as.matrix(coef(f_net))[, 1]

  tab <- data.frame(
    method     = c("glm (IRLS, QR)", "eigenes IRLS", "optim BFGS",
                   "glmnet Coordinate Descent"),
    iterations = c(f_glm$iter, f_irl$iter, f_opt$counts[["function"]],
                   f_net$npasses),
    seconds    = c(t_glm[["elapsed"]], t_irl[["elapsed"]], t_opt[["elapsed"]],
                   t_net[["elapsed"]]),
    max_abs_diff_to_glm = c(0, max(abs(f_irl$coef - b_ref)),
                            max(abs(f_opt$par - b_ref)),
                            max(abs(b_net - b_ref))),
    converged  = c(f_glm$converged, TRUE, f_opt$convergence == 0, TRUE))
  list(table = tab, irls_deviance = f_irl$deviance)
}

# Zweck: Konvergenzplot des IRLS (Deviance-Abstand zum Endwert, log-Skala)
plot_irls_convergence <- function(dev_path) {
  gap <- pmax(dev_path - min(dev_path), 1e-10)
  plot(seq_along(gap), gap, type = "b", pch = 19, log = "y", col = "#0072B2",
       xlab = "Iteration", ylab = "Deviance - finale Deviance (log)",
       main = "IRLS-Konvergenz")
}

# =============================================================================
# Beispielaufrufe (Zeilen bei Bedarf markieren und ausführen)
# =============================================================================
if (FALSE) {
  train_raw <- readRDS(here("data", "processed", "train.rds"))
  folds_p3  <- readRDS(here("outputs", "03_cv_folds.rds"))
  prep  <- fit_prep(train_raw)                      # vollständige Fälle
  train <- apply_prep(train_raw, prep, folds_p3)    # erwartet: 73413 Zeilen

  # Class Imbalance
  cv_res <- cv_imbalance(train)
  check_against_person3(cv_res)   # zuerst prüfen, dann weiterrechnen
  summarise_cv(cv_res)
  # Beispiel für den Kalibrierungsplot auf einem Validierungs-Fold
  y <- get_y(train); va <- get_folds(train) == 1; pi_tr <- mean(y[!va])
  p <- lapply(c(none = "none", weights = "weights", downsample = "downsample"),
              function(m) predict(fit_imbalance_variant(train[!va, ], m),
                                  newdata = train[va, ], type = "response"))
  plot_calibration(y[va], list(
    "ohne Korrektur" = p$none,
    "Gewichte, unkorrigiert" = p$weights,
    "Gewichte, Prior-korrigiert" = correct_prior(p$weights, pi_tr),
    "Downsampling, Prior-korrigiert" = correct_prior(p$downsample, pi_tr)))

  # Regularisierung
  fits <- fit_glmnet_cv(train)
  summarise_glmnet(fits)
  compare_glm_ridge(train, fits$alpha_0)

  # Linear Algebra und Optimierung
  benchmark_sparse_dense(train)
  design_condition(train)
  opt <- compare_optimizers(train)
  opt$table
  plot_irls_convergence(opt$irls_deviance)

  # Sensitivitätsanalyse mit allen 81218 Zeilen (Stufe "Missing")
  prep_all  <- fit_prep(train_raw, na = "missing")
  train_all <- apply_prep(train_raw, prep_all, folds_p3)
  summarise_cv(cv_imbalance(train_all))
}
