# =============================================================================
# R/04_plots_glmnet.R
# Person 4: Regularisierungspfade und CV-Kurven aus den gespeicherten Fits
#
# Input:  outputs/04_glmnet_fits.rds   Ergebnis von fit_glmnet_cv()
# Output: figures/04_glmnet_paths_cv.png
# Aufruf: source("R/04_plots_glmnet.R") im Projektordner
# =============================================================================

library(glmnet)

fits   <- readRDS(file.path("outputs", "04_glmnet_fits.rds"))
titles <- c(alpha_0 = "Ridge", alpha_0.5 = "Elastic Net", alpha_1 = "Lasso")

# Hervorgehobene Koeffizienten, alle übrigen werden grau gezeichnet
hl <- c(has_motorcycle          = "Motorradbeteiligung",
        speed_limit_f60         = "Tempolimit 60",
        "time_bandNight 0-5"    = "Nacht 0-5 Uhr",
        urban_or_rural_areaRural = "L\u00e4ndlich",
        road_typeRoundabout     = "Kreisverkehr")
cols <- c("#D55E00", "#0072B2", "#CC79A7", "#009E73", "#E69F00")

png(file.path("figures", "04_glmnet_paths_cv.png"),
    width = 2700, height = 1900, res = 300)
par(mfrow = c(2, 3), mar = c(4, 4.2, 2.2, 0.6), mgp = c(2.4, 0.8, 0))

# Obere Reihe: Koeffizientenpfade
for (n in names(fits)) {
  f <- fits[[n]]
  b <- as.matrix(f$glmnet.fit$beta)
  x <- log(f$glmnet.fit$lambda)
  matplot(x, t(b), type = "l", lty = 1, col = "grey75", ylim = c(-0.55, 0.85),
          xlab = expression(log(lambda)), ylab = "Koeffizient", main = titles[[n]])
  abline(h = 0, col = "grey50")
  for (i in seq_along(hl)) lines(x, b[names(hl)[i], ], col = cols[i], lwd = 2)
  abline(v = log(c(f$lambda.min, f$lambda.1se)), lty = c(2, 3))
  if (n == "alpha_0")
    legend("topright", legend = hl, col = cols, lwd = 2, bty = "n", cex = 0.85)
}

# Untere Reihe: CV-Deviance mit +/- 1 Standardfehler
yl <- range(sapply(fits, function(f) range(f$cvlo, f$cvup)))
for (n in names(fits)) {
  f <- fits[[n]]
  x <- log(f$lambda)
  plot(x, f$cvm, type = "n", ylim = yl, xlab = expression(log(lambda)),
       ylab = "CV-Deviance", main = titles[[n]])
  segments(x, f$cvlo, x, f$cvup, col = "grey75")
  points(x, f$cvm, pch = 19, cex = 0.5, col = "#0072B2")
  abline(v = log(c(f$lambda.min, f$lambda.1se)), lty = c(2, 3))
  if (n == "alpha_0")
    legend("bottomright", legend = c("lambda.min", "lambda.1se"), lty = c(2, 3),
           bty = "n", cex = 0.85)
}
dev.off()
