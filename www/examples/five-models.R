# One simulated observation per batch. Moisture is in percentage points.
library(VGAM)
set.seed(612)
d <- data.frame(x = runif(600, -1, 1))
d$temperature <- 80 + 10 * d$x
d$y <- rnorm(nrow(d), mean = exp(1.4 - .35*d$x + .12*d$x^2),
             sd = exp(-.9 + .6*d$x + .3*d$x^2))

# ---- Fit
# Gaussian models. Only the mean varies in the first three.
models <- list(
  LM = lm(y ~ x, data = d),
  GLM = glm(y ~ x, family = gaussian(link = "log"), data = d),
  GAM = vgam(y ~ s(x, df = 4), uninormal(lmean = "loglink", zero = "sd"), data = d),
  VGLM = vglm(y ~ x, uninormal(lmean = "loglink", zero = NULL), data = d),
  VGAM = vgam(y ~ s(x, df = 4), uninormal(lmean = "loglink", zero = NULL), data = d)
)

# ---- Predict
grid <- data.frame(temperature = seq(70, 90, by = .25))
grid$x <- (grid$temperature - 80) / 10
curves <- lapply(names(models), function(name) {
  fit <- models[[name]]
  eta <- as.matrix(predict(fit, newdata = grid, type = if (name == "LM") "response" else "link"))
  mu <- if (name == "LM") eta[, 1] else exp(eta[, 1])
  # For lm and glm use the Gaussian maximum likelihood estimate of SD.
  sigma <- if (ncol(eta) == 1) sqrt(mean((d$y - fitted(fit))^2)) else exp(eta[, 2])
  data.frame(mean = mu, sd = sigma, above4 = pnorm(4, mu, sigma, lower.tail = FALSE))
})
names(curves) <- names(models)

# ---- Results
# Change this temperature to any grid point to reproduce the table.
temperature <- 85
at <- which(grid$temperature == temperature)
results <- do.call(rbind, lapply(curves, function(z) z[at, ]))
if (identical(environment(), globalenv())) print(round(results, 4))

# ---- Plot
if (interactive() && identical(environment(), globalenv())) {
  old_par <- par(mfrow = c(1, 3))
  for (quantity in c("mean", "sd", "above4")) {
    values <- sapply(curves, function(z) z[[quantity]])
    label <- switch(quantity, mean = "Mean moisture (%)",
                    sd = "SD (percentage points)", above4 = "Probability above 4%")
    matplot(grid$temperature, values, type = "l", lwd = 2,
            xlab = "Temperature (C)", ylab = label)
    abline(v = temperature, lty = 3)
    legend("topright", names(curves), col = 1:5, lty = 1:5, lwd = 2, cex = .7)
  }
  par(old_par)
}
