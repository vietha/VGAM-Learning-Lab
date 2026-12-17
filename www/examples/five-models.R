# One simulated observation per batch. Moisture is in percentage points.
library(VGAM)
set.seed(612)
d <- data.frame(x = runif(600, -1, 1))
d$temperature <- 80 + 10 * d$x
d$y <- rnorm(nrow(d), mean = exp(1.4 - .35*d$x + .12*d$x^2),
             sd = exp(-.9 + .6*d$x + .3*d$x^2))

# Gaussian models. Only the mean varies in the first three.
models <- list(
  LM = lm(y ~ x, data = d),
  GLM = glm(y ~ x, family = gaussian(link = "log"), data = d),
  GAM = vgam(y ~ s(x, df = 4), uninormal(lmean = "loglink", zero = "sd"), data = d),
  VGLM = vglm(y ~ x, uninormal(lmean = "loglink", zero = NULL), data = d),
  VGAM = vgam(y ~ s(x, df = 4), uninormal(lmean = "loglink", zero = NULL), data = d)
)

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

# Change this temperature to any grid point to reproduce the table.
temperature <- 85
at <- which(grid$temperature == temperature)
if (identical(environment(), globalenv())) print(do.call(rbind, lapply(curves, function(z) z[at, ])))
if (interactive() && identical(environment(), globalenv())) {
  plot(y ~ temperature, data = d, col = "grey75", pch = 16)
  for (j in seq_along(curves)) lines(grid$temperature, curves[[j]]$mean, col = j, lwd = 2)
  legend("topright", names(curves), col = seq_along(curves), lty = 1, lwd = 2)
}
