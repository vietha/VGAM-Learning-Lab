# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
# Simulation exposes what censoring removes from the observations.
d <- data.frame(x = runif(300, -1, 1))
d$latent <- 0.5 + d$x + rnorm(nrow(d), sd = 0.7)
d$y <- pmax(0, d$latent)
# Lower = 0 lets a recorded zero represent any latent value at or below zero.
fit <- vglm(y ~ x, tobit(Lower = 0), data = d)
naive <- lm(y ~ x, data = d)
result <- list(fit = fit, data = d, observed = d$y,
  predicted = fitted(fit), comparison = data.frame(
    Model = c("Tobit latent slope", "OLS observed-response slope"),
    Slope = c(coef(fit, matrix = TRUE)["x", 1], coef(naive)["x"])))
# A censored value remains in the sample; a truncated value is absent.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
