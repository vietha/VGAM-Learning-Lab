# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(cars, package = "datasets")
d <- cars
fit <- vglm(dist ~ speed, uninormal(zero = NULL), data = d)
# zero = 2 fixes the speed slope in the second equation. Compare AIC below.
constant <- vglm(dist ~ speed, uninormal(zero = 2), data = d)
grid <- data.frame(speed = seq(min(d$speed), max(d$speed), length.out = 100))
result <- list(fit = fit, data = d, observed = d$dist,
  predicted = fitted(fit), grid = grid$speed,
  curve = as.numeric(predict(fit, newdata = grid, type = "response")),
  comparison = data.frame(Model = c("Varying log SD", "Constant log SD"),
    AIC = c(AIC(fit), AIC(constant))))
# Gaussian support includes negative distances; assess this limitation.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
