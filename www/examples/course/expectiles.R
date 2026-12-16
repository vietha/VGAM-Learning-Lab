# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(cars, package = "datasets")
d <- cars
setting <- 1
fit <- vglm(dist ~ speed, amlnormal(w.aml = setting), data = d)
grid <- data.frame(speed = seq(min(d$speed), max(d$speed), length.out = 100))
result <- list(fit = fit, data = d, observed = d$dist,
  predicted = fitted(fit), grid = grid$speed,
  curve = as.numeric(predict(fit, newdata = grid, type = "response")))
# w.aml = 1 gives symmetric squared loss; w is not a quantile probability.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
