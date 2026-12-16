# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(cars, package = "datasets")
d <- cars
setting <- 0.5
if (!requireNamespace("VGAMdata", quietly = TRUE))
  stop("Install VGAMdata to run the quantile example.")
fit <- vglm(dist ~ speed, VGAMdata::alaplace1(tau = setting), data = d,
  control = vglm.control(maxit = 200))
grid <- data.frame(speed = seq(min(d$speed), max(d$speed), length.out = 100))
result <- list(fit = fit, data = d, observed = d$dist,
  predicted = fitted(fit), grid = grid$speed,
  curve = as.numeric(predict(fit, newdata = grid, type = "link")))
# Asymmetric Laplace likelihood targets a conditional quantile.
# Its distributional standard errors require more than the quantile restriction.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)

# Identity location link: the link predictor is the conditional quantile.
