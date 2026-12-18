# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(cars, package = "datasets")
d <- cars
setting <- 0.5
if (!requireNamespace("VGAMdata", quietly = TRUE))
  stop("Install VGAMdata to run the quantile example.")
# tau selects the target percentile. Use 0.5 for the conditional median.
fit <- vglm(dist ~ speed, VGAMdata::alaplace1(tau = setting), data = d,
  control = vglm.control(maxit = 500))
grid <- data.frame(speed = seq(min(d$speed), max(d$speed), length.out = 100))
# Check the fitted objective independently. With one slope and an intercept,
# a minimum of this piecewise linear loss occurs at a line through two points.
loss <- function(e) sum(e * (setting - (e < 0)))
pairs <- combn(seq_len(nrow(d)), 2)
pairs <- pairs[, d$speed[pairs[1, ]] != d$speed[pairs[2, ]]]
losses <- apply(pairs, 2, function(i) {
  b <- diff(d$dist[i]) / diff(d$speed[i])
  loss(d$dist - d$dist[i[1]] - b * (d$speed - d$speed[i[1]]))
})
comparison <- data.frame(Tau = setting,
  Fitted_loss = loss(d$dist - fitted(fit)), Minimum_loss = min(losses),
  Fraction_below = mean(d$dist < fitted(fit)))
result <- list(fit = fit, data = d, observed = d$dist, comparison = comparison,
  predicted = fitted(fit), grid = grid$speed,
  curve = as.numeric(predict(fit, newdata = grid, type = "link")))
# Asymmetric Laplace likelihood targets a conditional quantile.
# Its distributional standard errors require more than the quantile restriction.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)

# Identity location link: the link predictor is the conditional quantile.
