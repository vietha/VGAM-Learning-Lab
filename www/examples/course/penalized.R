# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
setting <- "O-spline"
d <- data.frame(x = runif(500, -1, 1))
d$y <- rpois(nrow(d), exp(0.5 + sin(3 * d$x)))
train <- d[1:350, ]; test <- d[351:500, ]
# switch selects one smoother. Fit on train and score its predictions on test.
fit <- switch(setting,
  "Backfitting" = vgam(y ~ s(x, df = 4), poissonff, data = train),
  "O-spline" = vgam(y ~ sm.os(x), poissonff, data = train),
  "P-spline" = vgam(y ~ sm.ps(x), poissonff, data = train))
grid <- data.frame(x = seq(-1, 1, length.out = 150))
p <- as.numeric(predict(fit, newdata = test, type = "response"))
result <- list(fit = fit, data = d, observed = train$y,
  predicted = fitted(fit), grid = grid$x,
  curve = as.numeric(predict(fit, newdata = grid, type = "response")),
  truth = exp(0.5 + sin(3 * grid$x)),
  comparison = data.frame(Model = setting,
    Test_mean_log_score = mean(dpois(test$y, p, log = TRUE))))
# The test set is excluded from fitting and smoothing selection.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
