# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(trees, package = "datasets")
# transform keeps Volume and adds a predictor on the log scale.
d <- transform(trees, log_girth = log(Girth))
fit <- vglm(Volume ~ log_girth, gamma2, data = d)
grid <- data.frame(log_girth = seq(min(d$log_girth), max(d$log_girth), length.out = 100))
result <- list(fit = fit, data = d, observed = d$Volume,
  predicted = fitted(fit), grid = exp(grid$log_girth),
  curve = as.numeric(predict(fit, newdata = grid, type = "response")))
# gamma2 uses mean and shape; confirm the second predictor with coef().

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
