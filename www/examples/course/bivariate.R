# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(iris, package = "datasets")
d <- subset(iris, Species == "setosa")
# cbind pairs the two measurements for each flower. ~ 1 omits covariates.
fit <- vglm(cbind(Sepal.Length, Sepal.Width) ~ 1, binormal, data = d)
result <- list(fit = fit, data = d,
  observed = as.matrix(d[, c("Sepal.Length", "Sepal.Width")]),
  predicted = fitted(fit))
# Two response means, two positive SDs and a bounded correlation.
Coef(fit)

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
