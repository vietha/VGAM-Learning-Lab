# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(oxtemp, package = "VGAM")
d <- oxtemp
# ~ 1 fits a single distribution to all annual maxima.
fit <- vglm(maxtemp ~ 1, gevff, data = d)
result <- list(fit = fit, data = d, observed = d$maxtemp,
  predicted = fitted(fit))
Coef(fit)
# Annual block maxima: check stationarity and independence.
# rlplot(fit) gives a return-level plot; extrapolation has substantial uncertainty.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
