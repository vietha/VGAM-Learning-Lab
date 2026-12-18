# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(hspider, package = "VGAM")
d <- hspider
# 28 sites; four spider count responses; six standardized habitat covariates.
d[, 1:6] <- scale(d[, 1:6])
f <- cbind(Pardlugu, Pardmont, Pardnigr, Pardpull) ~
  WaterCon + BareSand + FallTwig + CoveMoss + CoveHerb + ReflLux
setting <- 2L
# Bestof tries several starts for the same one-dimensional gradient.
fit <- cqo(f, poissonff, data = d, Rank = 1, Bestof = setting,
  eq.tol = TRUE, trace = FALSE)
result <- list(fit = fit, data = d, observed = depvar(fit),
  predicted = fitted(fit), latent = as.numeric(latvar(fit)[, 1]))
# Inspect the fitted species curves with lvplot(fit, y = TRUE).
# Multiple starts reduce, but do not eliminate, local optimum risk.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
