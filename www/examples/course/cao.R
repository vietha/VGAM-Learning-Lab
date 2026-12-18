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
# Keep one gradient and let each species response bend along it.
fit <- cao(f, poissonff, data = d, Rank = 1, Bestof = setting,
  df1.nl = 2.5, trace = FALSE)
result <- list(fit = fit, data = d, observed = depvar(fit),
  predicted = fitted(fit), latent = as.numeric(latvar(fit)[, 1]))
# lvplot(fit, y = TRUE) displays fitted response curves along the gradient.
# Flexibility does not establish ecological causation.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
