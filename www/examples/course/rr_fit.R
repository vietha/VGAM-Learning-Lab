# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(hspider, package = "VGAM")
d <- hspider
# 28 sites; four spider count responses; six standardized habitat covariates.
d[, 1:6] <- scale(d[, 1:6])
f <- cbind(Pardlugu, Pardmont, Pardnigr, Pardpull) ~
  WaterCon + BareSand + FallTwig + CoveMoss + CoveHerb + ReflLux
setting <- 1L
# Rank sets the number of gradients shared by the species.
fit <- rrvglm(f, poissonff, data = d, Rank = setting, Bestof = 2)
full <- vglm(f, poissonff, data = d)
result <- list(fit = fit, data = d, observed = depvar(fit),
  predicted = fitted(fit), latent = as.numeric(latvar(fit)[, 1]),
  comparison = data.frame(Model = c("Reduced rank", "Full rank"),
    Log_likelihood = c(logLik(fit), logLik(full))))
# Compare fitted responses, not arbitrary signs of latent axes.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
