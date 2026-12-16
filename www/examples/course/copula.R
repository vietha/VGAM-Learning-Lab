# VGAM Learning Lab: a Frank copula with known uniform margins.
library(VGAM)
set.seed(149)
setting <- 4
uv <- rbifrankcop(600, apar = setting)
d <- data.frame(u = uv[,1], v = uv[,2])
fit <- vglm(cbind(u,v) ~ 1, bifrankcop, data = d)
result <- list(fit = fit, data = d, observed = as.matrix(d),
  predicted = fitted(fit), dependence = as.matrix(d),
  copula_parameter = as.numeric(Coef(fit)),
  comparison = data.frame(Generating_parameter = setting,
    Estimated_parameter = as.numeric(Coef(fit))))
print(Coef(fit))
# Marginal fitted means remain 0.5 even when dependence changes.
# Real-data empirical margins instead require pseudo-likelihood interpretation.
