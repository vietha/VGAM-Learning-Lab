# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
# Simulated closed population with homogeneous Poisson encounter rates.
# Only individuals encountered at least once are observed.
setting <- 1.5
population <- rpois(1000, lambda = setting)
d <- data.frame(encounters = population[population > 0])
# pospoisson conditions on at least one encounter per observed individual.
fit <- vglm(encounters ~ 1, pospoisson, data = d)
lambda <- exp(as.numeric(predict(fit, type = "link")[1]))
result <- list(fit = fit, data = d, observed = d$encounters,
  predicted = fitted(fit), comparison = data.frame(
    Observed_individuals = nrow(d), Estimated_rate = lambda,
    Estimated_population = nrow(d) / (-expm1(-lambda)),
    Generating_population = length(population)))
# This population estimate depends strongly on equal catchability and closure.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
