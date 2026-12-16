# VGAM Learning Lab: a fitted altered, inflated, truncated and deflated model.
library(VGAM)
set.seed(149)
y <- 0:100
p <- dgaitdpois(y, lambda.p = 3, a.mlm = 1, pobs.mlm = 0.1,
  i.mlm = 5, pstr.mlm = 0.05, d.mlm = 6, pdip.mlm = 0.005,
  truncate = 0, byrow.aid = TRUE)
stopifnot(all(p >= 0), abs(sum(p)-1) < 1e-10)
d <- data.frame(y = sample(y, 2000, replace = TRUE, prob = p))
fit <- vglm(y ~ 1, gaitdpoisson(a.mlm = 1, i.mlm = 5, d.mlm = 6,
  truncate = 0, byrow.aid = TRUE), data = d)
result <- list(fit = fit, data = d, observed = d$y, predicted = fitted(fit),
  comparison = data.frame(Special_value = c(0,1,5,6),
    Observed_fraction = vapply(c(0,1,5,6), function(k) mean(d$y == k), numeric(1)),
    Generating_probability = p[match(c(0,1,5,6), y)]))
print(coef(fit, matrix = TRUE))
# Alteration fixes replacement mass at 1; inflation adds mass at 5;
# deflation subtracts mass at 6; truncation removes 0 and renormalizes.
# A point's observed frequency does not by itself identify a mechanism.
