# VGAM Learning Lab: VFL mean and relative-dispersion regression.
library(VGAM)
set.seed(149)
d <- data.frame(x = runif(600, -1, 1))
# Give x a second name so constraints can assign it a separate dispersion effect.
d$x_dispersion <- d$x
d$mu <- exp(1 + 0.6*d$x)
d$delta <- exp(0.4 - 0.5*d$x)
d$y <- rnbinom(nrow(d), mu = d$mu, size = d$mu/d$delta)
# In the native (log mu, log size) coordinates:
# mean-only directions H=(1,1)^T; log-delta-only directions H=(0,-1)^T.
H <- list('(Intercept)' = diag(2), x = matrix(c(1,1),2),
  x_dispersion = matrix(c(0,-1),2))
fit <- vglm(y ~ x + x_dispersion, negbinomial(zero = NULL),
  constraints = H, data = d)
eta <- predict(fit, type = 'link')
mu <- exp(eta[,1]); size <- exp(eta[,2]); delta <- mu/size
result <- list(fit = fit, data = d, observed = d$y, predicted = fitted(fit),
  comparison = data.frame(Quantity = c('Mean relative dispersion', 'Mean fitted variance'),
    Value = c(mean(delta),mean(mu*(1+delta)))))
print(coef(fit, matrix = TRUE))
# This is the VFL parameterization expressed through explicit native NB constraints.
# The duplicate covariate columns have different H matrices and identifiable effects.
