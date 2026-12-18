# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(auuc, package = "VGAM")
# Auckland University undergraduate enrolment counts in 1990.
# Rows and columns retain the labels supplied by the dataset.
d <- as.matrix(auuc)
setting <- 1L
# Rank controls the association left after fitting row and column effects.
fit <- rcim(d, family = poissonff, Rank = setting)
null <- rcim(d, family = poissonff, Rank = 0)
result <- list(fit = fit, data = as.data.frame(as.table(d)), observed = d,
  predicted = fitted(fit), comparison = data.frame(
    Model = c("Selected interaction rank", "Row and column main effects"),
    Log_likelihood = c(logLik(fit), logLik(null))))

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
