# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(warpbreaks, package = "datasets")
d <- warpbreaks
# Stratify a fixed split by wool and tension to retain all factor levels.
train_rows <- unlist(lapply(split(seq_len(nrow(d)), interaction(d$wool, d$tension)),
  function(i) sample(i, 6)))
train <- d[train_rows, ]; test <- d[-train_rows, ]
fit <- vglm(breaks ~ wool + tension, negbinomial, data = train)
pois <- vglm(breaks ~ wool + tension, poissonff, data = train)
eta <- predict(fit, newdata = test, type = "link")
nb_score <- mean(dnbinom(test$breaks, mu = exp(eta[, 1]), size = exp(eta[, 2]), log = TRUE))
po_score <- mean(dpois(test$breaks, lambda = predict(pois, newdata = test, type = "response"), log = TRUE))
result <- list(fit = fit, data = d, observed = train$breaks, predicted = fitted(fit),
  comparison = data.frame(Model = c("NB", "Poisson"),
    Test_mean_log_score = c(nb_score, po_score)))
# Larger log score is better. One small split is uncertain, not a definitive ranking.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
