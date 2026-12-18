# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(iris, package = "datasets")
d <- iris
# refLevel makes setosa the denominator of each fitted probability ratio.
fit <- vglm(Species ~ Sepal.Length,
  multinomial(refLevel = "setosa"), data = d)
p <- fitted(fit)
grid <- data.frame(Sepal.Length=seq(min(d$Sepal.Length),max(d$Sepal.Length),length.out=121))
result <- list(fit = fit, data = d, observed = model.matrix(~ Species - 1, d),
  predicted = p, profiles=list('Sepal length'=list(x=grid$Sepal.Length,
    probabilities=predict(fit,newdata=grid,type='response'),eta=predict(fit,newdata=grid,type='link'),xlab='Sepal length (cm)')),
  link_label='log probability ratio relative to setosa; the displayed category order is for bookkeeping, not an ordinal assumption', comparison = data.frame(
    Training_accuracy = mean(colnames(p)[max.col(p)] == d$Species),
    Maximum_probability_sum_error = max(abs(rowSums(p) - 1))))
# Training accuracy is descriptive; separation can affect coefficients.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
