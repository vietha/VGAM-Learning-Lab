# VGAM Learning Lab: standalone, reproducible teaching analysis.
library(VGAM)
set.seed(149)
data(iris, package = "datasets")
d <- iris
fit <- vglm(Species ~ Sepal.Length + Sepal.Width,
  multinomial(refLevel = "setosa"), data = d)
p <- fitted(fit)
grid <- data.frame(Sepal.Length=seq(min(d$Sepal.Length),max(d$Sepal.Length),length.out=121),Sepal.Width=mean(d$Sepal.Width))
result <- list(fit = fit, data = d, observed = model.matrix(~ Species - 1, d),
  predicted = p, profiles=list('Mean sepal width'=list(x=grid$Sepal.Length,
    probabilities=predict(fit,newdata=grid,type='response'),eta=predict(fit,newdata=grid,type='link'),xlab='Sepal length (cm)')),
  link_label='log probability ratio relative to setosa; the displayed category order is for bookkeeping, not an ordinal assumption', comparison = data.frame(
    Training_accuracy = mean(colnames(p)[max.col(p)] == d$Species),
    Maximum_probability_sum_error = max(abs(rowSums(p) - 1))))
# Training accuracy is descriptive; separation can affect coefficients.

print(coef(result$fit, matrix = TRUE))
if (!is.null(result$comparison)) print(result$comparison)
