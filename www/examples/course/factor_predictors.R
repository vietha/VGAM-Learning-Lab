# VGAM Learning Lab: categorical predictors and reference coding.
library(VGAM)
data(warpbreaks,package='datasets')
d <- warpbreaks
setting <- 'A'
d$wool <- relevel(d$wool,ref=setting)
fit <- vglm(breaks~wool+tension,poissonff,data=d)
other <- d
other$wool <- relevel(other$wool,ref=if(setting=='A')'B' else 'A')
recoded <- vglm(breaks~wool+tension,poissonff,data=other)
result <- list(fit=fit,data=d,observed=d$breaks,predicted=fitted(fit),
  comparison=data.frame(Reference_wool=setting,
    Maximum_fitted_difference=max(abs(fitted(fit)-fitted(recoded))),
    Pearson_dispersion=sum(residuals(fit,type='pearson')^2)/df.residual(fit)))
print(model.matrix(~wool+tension,d)[1:10,])
print(coef(fit,matrix=TRUE))
print(exp(coef(fit)))
# The response is a count; wool and tension are categorical explanatory variables.
# Reference coding changes coefficients, not fitted means of this equivalent model.
# Overdispersion indicates that the Poisson variance assumption needs further work.
