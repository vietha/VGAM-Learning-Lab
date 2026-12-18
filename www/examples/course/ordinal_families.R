# VGAM Learning Lab: compare ordinal probability constructions on the same real data.
library(VGAM)
data(pneumo, package='VGAM')
d <- transform(pneumo, let=log(exposure.time))
setting <- 'cumulative'
families <- list(cumulative=cumulative(parallel=TRUE,reverse=FALSE),
  propodds=propodds(reverse=FALSE),acat=acat(parallel=TRUE,reverse=FALSE),
  cratio=cratio(parallel=TRUE,reverse=FALSE),sratio=sratio(parallel=TRUE,reverse=FALSE))
fits <- lapply(families,function(fam) vglm(cbind(normal,mild,severe)~let,fam,data=d))
fit <- fits[[setting]]
grid <- data.frame(exposure.time=seq(min(d$exposure.time),max(d$exposure.time),length.out=121))
grid$let <- log(grid$exposure.time)
# Compare Chapter 31's unordered model with ordinal fits on the same workers.
unordered <- vglm(cbind(normal,mild,severe) ~ let, multinomial(refLevel=1), data=d)
alternatives <- lapply(c(list(multinomial=unordered), fits), function(m)
  predict(m, newdata=grid, type='response'))
prob <- alternatives[[setting]]
eta <- predict(fit,newdata=grid,type='link')
# Confirm that the selected family defines a valid category distribution.
if(any(!is.finite(prob)) || any(prob < 0) || any(abs(rowSums(prob)-1)>1e-10))
  stop("Invalid probabilities. Inspect the family and check for crossing thresholds.")
labels <- c(cumulative='logit P(Y <= j)',propodds='logit P(Y <= j)',
  acat='log {P(Y=j+1) / P(Y=j)}',
  cratio='logit P(Y>j | Y>=j)',sratio='logit P(Y=j | Y>=j)')
result <- list(n_trials=sum(as.matrix(d[,c("normal","mild","severe")])),fit=fit,data=d,observed=as.matrix(d[,c('normal','mild','severe')])/rowSums(d[,c('normal','mild','severe')]),
  predicted=fitted(fit),profiles=list('All workers'=list(x=grid$exposure.time,probabilities=prob,alternatives=alternatives,eta=eta,xlab='Exposure duration (years)')),
  link_label=labels[[setting]],comparison=data.frame(Model=names(fits),
    Log_likelihood=vapply(fits,function(f)as.numeric(logLik(f)),numeric(1)),
    AIC=vapply(fits,AIC,numeric(1))))
print(result$comparison)
print(coef(fit,matrix=TRUE))
# Defaults matter: propodds() uses reverse=TRUE unless explicitly changed.
# With reverse=FALSE, propodds and parallel cumulative logit are the same model.
# Under logit links, continuation/stopping logits are negatives of each other;
# equivalent parallel structures yield the same fitted category probabilities.

# At the middle grid point, add probabilities in severity order to recover P(Y <= j).
profile <- result$profiles[[1]]
i <- ceiling(length(profile$x)/2)
print(cbind(category=profile$probabilities[i,], cumulative=cumsum(profile$probabilities[i,])))
print(do.call(rbind, lapply(profile$alternatives, function(p) p[i,])))
