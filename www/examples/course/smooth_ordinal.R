# VGAM Learning Lab: smooth effects in an ordinal VGAM.
library(VGAM)
nonlinear <- TRUE
# Simulated grouped severity data, not a clinical study.
set.seed(149)
d <- expand.grid(age=seq(20,70,length.out=17),sex=factor(c('F','M')))
d$age_std <- (d$age-45)/25
threshold <- c(-1.3,0,1.3)
sex_effect <- if (nonlinear) c(-.25,-.25,-.25) else c(-.35,-.1,.15)
age_effect <- if(nonlinear) -.8*sin(2*d$age_std) else -.6*d$age_std
eta_true <- outer(age_effect,rep(1,3))+matrix(threshold,nrow(d),3,byrow=TRUE)+
  outer(as.numeric(d$sex=='M'),sex_effect)
F <- plogis(eta_true)
prob_true <- cbind(F[,1],F[,2]-F[,1],F[,3]-F[,2],1-F[,3])
stopifnot(all(prob_true>0),max(abs(rowSums(prob_true)-1))<1e-12)
Y <- t(vapply(seq_len(nrow(d)),function(i)as.vector(rmultinom(1,80,prob_true[i,])),numeric(4)))
colnames(Y) <- c('none','mild','moderate','severe')
d <- cbind(d,Y)
setting <- 'smooth3'
fits <- list(
  linear=vglm(cbind(none,mild,moderate,severe)~age_std+sex,
    cumulative(parallel=TRUE,reverse=FALSE),data=d),
  smooth3=vgam(cbind(none,mild,moderate,severe)~s(age_std,df=3)+sex,
    cumulative(parallel=TRUE,reverse=FALSE),data=d),
  smooth5=vgam(cbind(none,mild,moderate,severe)~s(age_std,df=5)+sex,
    cumulative(parallel=TRUE,reverse=FALSE),data=d),
  partial=vgam(cbind(none,mild,moderate,severe)~s(age_std,df=3)+sex,
    cumulative(parallel=TRUE ~ -1 + s(age_std,df=3),reverse=FALSE),data=d))
fit <- fits[[setting]]
profiles <- lapply(levels(d$sex),function(sex_level){
  grid <- data.frame(age=seq(20,70,length.out=121),sex=factor(sex_level,levels=levels(d$sex)))
  grid$age_std <- (grid$age-45)/25
  p <- predict(fit,newdata=grid,type='response')
  stopifnot(all(p>=0),max(abs(rowSums(p)-1))<1e-10)
  list(x=grid$age,probabilities=p,eta=predict(fit,newdata=grid,type='link'),xlab='Age (years)')
})
names(profiles) <- paste('Simulated sex',levels(d$sex))
result <- list(n_trials=sum(Y),fit=fit,data=d,observed=Y/rowSums(Y),predicted=fitted(fit),profiles=profiles,
  link_label='logit P(Y <= j)',
  comparison=data.frame(Model=names(fits),
    Training_log_likelihood=vapply(fits,function(f)as.numeric(logLik(f)),numeric(1))))
print(result$comparison)
print(coef(fit,matrix=TRUE))
print(constraints(fit))
# A shared smooth is a common function across thresholds; it need not be a straight line.
# This uses the paper-style s() vector-backfitting smoother. See the penalized VGAM
# chapter for modern sm.os()/sm.ps() methods; no automatic selection is claimed here.
# Likelihood is a training-fit description, not a held-out comparison.

# In an interactive R session, inspect centered smooths and standard-error bands:
# plot(fit, se = TRUE)
# These are smooth-component bands, not category-probability intervals.
