# VGAM Learning Lab: proportional, partial and nonparallel cumulative logits.
library(VGAM)
nonlinear <- FALSE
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
setting <- 'partial'
families <- list(proportional=cumulative(parallel=TRUE,reverse=FALSE),
  partial=cumulative(parallel=TRUE ~ -1 + age_std,reverse=FALSE),
  nonparallel=cumulative(parallel=FALSE,reverse=FALSE))
fits <- lapply(families,function(fam) vglm(cbind(none,mild,moderate,severe)~age_std+sex,fam,data=d))
fit <- fits[[setting]]
# An equivalent partial specification keeps intercepts and sex nonparallel.
equivalent <- vglm(cbind(none,mild,moderate,severe)~age_std+sex,
  cumulative(parallel=FALSE ~ 1 + sex,reverse=FALSE),data=d)
profiles <- lapply(levels(d$sex),function(sex_level){
  grid <- data.frame(age=seq(20,70,length.out=121),sex=factor(sex_level,levels=levels(d$sex)))
  grid$age_std <- (grid$age-45)/25
  p <- predict(fit,newdata=grid,type='response')
  stopifnot(all(p>=0),max(abs(rowSums(p)-1))<1e-10)
  list(x=grid$age,probabilities=p,eta=predict(fit,newdata=grid,type='link'),xlab='Age (years)')
})
names(profiles) <- paste('Simulated sex',levels(d$sex))
result <- list(n_trials=sum(Y),fit=fit,data=d,observed=Y/rowSums(Y),predicted=fitted(fit),profiles=profiles,
  link_label='logit P(Y <= j)',equivalent=equivalent,
  comparison=data.frame(Model=names(fits),
    Free_coefficients=vapply(fits,function(f)length(coef(f)),integer(1)),
    Log_likelihood=vapply(fits,function(f)as.numeric(logLik(f)),numeric(1)),
    AIC=vapply(fits,AIC,numeric(1))))
print(result$comparison)
print(coef(fit,matrix=TRUE))
print(constraints(fit))
# Only age_std is parallel in the partial model. Intercepts remain distinct.
# Check cumulative ordering across both sex profiles and the whole displayed range.
# The simulated sex effects are chosen for illustration, not evidence about people.
