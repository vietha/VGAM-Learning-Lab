# VGAM Learning Lab: generally-flated Poisson regression by explicit maximum likelihood.
# This standalone analysis also runs on VGAM versions predating zfpoisson().
set.seed(149)
setting <- 0.5
d <- data.frame(x = runif(800,-1,1))
d$lambda <- exp(0.5+0.7*d$x)
d$pzero <- exp(-d$lambda*exp(-setting))
# Sample from the zero-altered law; positive counts follow a positive Poisson.
u <- runif(nrow(d))
d$y <- ifelse(u < d$pzero,0L,
  qpois(exp(-d$lambda)+(1-exp(-d$lambda))*runif(nrow(d)),d$lambda))
# Keep the response-generation algorithm explicit and independently check support.
stopifnot(all(d$y[u >= d$pzero] >= 1))
loglik <- function(b) {
  lambda <- exp(b[1]+b[2]*d$x)
  a <- lambda*exp(-b[3])
  ll <- ifelse(d$y==0,-a,
    log(-expm1(-a))+dpois(d$y,lambda,log=TRUE)-log(-expm1(-lambda)))
  sum(ll)
}
fit <- optim(c(0,0,0),function(b)-loglik(b),method='L-BFGS-B',
  lower=c(-3,-3,-2),upper=c(3,3,2),hessian=TRUE)
stopifnot(fit$convergence==0)
if(any(abs(fit$par)>=c(2.99,2.99,1.99)))warning('An optimization bound is active; expand and investigate before inference.')
lambda <- exp(fit$par[1]+fit$par[2]*d$x)
pzero <- exp(-lambda*exp(-fit$par[3]))
mu <- (1-pzero)*lambda/(-expm1(-lambda))
pois <- glm(y~x,poisson(),data=d)
LR <- max(0,2*(loglik(fit$par)-as.numeric(logLik(pois))))
result <- list(fit=fit,data=d,observed=d$y,predicted=mu,
  coefficients=matrix(fit$par,ncol=1,dimnames=list(c('Log-rate intercept','Log-rate slope','Flation delta'),'Estimate')),
  loglik=loglik(fit$par),comparison=data.frame(
    Estimated_delta=fit$par[3],Generating_delta=setting,
    LR_vs_Poisson=LR,Asymptotic_LR_p=pchisq(LR,df=1,lower.tail=FALSE)))
print(result$coefficients)
print(result$comparison)
# Delta=0 recovers Poisson; positive delta inflates zeros, negative delta deflates.
# This is an explicit MLE illustration, not a call to the newer VGAM zfpoisson().
# Its LR approximation requires a regular identifiable interior optimum.
