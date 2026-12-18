# VGAM Learning Lab: right-censored lognormal accelerated failure time model.
library(VGAM)
set.seed(149)
d <- data.frame(x = runif(500,-1,1))
d$event_time <- exp(0.3 + 0.6*d$x + rnorm(nrow(d),sd=0.5))
d$observed_time <- pmin(d$event_time,exp(0.8))
d$event <- as.integer(d$event_time < exp(0.8))
d$log_time <- pmin(log(d$event_time), 0.8)  # Keep censored values exactly at the threshold.
# Normal log times with a fixed upper censoring threshold give a lognormal AFT model.
# Upper uses log time, so the censoring time on the original scale is exp(0.8).
fit <- vglm(log_time ~ x, tobit(Lower = -Inf,Upper = 0.8),data=d)
grid <- data.frame(x = seq(-1,1,length.out=100))
eta <- predict(fit,newdata=grid,type='link')
result <- list(fit=fit,data=d,observed=d$log_time,predicted=fitted(fit),
  grid=grid$x,curve=pnorm(log(1.5),mean=eta[,1],sd=exp(eta[,2]),lower.tail=FALSE),
  curve_label='Estimated survival probability at time 1.5',
  comparison=data.frame(Observed_event_fraction=mean(d$event),
    Estimated_log_time_slope=coef(fit,matrix=TRUE)['x',1],Generating_slope=0.6))
print(coef(fit,matrix=TRUE))
# event_time is only known because this is simulation; it is excluded from fitting.
# exp(beta) is a multiplier on conditional time quantiles, not a hazard ratio.
