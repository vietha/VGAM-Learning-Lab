# Sleep-duration example loaded from VGAMdata and summarized as frequency weights.
# Source: Thomas Yee, GAITD Regression, Auckland workshop (16 Dec 2026), pp.29–36.
# Variable: VGAMdata::xs.nz$sleep, complete cases restricted to 3–12 hours.
library(VGAM)
if(!requireNamespace('VGAMdata',quietly=TRUE))stop('Install VGAMdata for the sleep-duration example.')
e <- new.env()
data('xs.nz',package='VGAMdata',envir=e)
hours <- e$xs.nz$sleep
hours <- hours[!is.na(hours)&hours>=3&hours<=12]
counts <- table(hours)
d <- data.frame(hours=as.numeric(names(counts)),frequency=as.numeric(counts))
setting <- 5L
fit_multiplier <- function(m) {
  truncated <- c(0:(3*m-1),setdiff((3*m):(12*m),(3:12)*m))
  fit <- vglm(I(m*hours)~1,weights=frequency,
    gaitdpoisson(truncate=truncated,max.support=12*m,i.mlm=8*m),
    offset=rep(log(m),nrow(d)),data=d)
  list(fit=fit,truncated=truncated)
}
fits <- lapply(1:8,fit_multiplier)
fit <- fits[[setting]]$fit
eta <- as.numeric(predict(fit,type='link')[1,])
parent_rate_expanded <- exp(eta[1])
added_mass <- as.numeric(fitted(fit,type='pstr.mlm')[1])
p <- dgaitdpois((3:12)*setting,lambda.p=parent_rate_expanded,
  i.mlm=8*setting,pstr.mlm=added_mass,truncate=fits[[setting]]$truncated,
  max.support=12*setting)
stopifnot(all(p>=0),abs(sum(p)-1)<1e-8)
result <- list(n_trials=sum(d$frequency),fit=fit,data=d,observed=d$frequency/sum(d$frequency),predicted=p,
  grid=d$hours,curve=p,curve_label='Fitted probability of reported sleep hours',
  frequency=list(x=d$hours,observed=d$frequency/sum(d$frequency),fitted=p),
  comparison=data.frame(Multiplier=1:8,
    Log_likelihood=vapply(fits,function(z)as.numeric(logLik(z$fit)),numeric(1)),
    AIC=vapply(fits,function(z)AIC(z$fit),numeric(1))),
  parameter_summary=data.frame(Quantity=c('Selected multiplier','Overall fitted mean (hours)',
    'Parent rate on original scale','Added probability at 8 hours'),
    Value=c(setting,as.numeric(fitted(fit)[1])/setting,parent_rate_expanded/setting,added_mass)))
print(result$comparison)
print(result$parameter_summary)
# Parent rate and overall fitted mean differ because truncation and inflation modify the law.
# Frequency weights represent 10,264 independent reported observations, not 10 people.
# logLik is comparable across m because the one-to-one lattice transform preserves
# each original outcome's probability, including all support restrictions.
