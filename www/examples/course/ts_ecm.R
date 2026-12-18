library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "slow"
set.seed(44)
x <- cumsum(rnorm(600))
rho <- if(setting=="slow") .8 else .2
y <- 2*x + as.numeric(arima.sim(list(ar=rho),600))
d <- data.frame(y,x,gap=y-2*x)
# Fit the paired levels and compare predicted changes with diff() below.
fit <- vglm(cbind(y,x)~1,ECM.EngleGran(ecm.order=c(1,1)),data=d)
p <- fitted(fit)
result <- list(data=d,fit=fit,observed=tail(diff(as.matrix(d[,1:2])),nrow(p)),
  predicted=p,series=d$gap,label="True gap",second="Change in x",
  parameter_summary=data.frame(True_gap_persistence=rho,True_adjustment=rho-1))
