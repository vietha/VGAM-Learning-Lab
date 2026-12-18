library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "GARCH"
set.seed(44)
# Two separate experiments. The second uses heavy-tailed innovations.
if(setting=="GARCH"){
  y <- as.numeric(rAR.GARCH(800,ARmodel=list(drift=0,ARcoef=.15),
    GARCHmodel=list(omega=.1,ARCHcoef=.2,GARCHcoef=.7),type.TS="GARCH"))
  fit <- vglm(y~1,ARMAX.GARCHff(GARCHorder=c(1,1),type.TS="GARCH"))
  b <- coef(fit)
  # Column 2 gives conditional variance. Check that it stays positive.
  h <- predict(fit)[,2]
  stopifnot(all(h>0),all(b[4:5]>=0),sum(b[4:5])<1,abs(b[3])<1)
  parameters <- data.frame(ARCH=b[4],GARCH=b[5],Persistence=sum(b[4:5]),row.names=NULL)
} else {
  y <- as.numeric(arima.sim(list(ar=.3),800,rand.gen=function(n,...) rt(n,5)))
  fit <- vglm(y~1,ARMA.studentt.ff(order=c(1,0)))
  df <- exp(exp(coef(fit)[3]))
  stopifnot(df>2)
  h <- NULL
  parameters <- data.frame(Degrees_of_freedom=df,row.names=NULL)
}
p <- as.numeric(fitted(fit))
result <- list(data=data.frame(y),fit=fit,observed=tail(y,length(p)),predicted=p,
  series=y,label="Simulated response",variance=h,parameter_summary=parameters)
