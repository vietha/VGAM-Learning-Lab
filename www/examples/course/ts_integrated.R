library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "with"
set.seed(44)
# Known external signal and a stochastic trend. Reserve the last 30 periods.
set.seed(55)
x <- rnorm(180)
y <- cumsum(as.numeric(arima.sim(list(ar=.6,ma=.45),180))) + .5*x
d <- data.frame(y,x,split=rep(c("Training","Test"),c(150,30)))
train <- d[1:150,]
use_x <- setting=="with"
# The three orders specify one AR lag, one difference and one MA lag.
fit <- vglm(if(use_x) y~x else y~1, ARIMAXff(order=c(1,1,1),diffCovs=use_x), data=train)
b <- coef(fit)
stopifnot(all(abs(b[3:4])<1))
# Conventional regression with ARIMA errors for a fixed-origin forecast.
baseline <- arima(train$y,order=c(1,1,1),xreg=if(use_x) train$x else NULL)
stopifnot(baseline$code==0)
future <- 151:180
fc <- predict(baseline,n.ahead=30,newxreg=if(use_x) x[future] else NULL)
p <- as.numeric(fitted(fit))
result <- list(data=d,fit=fit,observed=tail(train$y,length(p)),predicted=p,
  series=train$y,label="Training level",forecast=as.numeric(fc$pred),
  comparison=data.frame(Model=c("VGAMextra","stats::arima"),AR=c(b[3],coef(baseline)[1]),MA=c(b[4],coef(baseline)[2])),
  parameter_summary=data.frame(Method=c("stats::arima","Last training value"),
    Test_MAE=c(mean(abs(y[future]-fc$pred)),mean(abs(y[future]-y[150])))))
