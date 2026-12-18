library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "ARX"
set.seed(44)
data(ap.mx, package="VGAMextra", envir=environment())
day <- as.Date(ap.mx$time,"%d/%m/%Y")
stopifnot(all(diff(day)==1))
# Drop the first PM10 value and last temperature to align today with yesterday.
d <- data.frame(day=day[-1],y=ap.mx$PM10[-1],x=head(ap.mx$temp,-1))
family <- if(setting=="ARX") ARXff(order=1) else ARMAXff(order=c(1,1))
fit <- vglm(y~x, family, data=d)
b <- coef(fit)
stopifnot(all(abs(b[3:if(setting=="ARX") 3 else 4])<1))
p <- as.numeric(fitted(fit))
result <- list(data=d,fit=fit,observed=tail(d$y,length(p)),predicted=p,
               series=d$y,label="PM10",parameter_summary=data.frame(AR=b[3],row.names=NULL))
