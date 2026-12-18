library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "O3"
set.seed(44)
data(ap.mx, package="VGAMextra", envir=environment())
d <- data.frame(day=as.Date(ap.mx$time,"%d/%m/%Y"),PM10=ap.mx$PM10,second=ap.mx[[setting]])
stopifnot(all(diff(d$day)==1))
fit <- vglm(cbind(PM10,second)~1, VARff(VAR.order=1), data=d)
B <- matrix(unname(coef(fit)[6:9]),2)
# Check every eigenvalue of the lag matrix. The largest modulus must be below 1.
radius <- max(Mod(eigen(B)$values))
stopifnot(radius<1)
p <- fitted(fit)
result <- list(data=d,fit=fit,observed=tail(as.matrix(d[,2:3]),nrow(p)),
  predicted=p,series=d$PM10,label="PM10",second=setting,
  parameter_summary=data.frame(Spectral_radius=radius),
  comparison=data.frame(Response=c("PM10",setting),Lag_PM10=B[,1],Lag_second=B[,2]))
