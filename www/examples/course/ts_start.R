library(VGAM)
suppressPackageStartupMessages(library(VGAMextra))
setting <- "temp"
set.seed(44)
data(HKdata, package="VGAMextra", envir=environment())
d <- HKdata[,c("date",setting)]
y <- d[[2]]
stopifnot(all(diff(as.Date(d$date)) == 1), all(is.finite(y)))
# A descriptive lag regression, used as a baseline for residual checks.
fit <- lm(current ~ previous, data=data.frame(current=y[-1],previous=head(y,-1)))
result <- list(data=d, fit=fit, observed=y[-1], predicted=fitted(fit),
               coefficients=coef(fit), series=y, label=setting)
