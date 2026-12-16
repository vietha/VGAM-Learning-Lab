# Plot the selected analysis. Use draw_series(result, "diagnostic") for residuals.
draw_series <- function(r, view="fit") {
  old <- par(no.readonly=TRUE)
  on.exit(par(old))
  par(mar=c(3.7,4,2.1,1),bty="l",cex=.85)
  green <- "#17634b"
  blue <- "#315886"
  trace <- function(z,title) plot(z,type="l",col=green,xlab="Time index",ylab="",main=title)
  y <- as.matrix(r$observed)
  p <- as.matrix(r$predicted)
  if(view=="fit"){
    par(mfrow=c(ncol(y),1))
    for(j in seq_len(ncol(y))){
      matplot(cbind(y[,j],p[,j]),type="l",lty=1,col=c("#9ca6b1",green),
        main=if(j==2) r$second else if(!is.null(r$data$gap)) "Change in y" else r$label,
        xlab="Time index",ylab="")
      legend("topright",c("Observed","Fitted"),col=c("#9ca6b1",green),lty=1,bg="white",cex=.85)
    }
  } else if(view=="diagnostic"){
    par(mfrow=c(2,1))
    e <- (y-p)[,1]
    if(!is.null(r$variance)) e <- e/sqrt(r$variance)
    acf(e,main="First response · residuals",col=green)
    acf(e^2,main="Squared residuals",col=blue)
  } else if(view=="forecast"){
    plot(121:180,r$data$y[121:180],type="l",xlab="Period",ylab="Level",
         ylim=range(r$data$y[121:180],r$forecast),main="Fixed origin at period 150")
    abline(v=150,lty=2)
    lines(151:180,r$forecast,col=green,lwd=2)
    legend("topleft",c("Observed","stats::arima forecast"),col=c("black",green),lty=1,bty="n")
  } else if(view=="volatility"){
    if(is.null(r$variance)){
      qqnorm(drop(y-p),main="Student model residuals against normal quantiles",col=green)
      qqline(drop(y-p),col=blue)
    } else {
      par(mfrow=c(2,1))
      trace(r$series,"Observed series")
      trace(sqrt(r$variance),"Conditional standard deviation")
    }
  } else if(view=="equilibrium"){
    par(mfrow=c(2,1))
    matplot(cbind(r$data$y,2*r$data$x),type="l",lty=1,col=c(green,blue),
      xlab="Period",ylab="",main="y (green) and twice x (blue)")
    trace(r$series,"Equilibrium gap")
    abline(h=0,lty=2)
  } else if(view=="cross"){
    ccf(y[,1],y[,2],main=paste("PM10 against",r$second),col=green)
  } else {
    z <- if(view=="difference") diff(r$series) else r$series
    par(mfrow=c(3,1),mar=c(3,4,1.8,1))
    trace(z,if(view=="difference") "First differences" else r$label)
    acf(z,main="Autocorrelation",col=green)
    pacf(z,main="Partial autocorrelation",col=blue)
  }
}
print(coef(result$fit))
print(result$parameter_summary)
print(result$comparison)
if(interactive() && identical(environment(),globalenv())) draw_series(result)
