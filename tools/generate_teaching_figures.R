library(VGAM)
source('R/teaching_visuals.R')
figure <- function(name,draw,width=10,height=5.5){
  svglite::svglite(file.path('www','teaching-figures',paste0(name,'.svg')),width=width,height=height,pointsize=13)
  par(mar=c(4.5,4.5,2.8,1),bty='l',col.axis='#303b48',col.lab='#303b48',fg='#303b48')
  draw();dev.off()
}
green<-'#17634b';purple<-'#5944a2';gold<-'#b57429';red<-'#af4f35'
figure('gaitd-heaping',function(){
  par(mfrow=c(1,2),mar=c(4.5,4.3,3,1))
  y<-0:160;f<-dnbinom(y,mu=10,size=10);reported<-f*.55
  rounded<-ifelse(y<3,y,5*round(y/5))
  for(j in seq_along(y))reported[match(rounded[j],y)]<-reported[match(rounded[j],y)]+.45*f[j]
  view<-y<=30
  plot(y[view],f[view],type='h',lwd=4,col=green,ylim=c(0,max(reported[view])*1.05),xlab='Underlying count',ylab='Probability',main='1. A smooth parent distribution')
  plot(y[view],reported[view],type='h',lwd=4,col=ifelse(y[view]%%5==0,purple,green),ylim=c(0,max(reported[view])*1.05),xlab='Reported count',ylab='Probability',main='2. Partial rounding creates heaps')
  legend('topright',c('Multiples of five','Other values'),col=c(purple,green),lwd=4,bty='n',cex=.8)
},height=4.8)
figure('gaitd-operators',function(){
  par(mfrow=c(2,2),mar=c(3.6,4,2.4,1))
  for(op in c('inflation','deflation','alteration','truncation')){
    r<-gaitd_lesson_distribution(operation=op);j<-r$y<=25
    plot(r$y[j],r$parent[j],type='h',lwd=6,col='#d1d6dc',ylim=c(0,max(r$parent[j],r$probability[j])*1.12),xlab='Count y',ylab='Probability',main=switch(op,inflation='Inflation: add at selected values',deflation='Deflation: subtract at selected values',alteration='Alteration: replace at 3',truncation='Truncation: remove 0'))
    segments(r$y[j],0,r$y[j],r$probability[j],lwd=2,col=green);points(r$y[j],r$probability[j],pch=16,cex=.55,col=green)
  }
},height=7)
figure('mean-dispersion',function(){m<-seq(.1,12,length.out=160);matplot(m,cbind(m,m+m^2/2,3*m),type='l',lwd=3,lty=c(3,2,1),col=c('#607084',gold,green),xlab='Conditional mean',ylab='Conditional variance');legend('topleft',c('Poisson: variance = mean','NB: fixed size 2','VFL: fixed relative dispersion 2'),lty=c(3,2,1),col=c('#607084',gold,green),lwd=3,bty='n')})
figure('links-mean',function(){x<-seq(-2,2,length.out=200);matplot(x,cbind(plogis(x),plogis(x+1)),type='l',lwd=3,lty=1:2,col=c(green,gold),xlab='Predictor value x',ylab='Probability',ylim=c(0,1));abline(h=c(.2,.5,.8),lty=3,col='#d1d6dc');legend('topleft',c('logit p = x','logit p = 1 + x'),col=c(green,gold),lty=1:2,lwd=3,bty='n')})
figure('likelihood-curvature',function(){par(mfrow=c(1,2),mar=c(4.5,4.5,3,1));l<-seq(.3,7,length.out=200);plot(l,sapply(l,function(v)sum(dpois(c(1,3,2,6),v,log=TRUE))),type='l',col=green,lwd=3,xlab='Candidate rate',ylab='Log likelihood',main='Fit: where is the maximum?');abline(v=3,col=gold,lty=2);plot(l,12/l-4,type='l',col=green,lwd=3,xlab='Candidate rate',ylab='Score',main='Slope: where does it cross zero?');abline(h=0,v=3,col=gold,lty=2)})
figure('smooth-penalty',function(){set.seed(149);x<-seq(-1,1,length.out=120);y<-sin(3*x)+rnorm(120,sd=.3);B<-splines::bs(x,df=12,intercept=TRUE);S<-crossprod(diff(diag(ncol(B)),differences=2));f<-function(l)drop(B%*%solve(crossprod(B)+l*S,crossprod(B,y)));plot(x,y,pch=16,col='#c5ced2',xlab='Covariate',ylab='Response');lines(x,f(.01),col=gold,lwd=2);lines(x,f(20),col=green,lwd=3);legend('topleft',c('Weak penalty','Stronger penalty'),col=c(gold,green),lwd=3,bty='n')})
figure('latent-responses',function(){z<-seq(-2,2,length.out=200);matplot(z,cbind(exp(.2+.7*z),exp(.8-.5*z),exp(1-.8*(z-.4)^2)),type='l',lty=c(1,2,3),lwd=3,col=c(green,gold,purple),xlab='Shared environmental gradient',ylab='Expected abundance');legend('topleft',c('Increasing response','Decreasing response','Unimodal response'),lty=1:3,col=c(green,gold,purple),lwd=3,bty='n')})
figure('ordinal-probabilities',function(){x<-seq(-2,2,length.out=200);F1<-plogis(-.8-x);F2<-plogis(.8-x);p<-cbind(F1,F2-F1,1-F2);matplot(x,p,type='l',lty=1:3,lwd=3,col=c(green,gold,purple),xlab='Covariate x',ylab='Category probability',ylim=c(0,1));legend('topright',c('Low','Middle','High'),col=c(green,gold,purple),lty=1:3,lwd=3,bty='n')})
figure('censoring-process',function(){set.seed(149);t<-sort(rexp(25,.3));censor<-5;plot(NA,xlim=c(0,max(t)),ylim=c(.5,25.5),xlab='Event or censoring time',ylab='Individual');for(i in seq_along(t)){segments(0,i,min(t[i],censor),i,col='#bac6c8');points(min(t[i],censor),i,pch=if(t[i]<=censor)16 else 1,col=if(t[i]<=censor)green else gold)};abline(v=censor,lty=2);legend('bottomright',c('Observed event','Censored; event occurs later'),pch=c(16,1),col=c(green,gold),bty='n')})
figure('tail-return',function(){T<-seq(2,100,length.out=150);plot(T,-log(-log(1-1/T)),type='l',lwd=3,col=green,xlab='Return period (independent annual blocks)',ylab='Return level (standard Gumbel illustration)');abline(v=c(10,50),lty=3,col=gold);points(c(10,50),-log(-log(1-1/c(10,50))),pch=19,col=gold);legend('bottomright','A return level is a probability quantile, not a timetable',bty='n',cex=.85)})
figure('zero-comparison',function(){y<-0:16;parent<-dpois(y,3);inflated<-.7*parent;inflated[1]<-inflated[1]+.3;truncated<-parent/(1-parent[1]);truncated[1]<-0;matplot(y,cbind(parent,inflated,truncated),type='b',pch=c(1,16,2),lty=1:3,lwd=2,col=c('#607084',purple,green),xlab='Count y',ylab='Probability');legend('topright',c('Parent Poisson','Zero inflated','Zero truncated'),col=c('#607084',purple,green),lty=1:3,pch=c(1,16,2),bty='n')})
