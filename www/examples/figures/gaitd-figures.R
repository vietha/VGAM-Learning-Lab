# Reproducible figures based on VGAM/VGAMdata, following Yee's GAITD workshop.
# No slide images or transcribed observations are used.
library(VGAM)
figure <- "empirical"
if(!requireNamespace('VGAMdata',quietly=TRUE))stop('Install VGAMdata to reproduce these data figures.')
e <- new.env()
data('xs.nz',package='VGAMdata',envir=e)
data('flamingo',package='VGAMdata',envir=e)
x <- e$xs.nz
frequency <- function(values,sample) {
  values <- values[is.finite(values)]
  tab <- table(values)
  data.frame(sample=sample,value=as.numeric(names(tab)),count=as.numeric(tab),
    proportion=as.numeric(tab)/sum(tab),row.names=NULL)
}
colors <- c(parent='#cc7b91',inflation='#5944a2',deflation='#ae513b',alteration='#6b8638')
spikes <- function(d,xlab,main,col='#17634b',xlim=range(d$value),ylim=c(0,max(d$proportion)*1.1)) {
  plot(d$value,d$proportion,type='h',lwd=2,col=col,xlab=xlab,ylab='Proportion',main=main,xlim=xlim,ylim=ylim)
}
if(figure=='empirical') {
  smoke <- frequency(x$smokeyears[!is.na(x$smokeyears)&x$smokeyears>=1],'Smoking duration ≥1 year')
  hotel <- frequency(pmin(e$flamingo$LOS,30),'Hotel length of stay; 30 denotes 30+')
  figure_data <- rbind(smoke,hotel)
  note <- sprintf('VGAMdata %s: xs.nz, %d nonmissing smoking durations of at least one year; flamingo, %d hotel stays. Stays of 30 days or longer are pooled at 30+. Heights are sample proportions.',packageVersion('VGAMdata'),sum(smoke$count),sum(hotel$count))
  draw <- function(){par(mfrow=c(1,2),mar=c(4.5,4.8,2.5,1));spikes(smoke,'Smoking duration (years)','Smoking duration');spikes(hotel,'Length of stay (days; 30+)','Hotel length of stay')}
} else if(figure=='smoking') {
  raw <- frequency(x$smokeyears,'All nonmissing smoking durations')
  keep <- !is.na(x$smokeyears)&!is.na(x$ethnicity)&!is.na(x$sex)&round(x$smokeyears)>0
  selected <- frequency(round(x$smokeyears[keep]),'Positive rounded durations; complete covariates')
  figure_data <- rbind(raw,selected)
  note <- sprintf('VGAMdata::xs.nz: %d records with observed smoking duration; %d in the positive rounded-duration subset with observed sex and ethnicity. Raw and selected panels use their own denominators.',sum(raw$count),sum(selected$count))
  draw <- function(){par(mfrow=c(1,2),mar=c(4.5,4.8,2.5,1));spikes(raw,'Smoking duration (years)','All recorded durations');spikes(selected,'Smoking duration (rounded years)','Regression subset')}
} else if(figure=='sleep') {
  observed <- x$sleep[!is.na(x$sleep)&x$sleep>=3&x$sleep<=12]
  tab <- table(observed)
  d <- data.frame(hours=as.numeric(names(tab)),frequency=as.numeric(tab))
  m <- 5L
  excluded <- c(0:(3*m-1),setdiff((3*m):(12*m),(3:12)*m))
  fit <- vglm(I(m*hours)~1,gaitdpoisson(truncate=excluded,max.support=12*m,i.mlm=8*m),
    weights=frequency,offset=rep(log(m),nrow(d)),data=d)
  eta <- as.numeric(predict(fit,type='link')[1,])
  mass <- as.numeric(fitted(fit,type='pstr.mlm')[1])
  grid <- (3*m):(12*m)
  p <- dgaitdpois(grid,lambda.p=exp(eta[1]),i.mlm=8*m,pstr.mlm=mass,
    truncate=excluded,max.support=12*m)
  stopifnot(abs(sum(p)-1)<1e-8)
  figure_data <- data.frame(expanded=grid,hours=grid/m,
    observed=vapply(grid,function(y)sum(d$frequency[d$hours*m==y]),numeric(1))/sum(d$frequency),fitted=p,excluded=grid %in% excluded)
  note <- sprintf('Loaded from VGAMdata::xs.nz: %d sleep reports restricted to 3–12 hours. Frequency-weighted GAITD Poisson fit with multiplier 5, excluded intervening lattice values and inflation at 40 (=8 hours). Fitted added mass %.4f.',length(observed),mass)
  draw <- function(){par(mfrow=c(1,2),mar=c(4.5,4.8,2.5,1));spikes(frequency(observed,'Sleep'),'Reported sleep (hours)','Observed sleep duration');plot(grid,figure_data$observed,type='h',lwd=3,col='#a9b4bc',xlab='Expanded response (5 × hours)',ylab='Proportion / probability',main='Fitted expanded distribution');segments(grid+.18,0,grid+.18,p,col='#17634b',lwd=2);points(grid[grid %in% excluded],rep(0,sum(grid %in% excluded)),pch=1,col='#168b92');legend('topright',c('Observed','Fitted','Excluded values'),col=c('#a9b4bc','#17634b','#168b92'),lty=c(1,1,NA),pch=c(NA,NA,1),bty='n',cex=.8)}
} else if(figure %in% c('operators','mixtures')) {
  y <- 0:100;mu <- 10;size <- 10;parent <- dnbinom(y,mu=mu,size=size)
  I <- c(5,10,15,20);D <- c(4,6,9,11,14,16,19,21);T <- 0
  if(figure=='operators') {
    specifications <- list(list(i.mix=I,pstr.mix=.15),list(d.mix=D,pdip.mix=.15),
      list(i.mix=I,pstr.mix=.15,d.mix=D,pdip.mix=.15),list(a.mlm=I,pobs.mlm=c(.09,.03,.09,.04),byrow.aid=TRUE))
    titles <- c('Inflation and truncation','Deflation and truncation','Inflation, deflation and truncation','Alteration and truncation')
  } else {
    specifications <- list(list(a.mlm=I,pobs.mlm=c(.09,.03,.09,.04),byrow.aid=TRUE),
      list(i.mlm=I,pstr.mlm=c(.09,.03,.09,.04),byrow.aid=TRUE),
      list(a.mix=I,pobs.mix=.25),list(i.mix=I,pstr.mix=.25))
    titles <- c('Alteration: separate masses','Inflation: separate masses','Alteration: parametric component','Inflation: parametric component')
    T <- NULL
  }
  probabilities <- lapply(specifications,function(s)do.call(dgaitdnbinom,c(list(x=y,munb.p=mu,size.p=size,truncate=T),s)))
  stopifnot(all(vapply(probabilities,function(p)min(p)>=0&&abs(sum(p)-1)<1e-8,logical(1))))
  figure_data <- do.call(rbind,lapply(seq_along(probabilities),function(i)data.frame(model=titles[i],y=y,parent=parent,modified=probabilities[[i]])))
  note <- 'Calculated with VGAM::dgaitdnbinom(), parent mean 10 and size 10. These are model probability laws, not empirical frequencies. The specifications and all special-value sets are included in the downloadable R script.'
  draw <- function(){par(mfrow=c(2,2),mar=c(4,4.5,2.5,1));for(i in seq_along(probabilities)){p<-probabilities[[i]];show<-y<=25;plot(y[show],parent[show],type='h',lwd=5,col='#d4a5af',ylim=c(0,max(parent[show],p[show])*1.15),xlab='Count y',ylab='Probability',main=titles[i]);segments(y[show],0,y[show],p[show],col='#17634b',lwd=2);points(y[show],p[show],pch=16,col='#17634b',cex=.55);legend('topright',c('Parent NB','Modified law'),col=c('#d4a5af','#17634b'),lwd=c(5,2),bty='n',cex=.75);if(length(T))points(T,rep(0,length(T)),pch=1,col='#168b92')}}
} else stop('Unknown figure identifier.')
rm(e,x)
par(bty='l',cex=1.05,col.axis='#303b48',col.lab='#303b48')
draw()
