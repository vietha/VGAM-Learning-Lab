# Curated computations only: no eval(parse()) or user-supplied R execution.
simulate_counts <- function(n=600, pi=0.3, slope=0.8, seed=123) {
  set.seed(seed)
  d <- data.frame(x=runif(n, -1, 1))
  d$lambda <- exp(1+slope*d$x)
  d$y <- VGAM::rzipois(n, lambda=d$lambda, pstr0=pi)
  d
}
fit_counts <- function(d) {
  warnings <- character()
  result <- withCallingHandlers({
    pois <- glm(y ~ x, poisson(), data=d)
    zip <- VGAM::vglm(y ~ x, VGAM::zipoisson(), data=d)
    grid <- data.frame(x=seq(-1, 1, length.out=160))
    list(pois=pois, zip=zip, grid=grid,
         poisson_mean=as.numeric(predict(pois, grid, type='response')),
         zip_mean=as.numeric(predict(zip, grid, type='response')))
  }, warning=function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart('muffleWarning') })
  result$warnings <- unique(warnings)
  result
}
wald_curve <- function(n=100) {
  k <- seq_len(n-1)
  data.frame(k=k, beta=qlogis(k/n), z=qlogis(k/n)/sqrt(1/k+1/(n-k)))
}
smoothing_example <- function(df=4) {
  set.seed(22)
  d <- data.frame(x=runif(500,-2,2))
  d$y <- rpois(500, exp(.5+sin(2*d$x)))
  smooth <- VGAM::vgam(y ~ s(x, df=df), VGAM::poissonff(), data=d)
  straight <- glm(y~x,poisson(),data=d)
  grid <- data.frame(x=seq(-2,2,length.out=200))
  list(data=d,grid=grid,smooth=as.numeric(predict(smooth,grid,type='response')),
       straight=as.numeric(predict(straight,grid,type='response')),truth=exp(.5+sin(2*grid$x)))
}

# A valid inflation-only GAITD special case, using the package's PMF directly.
gaitd_inflation <- function(lambda=3, mass=.3, component_rate=5, share=.5, mode='parametric') {
  stopifnot(lambda>0, component_rate>0, mass>=0, mass<1, share>=0, share<=1,
            mode %in% c('parametric','nonparametric'))
  y <- 0:max(15,ceiling(qpois(.99999,lambda)))
  special <- c(0,5,10)
  if(mode=='parametric') {
    weights <- dpois(special,component_rate);weights<-weights/sum(weights)
    modified <- VGAM::dgaitdpois(y,lambda.p=lambda,i.mix=special,pstr.mix=mass,lambda.i=component_rate)
  } else {
    weights <- c(share,(1-share)/2,(1-share)/2)
    modified <- VGAM::dgaitdpois(y,lambda.p=lambda,i.mlm=special,pstr.mlm=mass*weights,byrow.aid=TRUE)
  }
  list(y=y,parent=dpois(y,lambda),modified=modified,special=special,weights=weights)
}

link_specifications <- list(
  identity=list(label='Identity · unrestricted parameter',domain='All real numbers',
    forward=function(theta)theta,inverse=function(eta)eta,range=c(-4,4),tex='\\theta=\\eta',r='identitylink'),
  log=list(label='Log · positive parameter',domain='Positive numbers',
    forward=log,inverse=exp,range=c(.02,12),tex='\\theta=e^{\\eta}',r='loglink'),
  logit=list(label='Logit · probability',domain='Between zero and one',
    forward=qlogis,inverse=plogis,range=c(.005,.995),tex='\\theta=\\frac{1}{1+e^{-\\eta}}',r='logitlink'),
  probit=list(label='Probit · probability',domain='Between zero and one',
    forward=qnorm,inverse=pnorm,range=c(.005,.995),tex='\\theta=\\Phi(\\eta)',r='probitlink'),
  cloglog=list(label='Complementary log-log · probability',domain='Between zero and one',
    forward=function(theta)log(-log1p(-theta)),inverse=function(eta)-expm1(-exp(eta)),range=c(.005,.995),tex='\\theta=1-e^{-e^{\\eta}}',r='clogloglink')
)
vglm_link_calculation <- function(model='zip',x=0,a0=-1,a1=-2,b0=1,b1=2) {
  stopifnot(model %in% c('zip','nb'),all(is.finite(c(x,a0,a1,b0,b1))))
  eta1 <- a0+a1*x;eta2<-b0+b1*x
  if(model=='zip') {
    first<-plogis(eta1);second<-exp(eta2)
    list(eta1=eta1,eta2=eta2,first=first,second=second,mean=(1-first)*second,
         variance=(1-first)*second*(1+first*second),pzero=first+(1-first)*exp(-second))
  } else {
    first<-exp(eta1);second<-exp(eta2)
    list(eta1=eta1,eta2=eta2,first=first,second=second,mean=first,
         variance=first+first^2/second,pzero=dnbinom(0,mu=first,size=second))
  }
}

poisson_irls_trace <- function(iterations=8L) {
  set.seed(42)
  d<-data.frame(x=runif(120,-1,1));d$y<-rpois(120,exp(.3+.6*d$x))
  X<-model.matrix(~x,d);beta<-c(0,0)
  rows<-vector('list',iterations+1L)
  for(t in 0:iterations) {
    eta<-drop(X%*%beta);mu<-exp(eta)
    rows[[t+1L]]<-data.frame(iteration=t,intercept=beta[1],slope=beta[2],loglik=sum(dpois(d$y,mu,log=TRUE)),score_max=max(abs(crossprod(X,d$y-mu))))
    if(t<iterations)beta<-lm.wfit(X,eta+(d$y-mu)/mu,w=mu)$coefficients
  }
  result<-do.call(rbind,rows);rownames(result)<-NULL;result
}

load_case_data <- function(name) {
  stopifnot(name %in% c('machinists','lpossums','pneumo','hunua'))
  env<-new.env();utils::data(list=name,package='VGAM',envir=env);env[[name]]
}
fit_count_case <- function(name='machinists') {
  stopifnot(name %in% c('machinists','lpossums'))
  raw<-load_case_data(name);d<-raw;names(d)[1]<-'y'
  fits<-list(Poisson=VGAM::vglm(y~1,VGAM::poissonff(),data=d,weights=ofreq),
             NB=VGAM::vglm(y~1,VGAM::negbinomial(),data=d,weights=ofreq))
  if(name=='lpossums')fits$ZIP<-VGAM::vglm(y~1,VGAM::zipoisson(),data=d,weights=ofreq)
  N<-sum(d$ofreq);cutoff<-max(d$y);support<-0:cutoff
  observed<-vapply(support,function(k)sum(d$ofreq[d$y==k]),numeric(1))
  pmfs<-lapply(names(fits),function(model){
    eta<-as.numeric(predict(fits[[model]],type='link')[1,])
    if(model=='Poisson')p<-dpois(support,exp(eta[1]))
    else if(model=='NB')p<-dnbinom(support,mu=exp(eta[1]),size=exp(eta[2]))
    else p<-VGAM::dzipois(support,lambda=exp(eta[2]),pstr0=plogis(eta[1]))
    c(p,max(0,1-sum(p)))
  });names(pmfs)<-names(fits)
  comparison<-do.call(rbind,lapply(names(fits),function(model){
    fit<-fits[[model]];data.frame(Model=model,Parameters=length(coef(fit)),LogLik=as.numeric(logLik(fit)),AIC=as.numeric(AIC(fit)),Mean=as.numeric(predict(fit,type='response')[1]),Zero_probability=pmfs[[model]][1],Expected_zeros=N*pmfs[[model]][1])
  }))
  comparison$Delta_AIC<-comparison$AIC-min(comparison$AIC)
  list(name=name,raw=raw,data=d,fits=fits,N=N,support=support,labels=c(as.character(support),paste0('>',cutoff)),observed=c(observed,0),pmfs=pmfs,comparison=comparison,
       empirical_mean=weighted.mean(d$y,d$ofreq),empirical_variance=var(rep(d$y,d$ofreq)))
}
fit_ordinal_case <- function() {
  raw<-load_case_data('pneumo');d<-transform(raw,let=log(exposure.time))
  fits<-list(Ordinal=VGAM::vglm(cbind(normal,mild,severe)~let,VGAM::cumulative(parallel=TRUE,reverse=FALSE),data=d),
             Multinomial=VGAM::vglm(cbind(normal,mild,severe)~let,VGAM::multinomial(refLevel='normal'),data=d))
  grid<-data.frame(exposure.time=seq(min(d$exposure.time),max(d$exposure.time),length.out=160));grid$let<-log(grid$exposure.time)
  probabilities<-lapply(fits,function(fit)predict(fit,newdata=grid,type='response'))
  comparison<-do.call(rbind,lapply(names(fits),function(model)data.frame(Model=model,Parameters=length(coef(fits[[model]])),AIC=as.numeric(AIC(fits[[model]])),LogLik=as.numeric(logLik(fits[[model]])))))
  list(raw=raw,data=d,fits=fits,grid=grid,probabilities=probabilities,totals=rowSums(d[,c('normal','mild','severe')]),comparison=comparison)
}
fit_ecology_case <- function(species='agaaus',df=3) {
  stopifnot(species %in% c('agaaus','kniexc'),df %in% 2:5)
  raw<-load_case_data('hunua');d<-data.frame(altitude=raw$altitude,y=raw[[species]])
  linear<-VGAM::vglm(y~altitude,VGAM::binomialff(),data=d)
  smooth<-VGAM::vgam(y~s(altitude,df=df),VGAM::binomialff(),data=d)
  grid<-data.frame(altitude=seq(min(d$altitude),max(d$altitude),length.out=160))
  p_linear<-as.numeric(predict(linear,grid,type='response'));p_smooth<-as.numeric(predict(smooth,grid,type='response'))
  # This is an in-sample descriptive loss, not a validation score.
  loss<-function(fit) {p<-as.numeric(predict(fit,type='response'));-mean(d$y*log(pmax(p,1e-12))+(1-d$y)*log(pmax(1-p,1e-12)))}
  bins<-cut(d$altitude,breaks=seq(-.1,max(d$altitude)+1,length.out=9),include.lowest=TRUE)
  groups<-split(d,bins,drop=TRUE)
  empirical<-do.call(rbind,lapply(groups,function(g)data.frame(altitude=mean(g$altitude),proportion=mean(g$y),n=nrow(g))))
  list(raw=raw,data=d,linear=linear,smooth=smooth,grid=grid,p_linear=p_linear,p_smooth=p_smooth,empirical=empirical,
       comparison=data.frame(Model=c('Linear logit','Additive logit'),Training_log_loss=c(loss(linear),loss(smooth))))
}
