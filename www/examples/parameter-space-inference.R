# Parameter Space Inference: reproducible visual experiments
# Related teaching: Thomas W. Yee, Auckland workshop, 16 December 2026.
# Formulas and original figures are referenced in the app; calculations below
# distinguish analytic logistic examples from fitted-model VGAM diagnostics.
library(VGAM)
load_case_data <- function(name) {
  env <- new.env()
  data(list = name, package = "VGAM", envir = env)
  env[[name]]
}

# Statistical calculations for Parameter Space Inference (workshop session 5).
psi_link_curve <- function(link='logit',n=100,null_eta=0) {
  eta<-seq(-8,8,length.out=641)
  if(link=='poisson') {
    theta<-exp(eta);theta0<-exp(null_eta);info<-n*theta
    lr<-2*n*(theta*log(theta/theta0)-theta+theta0)
    score<-n*(theta-theta0)^2/theta0
  } else {
    spec<-switch(link,
      logit=list(inv=plogis,deriv=function(x)plogis(x)*(1-plogis(x))),
      probit=list(inv=pnorm,deriv=dnorm),
      cloglog=list(inv=function(x)-expm1(-exp(x)),deriv=function(x)exp(x-exp(x))),
      cauchit=list(inv=function(x).5+atan(x)/pi,deriv=function(x)1/(pi*(1+x^2))))
    stopifnot(!is.null(spec))
    theta<-spec$inv(eta);theta0<-spec$inv(null_eta)
    # Avoid evaluating Bernoulli likelihoods at floating-point endpoints.
    keep<-theta>1e-10 & theta<1-1e-10;eta<-eta[keep];theta<-theta[keep]
    info<-n*spec$deriv(eta)^2/(theta*(1-theta))
    lr<-2*n*(theta*log(theta/theta0)+(1-theta)*log((1-theta)/(1-theta0)))
    score<-n*(theta-theta0)^2/(theta0*(1-theta0))
  }
  wald<-(eta-null_eta)*sqrt(info)
  data.frame(eta=eta,parameter=theta,information=info,Wald=wald,Wald_squared=wald^2,
    LR=pmax(lr,0),Signed_LR=sign(theta-theta0)*sqrt(pmax(lr,0)),Score=score,
    null_parameter=theta0)
}
psi_hd_curve <- function(N=100,R0=25) {
  R<-seq_len(N-1L);p0<-R0/N;p1<-R/N;beta<-qlogis(p1)-qlogis(p0)
  variance<-1/(N*p0*(1-p0))+1/(N*p1*(1-p1))
  se<-sqrt(variance);z<-beta/se
  pooled<-(R0+R)/(2*N)
  lr<-2*N*(p0*log(p0/pooled)+(1-p0)*log((1-p0)/(1-pooled))+p1*log(p1/pooled)+(1-p1)*log((1-p1)/(1-pooled)))
  score<-N*(p1-p0)^2/(2*pooled*(1-pooled))
  # Derivative with respect to beta, keeping the first group's predictor fixed.
  vprime<- -(1-2*p1)/(N*p1*(1-p1))
  derivative<-1/se-beta*vprime/(2*variance^(3/2))
  data.frame(R=R,p1=p1,beta=beta,se=se,z=z,derivative=derivative,Wald=z^2,LR=pmax(lr,0),Score=score,
             Wald_p=pchisq(z^2,1,lower.tail=FALSE),LR_p=pchisq(pmax(lr,0),1,lower.tail=FALSE),Score_p=pchisq(score,1,lower.tail=FALSE))
}
psi_diagnostics <- function(R=92,R0=25,N=100) {
  d<-data.frame(group=c(0,1),yes=c(R0,R),no=c(N-R0,N-R))
  messages<-character()
  capture<-function(expr)tryCatch(withCallingHandlers(expr,warning=function(w){messages<<-c(messages,conditionMessage(w));invokeRestart('muffleWarning')}),error=function(e){messages<<-c(messages,conditionMessage(e));rep(NA_real_,2)})
  fit<-VGAM::vglm(cbind(yes,no)~group,VGAM::binomialff(),data=d)
  tab<-data.frame(Coefficient=names(coef(fit)),Estimate=as.numeric(coef(fit)),SE=sqrt(diag(vcov(fit))),COPS=as.numeric(capture(VGAM::cops(fit))),COPSD=as.numeric(capture(VGAM::copsd(fit))),WSDM=as.numeric(capture(VGAM::wsdm(fit))),HDE=as.logical(capture(VGAM::hdeff(fit))))
  list(data=d,fit=fit,table=tab,messages=unique(messages))
}
psi_derivatives <- function(eta,n=100,order=0L) {
  stopifnot(order %in% 0:5)
  expr<-expression(sqrt(n)*eta/(2*cosh(eta/2)))[[1]]
  if(order>0)for(i in seq_len(order))expr<-D(expr,'eta')
  eval(expr,list(eta=eta,n=n))
}
psi_derivative_roots <- function(order=1L) {
  stopifnot(order %in% 1:5)
  x<-seq(.001,14,length.out=1500);y<-psi_derivatives(x,order=order)
  changes<-which(head(y,-1)*tail(y,-1)<0)
  vapply(changes,function(i)uniroot(function(z)psi_derivatives(z,order=order),c(x[i],x[i+1]))$root,numeric(1))
}
# Exact symmetric-logit specialization of the workshop's piecewise WSDM.
psi_logit_wsdm <- local({
  roots<-NULL;lambdas<-NULL
  function(eta) {
    if(is.null(roots)) {
      roots<<-c(0,vapply(1:4,function(k)max(psi_derivative_roots(k)),numeric(1)))
      lambdas<<-numeric(4);lambdas[1]<<-roots[2]
      for(d in 1:3)lambdas[d+1]<<- -psi_derivatives(roots[d+1],n=1,order=d-1)/(lambdas[d]*psi_derivatives(roots[d+1],n=1,order=d+1))
    }
    a<-abs(eta);stopifnot(all(a<=roots[5]))
    vapply(a,function(x) {
      if(x<1e-10)return(0)
      d<-min(3L,findInterval(x,roots)-1L)
      wd<-psi_derivatives(x,n=1,order=d);nextd<-psi_derivatives(x,n=1,order=d+1)
      d+wd/(wd+lambdas[d+1]*nextd)
    },numeric(1))
  }
})
psi_wsdm_curve <- function() {
  eta<-seq(-8,8,length.out=401)
  data.frame(eta=eta,wsdm=psi_logit_wsdm(eta),information_fraction=4*plogis(eta)*(1-plogis(eta)))
}
psi_nb_profile <- function(null_size=.8) {
  d<-load_case_data('machinists');y<-d$accidents;w<-d$ofreq;n<-sum(w);mu<-weighted.mean(y,w)
  ll<-function(k)sum(w*dnbinom(y,mu=mu,size=k,log=TRUE))
  khat<-optimize(ll,c(.05,4),maximum=TRUE)$maximum
  expected_info<-function(k) {
    s<-0:qnbinom(.99999999,mu=mu,size=k)
    n*(trigamma(k)-sum(dnbinom(s,mu=mu,size=k)*trigamma(s+k))-1/k+1/(k+mu))
  }
  score<-sum(w*(digamma(y+null_size)-digamma(null_size)+log(null_size)+1-log(null_size+mu)-(null_size+y)/(null_size+mu)))
  k<-seq(.08,2.5,length.out=250)
  list(k=k,loglik=vapply(k,ll,numeric(1)),khat=khat,mu=mu,null=null_size,
    table=data.frame(Test=c('Wald: size κ','Wald: log size','Likelihood ratio','Score'),
      Statistic=c((khat-null_size)^2*expected_info(khat),(log(khat)-log(null_size))^2*khat^2*expected_info(khat),2*(ll(khat)-ll(null_size)),score^2/expected_info(null_size))))
}
psi_separation_sequence <- local({
  cache<-list()
  function(type='separation',niters=18L) {
    key<-paste(type,niters);if(!is.null(cache[[key]]))return(cache[[key]])
    messages<-character()
    capture<-function(expr,len)tryCatch(withCallingHandlers(expr,warning=function(w){messages<<-c(messages,conditionMessage(w));invokeRestart('muffleWarning')}),error=function(e){messages<<-c(messages,conditionMessage(e));rep(NA_real_,len)})
    if(type=='separation') {
      N<-25;d<-data.frame(y=c(rep(0,N),1,rep(1,N-1)),x=c(seq(0,.5,length.out=N),seq(.5,1,length.out=N)));d$y[N]<-1
      form<-y~x;K<-2L
    } else {d<-datasets::iris;form<-Species~Sepal.Length+Sepal.Width+Petal.Length+Petal.Width;K<-10L}
    rows<-list();last<-NULL
    for(it in seq_len(niters)) {
      fit<-capture(if(type=='separation')glm(form,binomial(),data=d,etastart=rep(0,nrow(d)),control=glm.control(maxit=it)) else VGAM::vglm(form,VGAM::multinomial(refLevel=2),data=d,maxit=it),K)
      if(is.numeric(fit))next
      b<-coef(fit);se<-sqrt(diag(vcov(fit)))
      cops<-capture(if(type=='separation')VGAM::cops3(fit) else VGAM::cops(fit),K)
      dist<-capture(if(type=='separation')VGAM::copsd3(fit) else VGAM::copsd(fit),K)
      w<-capture(if(type=='separation')VGAM::wsdm3(fit,retry=FALSE) else VGAM::wsdm(fit,retry=FALSE),K)
      rows[[length(rows)+1L]]<-data.frame(iteration=it,coefficient=names(b),estimate=as.numeric(b),SE=se,Wald=as.numeric(b)/se,COPS=as.numeric(cops),COPSD=as.numeric(dist),WSDM=as.numeric(w))
      last<-fit
    }
    result<-list(data=d,trace=do.call(rbind,rows),fit=last,messages=unique(messages),type=type)
    cache[[key]]<<-result;result
  }
})

# 1. Three test statistics under the logit link.
d <- psi_link_curve("logit", n = 100)
matplot(d$eta, cbind(d$Wald, d$Signed_LR, sign(d$eta)*sqrt(d$Score)),
        type = "l", lty = 1:3, xlab = "Linked parameter", ylab = "Signed statistic")

# 2. Hauck-Donner's two-group example.
d <- psi_hd_curve(N = 100, R0 = 25)
matplot(d$p1, cbind(d$Wald, d$LR, d$Score), type = "l", lty = 1:3,
        xlab = "Second-group success proportion", ylab = "Squared statistic")
psi_diagnostics(R = 92, R0 = 25)$table

# 3. Logistic Wald derivatives and the exact symmetric WSDM construction.
x <- seq(-8, 8, length.out = 400)
plot(x, psi_derivatives(x, order = 1), type = "l",
     xlab = "Log odds", ylab = "First Wald derivative")
abline(h = 0, lty = 2)
vapply(1:4, function(k) max(psi_derivative_roots(k)), numeric(1))
plot(x, psi_logit_wsdm(x), type = "l", xlab = "Log odds", ylab = "WSDM")
abline(h = 1, v = c(-2.399357, 2.399357), lty = 2)

# 4. NB size and log size: one likelihood, different Wald statistics.
r <- psi_nb_profile(null_size = .8)
r$table
plot(r$k, r$loglik, type = "l", xlab = "Size", ylab = "Log likelihood")
plot(log(r$k), r$loglik, type = "l", xlab = "Log size", ylab = "Log likelihood")

# 5. Complete separation: diagnostics at successive iteration limits.
r <- psi_separation_sequence("separation", niters = 12)
tail(r$trace)
r$messages
slope <- subset(r$trace, coefficient == "x")
plot(slope$iteration, slope$COPSD, type = "b", log = "y",
     xlab = "Iteration limit", ylab = "COPSD")
abline(h = 5, lty = 2)

# 6. Optional: Iris multinomial sequence (more computationally intensive).
# iris_sequence <- psi_separation_sequence("iris", niters = 12)
# tail(iris_sequence$trace)
