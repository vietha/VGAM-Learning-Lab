# Run from the project root: Rscript tests/check.R
source('app.R')
stopifnot(nrow(workshop)==5L, length(chapters)==54L)
stopifnot(!'workshop' %in% names(shiny::resourcePaths()))
# GLM and VGLM agree for the same Poisson likelihood.
set.seed(42)
d <- data.frame(x=runif(400,-1,1)); d$y<-rpois(400,exp(.7+.8*d$x))
a<-glm(y~x,poisson(),data=d); b<-vglm(y~x,poissonff(),data=d)
stopifnot(max(abs(fitted(a)-fitted(b)))<1e-5)
# Validate live fits at default and extreme controls.
for(pi in c(.05,.3,.7)) for(slope in c(-1.5,.8,1.5)) {
  f<-fit_counts(simulate_counts(200,pi,slope))
  stopifnot(length(AIC(f$zip))==1,all(is.finite(f$zip_mean)),all(f$zip_mean>0))
}
# Check the probability identities taught in the count labs.
for(lambda in c(.5,3,8)) {
  y<-0:200;p<-dpois(y,lambda)
  trunc<-ifelse(y==0,0,p/(1-p[1]))
  stopifnot(abs(sum(trunc)-1)<1e-10)
  for(delta in c(-1.5,0,1.5)) {
    p0<-exp(-lambda*exp(-delta)); alt<-ifelse(y==0,p0,(1-p0)*p/(1-p[1]))
    stopifnot(abs(sum(alt)-1)<1e-10,all(alt>=0))
    if(delta==0)stopifnot(max(abs(p-alt))<1e-10)
  }
}
# Verify the regrouped combo normalizer against VGAM's full GAITD PMF.
y<-0:100;f<-dpois(y,3);A<-1;I<-5;D<-6;T<-0
alpha<-.1;phi<-.05;psi<-.005
Delta<-(1-alpha-phi+psi)/(1-sum(dpois(A,3))-sum(dpois(T,3)))
combo<-Delta*f;combo[y %in% T]<-0;combo[y %in% A]<-alpha
combo[y %in% I]<-combo[y %in% I]+phi
combo[y %in% D]<-combo[y %in% D]-psi
reference<-VGAM::dgaitdpois(y,lambda.p=3,a.mlm=A,pobs.mlm=alpha,
  i.mlm=I,pstr.mlm=phi,d.mlm=D,pdip.mlm=psi,truncate=T,byrow.aid=TRUE)
stopifnot(max(abs(combo-reference))<1e-12,abs(sum(combo)-1)<1e-12,all(combo>=0))
root<-uniroot(function(eta)1-eta/2*tanh(eta/2),c(2,3))$root
stopifnot(abs(root-2.39935728)<1e-4)
# Workshop calculations agree with fitted likelihood tests and root landmarks.
hd<-psi_hd_curve(R0=25)
stopifnot(hd$derivative[hd$R==91]>0,hd$derivative[hd$R==92]<0)
r<-psi_diagnostics(92,25);f<-r$fit;d<-r$data
null<-vglm(cbind(yes,no)~1,binomialff(),data=d)
stopifnot(abs(as.numeric(2*(logLik(f)-logLik(null)))-hd$LR[hd$R==92])<1e-8)
stopifnot(abs((coef(f)[2]/sqrt(vcov(f)[2,2]))^2-hd$Wald[hd$R==92])<1e-8)
stopifnot(isTRUE(r$table$HDE[2]))
roots<-vapply(1:4,function(k)max(psi_derivative_roots(k)),numeric(1))
stopifnot(max(abs(roots-c(2.39935728,4.33845,6.22358,8.13000)))<1e-4,
          max(abs(psi_logit_wsdm(c(0,roots))-0:4))<1e-4)
x<-seq(-8,8,length.out=100)
stopifnot(max(abs(psi_logit_wsdm(x)-psi_logit_wsdm(-x)))<1e-12)
nbp<-psi_nb_profile(.8)
stopifnot(abs(nbp$table$Statistic[1]-nbp$table$Statistic[2])>.5)
seqfit<-psi_separation_sequence('separation',12)
stopifnot(all(c('estimate','SE','Wald','COPS','COPSD','WSDM') %in% names(seqfit$trace)),nrow(seqfit$trace)==24)
# Links round-trip and agree with the package's inverse-link implementations.
for(spec in link_specifications) {
  eta<-seq(-3,3,length.out=31)
  theta<-spec$inverse(eta)
  stopifnot(max(abs(spec$forward(theta)-eta))<1e-6)
  vgam_inverse<-getExportedValue('VGAM',spec$r)(eta,inverse=TRUE)
  stopifnot(max(abs(theta-vgam_inverse))<1e-10)
}
z<-vglm_link_calculation('zip',x=0)
stopifnot(abs(z$mean-(1-plogis(-1))*exp(1))<1e-12)
n<-vglm_link_calculation('nb',x=0)
stopifnot(abs(n$variance-(exp(-1)+exp(-2)/exp(1)))<1e-12)
# Check GAITD special-value probabilities against the explicit mixture identity.
for(mode in c('parametric','nonparametric')) for(mass in c(0,.3,.7)) {
  g<-gaitd_inflation(lambda=3,mass=mass,component_rate=5,share=.6,mode=mode)
  expected<-(1-mass)*g$parent
  expected[match(g$special,g$y)]<-expected[match(g$special,g$y)]+mass*g$weights
  stopifnot(max(abs(g$modified-expected))<1e-12,all(g$modified>=0),abs(sum(g$modified)-1)<1e-5)
}
sm<-smoothing_example(4);stopifnot(all(is.finite(sm$smooth)),length(sm$smooth)==200L)
w<-wald_curve();stopifnot(all(is.finite(w$z)),max(w$z)>tail(w$z,1))
# Built-in dataset cases: frequency weights, tail mass, and probability reconstruction.
for(name in c('machinists','lpossums')) {
  r<-fit_count_case(name)
  stopifnot(r$N==if(name=='machinists')414 else 151)
  for(model in names(r$fits)) {
    p<-r$pmfs[[model]]
    stopifnot(all(p>=0),abs(sum(p)-1)<1e-12,abs(sum(r$N*p)-r$N)<1e-9)
    y<-rep(r$data$y,r$data$ofreq)
    fam<-switch(model,Poisson=VGAM::poissonff(),NB=VGAM::negbinomial(),ZIP=VGAM::zipoisson())
    expanded<-VGAM::vglm(y~1,fam)
    stopifnot(abs(as.numeric(logLik(r$fits[[model]]))-as.numeric(logLik(expanded)))<1e-7)
  }
}
o<-fit_ordinal_case()
for(model in names(o$fits)) {
  p<-o$probabilities[[model]]
  stopifnot(all(p>=0),all(p<=1),max(abs(rowSums(p)-1))<1e-12)
  fitted<-predict(o$fits[[model]],type='response')
  ll<-sum(vapply(seq_len(nrow(o$data)),function(i)dmultinom(as.numeric(o$data[i,c('normal','mild','severe')]),prob=fitted[i,],log=TRUE),numeric(1)))
  stopifnot(abs(ll-as.numeric(logLik(o$fits[[model]])))<1e-8)
}
eta<-predict(o$fits$Ordinal,type='link');cum<-plogis(eta)
reconstructed<-cbind(cum[,1],cum[,2]-cum[,1],1-cum[,2])
stopifnot(max(abs(reconstructed-predict(o$fits$Ordinal,type='response')))<1e-12)
for(species in c('agaaus','kniexc'))for(df in c(2,5)) {
  e<-fit_ecology_case(species,df)
  stopifnot(all(e$p_smooth>0),all(e$p_smooth<1),min(e$grid$altitude)>=min(e$data$altitude),max(e$grid$altitude)<=max(e$data$altitude),max(abs(plogis(as.numeric(predict(e$smooth,e$grid,type='link')))-e$p_smooth))<1e-12)
}
# Course identity, source mapping and prerequisites are independent of positions.
stopifnot(!anyDuplicated(vapply(chapters,`[[`,character(1),'id')),
          identical(vapply(chapters,`[[`,character(1),'id'),course_order),
          all(vapply(chapters,function(z)nzchar(z$book_ref)&&nzchar(z$prerequisites)&&(is.na(z$source)||z$source %in% 1:5),logical(1))))
tr<-poisson_irls_trace()
set.seed(42);d<-data.frame(x=runif(120,-1,1));d$y<-rpois(120,exp(.3+.6*d$x))
glm_beta<-coef(glm(y~x,poisson(),data=d))
stopifnot(max(abs(as.numeric(tail(tr,1)[c('intercept','slope')])-glm_beta))<1e-7,
          all(diff(tr$loglik)>=-1e-10),tail(tr$score_max,1)<1e-8)
# Run each chapter script whose dependencies are available in the core app.
for(i in seq_along(chapters)) {
  pdf(file.path(tempdir(),paste0('vgam-chapter-',i,'.pdf')))
  invisible(capture.output(eval(parse(text=chapters[[i]]$code),envir=new.env())))
  dev.off()
}
shiny::testServer(server, {
  session$setInputs(search='',pi=.3,slope=.8,n='600',resample=0)
  stopifnot(grepl('Introduction',output$page$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('zip'))
  stopifnot(grepl('Observed zeros',output$lab_numbers$html,fixed=TRUE))
  for(i in seq_along(chapters)){
    session$setInputs(chapter=i)
    stopifnot(grepl(chapter_display_title(chapters[[i]]),output$page$html,fixed=TRUE))
    stopifnot(!grepl('discussion PDF|ChatGPT|your discussion|supplied conversation|during development|local core|Installed VGAM',output$page$html,ignore.case=TRUE))
    stopifnot(!grepl('(?:href|src)="workshop/',output$page$html,perl=TRUE))
    item <- exercise_bank[[i]][[1]]
    session$setInputs(exercise_action=list(action='submit',key=item$id,value=as.character(item$answer)))
    stopifnot(progress$counts()[[i]]$n==1)
  }
  session$setInputs(chapter=chapter_index('links'),link_kind='logit',link_eta=0,link_direction='inverse',linked_model='zip',linked_x=0,link_a0=-1,link_a1=-2,link_b0=1,link_b1=2)
  stopifnot(grepl('0.50000',output$link_value$html,fixed=TRUE))
  stopifnot(grepl('1.9872',output$linked_steps$html,fixed=TRUE))
  session$setInputs(linked_model='nb')
  stopifnot(grepl('0.4177',output$linked_steps$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('smooth'),smooth_df=4)
  stopifnot(grepl('generating mean',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('vfl'),mu=4,size=2)
  stopifnot(grepl('12',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('gaitd'),lambda=3,mix=.3)
  stopifnot(grepl('0.335',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('vfl'),nb_view='variance',dispersion=2)
  stopifnot(grepl('12.00',output$lab_numbers$html,fixed=TRUE))
  for(mode in c('parametric','nonparametric')) {
    session$setInputs(chapter=chapter_index('gaitd'),gaitd_mode=mode,component_rate=5,special_share=.6)
    stopifnot(grepl('Total added mass',output$lab_numbers$html,fixed=TRUE))
  }
  session$setInputs(chapter=chapter_index('flation'),delta=0)
  stopifnot(grepl('0.05',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('boundary'),trials=100)
  stopifnot(grepl('turnover',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('likelihood'),likelihood_rate=3)
  stopifnot(grepl('score U(λ) = 0.0000',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('irls'),irls_iteration=5)
  stopifnot(grepl('Iteration 5',output$lab_numbers$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('design'))
  stopifnot(grepl('Book §3.4',output$page$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('case_counts'),case_count_model='NB',case_count_view='frequency')
  stopifnot(grepl('414 machinists',output$case_interpretation$html,fixed=TRUE))
  stopifnot(grepl('loglink(size)',output$case_coefficients,fixed=TRUE))
  session$setInputs(chapter=chapter_index('case_zeros'),case_count_model='ZIP')
  stopifnot(grepl('151 sites',output$case_interpretation$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('case_ordinal'),case_ordinal_model='Ordinal',case_exposure=30)
  stopifnot(grepl('sum 1.000000',output$case_interpretation$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('case_ecology'),case_species='agaaus',case_df=3)
  stopifnot(grepl('392 sites',output$case_interpretation$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('boundary'),psi_R=92,psi_R0='25',psi_n=100,psi_link='logit',psi_derivative=1,psi_eta=2.5,psi_example='separation',psi_iterations='12',psi_coefficient='x')
  stopifnot(grepl('past the positive-branch',output$psi_hd_note$html,fixed=TRUE))
  stopifnot(grepl('WSDM',output$psi_wsdm_note$html,fixed=TRUE))
  stopifnot(grepl('psi_tabs',output$page$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('constraints'),core_constraint='shared',core_gamma1=1,core_gamma2=-.5)
  stopifnot(grepl('1.00 and 1.00',output$core_note$html,fixed=TRUE))
  session$setInputs(chapter=resources_id)
  stopifnot(grepl('References &amp; resources',output$page$html,fixed=TRUE))
  stopifnot(!grepl('(?:href|src)="workshop/',output$page$html,perl=TRUE))
  stopifnot(!grepl('discussion PDF|ChatGPT|your discussion|Installed VGAM|Core labs run',output$page$html,ignore.case=TRUE))
})
cat('\nAll content, probability, model and Shiny server checks passed.\n')
