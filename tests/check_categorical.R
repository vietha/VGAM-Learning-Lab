# Mathematical identities and model restrictions in the categorical pathway.
source('app.R')
stopifnot(all(c('categorical','factor_predictors','nominal','case_ordinal','ordinal_families','partial_po','smooth_ordinal') %in% course_order))
v<-categorical_probability_values(c(2,3,3.5,1.5))
stopifnot(abs(sum(v$Probability)-1)<1e-12,max(abs(v$Continue[1:3]+v$Stop[1:3]-1))<1e-12,all(diff(v$Cumulative)>0))
reconstruct <- function(eta,family) {
  eta<-as.matrix(eta);M<-ncol(eta)
  if(family %in% c('cumulative','propodds')){
    F<-plogis(eta)
    return(cbind(F[,1],F[,2:M,drop=FALSE]-F[,1:(M-1),drop=FALSE],1-F[,M]))
  }
  if(family=='acat'){
    logweights<-cbind(0,t(apply(eta,1,cumsum)))
    logweights<-logweights-apply(logweights,1,max)
    weights<-exp(logweights)
    return(weights/rowSums(weights))
  }
  q<-if(family=='cratio')plogis(eta) else 1-plogis(eta)
  reached<-t(apply(q,1,cumprod))
  cbind((1-q)*cbind(1,reached[,1:(M-1),drop=FALSE]),reached[,M])
}
fits<-list()
for(family in c('cumulative','propodds','acat','cratio','sratio')){
  r<-run_study('ordinal_families',family);stopifnot(is.null(r$error),r$n_trials==371)
  z<-r$profiles[[1]]
  stopifnot(max(abs(reconstruct(z$eta,family)-z$probabilities))<1e-10,
    all(z$probabilities>0),max(abs(rowSums(z$probabilities)-1))<1e-12,
    min(z$x)>=5.8,max(z$x)<=51.5)
  # Native grouped multinomial likelihood includes group combinatorial constants.
  Y<-as.matrix(r$data[,c('normal','mild','severe')]);p<-r$predicted
  explicit<-sum(lgamma(rowSums(Y)+1)-rowSums(lgamma(Y+1))+rowSums(Y*log(p)))
  stopifnot(abs(explicit-as.numeric(logLik(r$fit)))<1e-7)
  fits[[family]]<-r
}
stopifnot(max(abs(fits$cumulative$predicted-fits$propodds$predicted))<1e-8,
  max(abs(fits$cratio$predicted-fits$sratio$predicted))<1e-7,
  max(abs(coef(fits$cratio$fit,matrix=TRUE)+coef(fits$sratio$fit,matrix=TRUE)))<1e-6)
for(setting in c('proportional','partial','nonparallel')){
  r<-run_study('partial_po',setting);stopifnot(is.null(r$error),r$n_trials==2720)
  if(setting=='partial'){
    B<-coef(r$fit,matrix=TRUE);H<-constraints(r$fit)
    stopifnot(diff(range(B['age_std',]))<1e-12,
      ncol(H[['age_std']])==1,ncol(H[['sexM']])==3,
      max(abs(fitted(r$fit)-fitted(r$equivalent)))<1e-8)
  }
  stopifnot(all(diff(r$comparison$Log_likelihood)>=-1e-7),
    identical(r$comparison$Free_coefficients,c(5L,7L,9L)))
  for(z in r$profiles){
    stopifnot(all(z$probabilities>0),max(abs(rowSums(z$probabilities)-1))<1e-12,
      max(abs(reconstruct(z$eta,'cumulative')-z$probabilities))<1e-10)
  }
}
for(setting in c('linear','smooth3','smooth5','partial')){
  r<-run_study('smooth_ordinal',setting);stopifnot(is.null(r$error))
  for(z in r$profiles)stopifnot(all(z$probabilities>0),max(abs(reconstruct(z$eta,'cumulative')-z$probabilities))<1e-10)
  H<-constraints(r$fit)
  smooth_names<-grep('s\\(',names(H),value=TRUE)
  if(length(smooth_names))stopifnot(all(vapply(H[smooth_names],ncol,integer(1))==1L))
}
for(reference in c('A','B')){
  r<-run_study('factor_predictors',reference)
  stopifnot(r$comparison$Maximum_fitted_difference<1e-8)
}
# The categorical probability view runs through the shared module, including profiles.
shiny::testServer(study_lab_server,args=list(current=shiny::reactive(course_registry[['partial_po']])),{
  session$setInputs(setting='partial',run=0)
  session$setInputs(run=1,view='probability',profile='Simulated sex M')
  stopifnot(length(valid()$profiles)==2,nrow(valid()$profiles[[1]]$probabilities)==121)
  stopifnot(grepl('logit P',output$analysis_note$html,fixed=TRUE),grepl('sex',output$constraints,fixed=TRUE))
  for(view in c('probability','cumulative','link','fitted','residual')){
    session$setInputs(view=view)
    stopifnot(!is.null(output$plot))
  }
})
cat('Categorical probability identities, equivalent models, constraints and interactive profiles passed.\n')
for(id in c('ordinal_families','partial_po','smooth_ordinal')){
  r <- run_study(id,experiment_specs()[[id]]$default)
  for(z in r$profiles){
    stopifnot(length(z$alternatives)>=3,identical(z$probabilities,z$alternatives[[r$setting]]))
    for(p in z$alternatives)stopifnot(identical(colnames(p),colnames(z$probabilities)),
      all(p>=0),max(abs(rowSums(p)-1))<1e-8)
  }
}
stopifnot(grepl('crossing',as.character(probability_comparison(list(bad=matrix(c(.5,-.1,.6),1)),1))))
shiny::testServer(study_lab_server,args=list(current=shiny::reactive(course_registry$ordinal_families)),{
  session$setInputs(setting='cumulative',run=1,view='probability',point=5.8)
  stopifnot(profile_index()==1,grepl('multinomial',output$profile_values$html))
  session$setInputs(point=51.5)
  stopifnot(profile_index()==121,grepl('51.50',output$profile_values$html))
})
