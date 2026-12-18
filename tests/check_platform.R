# Numerical, registry and server-contract checks for the expanded learning platform.
source('app.R')
stopifnot(length(course_registry)==55L,!anyDuplicated(names(course_registry)),
  setequal(names(course_registry),course_order),
  all(function_learning_map()$Lesson %in% course_order),
  all(vapply(course_registry,function(x)all(x$prerequisite_ids %in% course_order),logical(1))))
stopifnot(nrow(model_catalogue)>400,all(c('Family','Link','Dataset') %in% model_catalogue$Type),
  all(c('negbinomial','cqo','vgam','rrvglm') %in% model_catalogue$Topic))
stopifnot(grepl('/grc.html$',chapter_help_url(course_registry$rcim)),
          endsWith(chapter_help_url(course_registry$quantiles),
                   '/VGAMdata.html#topic+alaplace1'),
          length(help('alaplace1',package='VGAMdata')) > 0,
          setequal(unlist(study_routes),setdiff(course_order,'orientation')),
          !anyDuplicated(unlist(study_routes)))
for (route in study_routes) stopifnot(!is.unsorted(match(route,course_order)))
for (lesson in course_registry[-1]) {
  stopifnot(any(grepl('^\\s*#',strsplit(lesson$code,'\n')[[1]])))
}
for (lesson in course_registry) {
  links <- chapter_sources(lesson)
  stopifnot(length(links)>=2, !anyDuplicated(links), all(nzchar(names(links))),
            all(startsWith(links,'https://')), chapter_help_url(lesson) %in% links)
}
# Exact downloaded scripts are the executable source of each experiment.
ids<-unique(Filter(Negate(is.null),lapply(course_registry,`[[`,'experiment')))
for(id in ids){
  chapter <- Filter(function(x)identical(x$experiment,id),course_registry)[[1]]
  stopifnot(identical(chapter$code,study_script(id)))
  spec<-experiment_specs()[[id]]
  choices<-if(is.null(spec))list(NULL) else as.list(unname(spec$choices))
  for(choice in choices){
    r<-run_study(id,choice)
    stopifnot(is.null(r$error),all(is.finite(r$predicted)))
    if(!id %in% c('expectiles','flation_fit'))stopifnot(is.finite(as.numeric(logLik(r$fit))))
    if(id=='flation_fit')stopifnot(is.finite(r$loglik),all(r$predicted>0),r$comparison$LR_vs_Poisson>=0)
    if(id %in% names(series_specs())){
      stopifnot(identical(dim(as.matrix(r$observed)),dim(as.matrix(r$predicted))))
      if(id=='ts_integrated')stopifnot(length(r$forecast)==30,all(is.finite(r$forecast)),all(r$data$split[151:180]=='Test'))
      if(id=='ts_var')stopifnot(r$parameter_summary$Spectral_radius<1)
      if(id=='ts_ecm')stopifnot(max(abs(r$data$gap-(r$data$y-2*r$data$x)))<1e-8)
      pdf(NULL)
      tryCatch(for(view in series_views(id))r$draw(r,view),finally=dev.off())
    }
    stopifnot(!r$failed)
    if(id=='quantiles')stopifnot(r$comparison$Fitted_loss >= r$comparison$Minimum_loss-1e-6,
      r$comparison$Fitted_loss-r$comparison$Minimum_loss < .02,
      r$comparison$Fraction_below >= 0, r$comparison$Fraction_below <= 1)
    if(id=='survival')stopifnot(all(r$data$log_time[r$data$event==0]==.8))
    if(id %in% c('nominal','survival'))stopifnot(!length(r$warnings))
    if('curve' %in% study_views(id))stopifnot(any(c('grid','latent','dependence') %in% names(r)))
    if(id=='nominal')stopifnot(max(abs(rowSums(r$predicted)-1))<1e-12)
    if(id %in% c('rr_fit','rcim','cqo','cao','penalized','continuous','capture'))stopifnot(all(r$predicted>0))
    if(id=='rcim'&&choice=='0'){
      expected<-outer(rowSums(r$observed),colSums(r$observed))/sum(r$observed)
      stopifnot(max(abs(r$predicted-expected))<1e-5)
    }
    if(id=='penalized')stopifnot(length(r$curve)==150,nrow(r$data)==500,all(r$curve>0))
    if(id=='capture')stopifnot(r$comparison$Estimated_population>=nrow(r$data))
    cat(id,if(is.null(choice))'' else choice,'OK\n')
  }
}
# Zero flation must give exactly the ordinary Poisson likelihood.
e <- new.env();invisible(capture.output(sys.source('www/examples/course/flation_fit.R',e)))
stopifnot(abs(e$loglik(c(.5,.7,0))-sum(dpois(e$d$y,exp(.5+.7*e$d$x),log=TRUE)))<1e-9)
# Explicit VFL constraints retain the mean/dispersion coefficient directions.
v <- run_study('vfl_fit');B <- coef(v$fit,matrix=TRUE)
stopifnot(abs(B['x',1]-B['x',2])<1e-12,B['x_dispersion',1]==0)
# Invalid controls cannot become executable R code.
stopifnot(inherits(try(study_script('penalized','system("false")'),silent=TRUE),'try-error'))
# Run the module through its public inputs; verify stale settings require a new run.
shiny::testServer(study_lab_server,args=list(current=shiny::reactive(course_registry[['penalized']])),{
  session$setInputs(setting='O-spline',run=0)
  stopifnot(!grepl('fit-available',output$status$html))
  session$setInputs(run=1)
  stopifnot(grepl('fit-available',output$status$html))
  stopifnot(valid()$id=='penalized',nrow(valid()$data)==500)
  session$setInputs(setting='P-spline')
  stopifnot(grepl('Controls changed',output$status$html,fixed=TRUE))
  session$setInputs(run=2)
  stopifnot(valid()$setting=='P-spline')
})
shiny::testServer(server,{
  session$setInputs(restore_chapter='penalized',exercise_restore=list(legacy=c('glm','links')))
  stopifnot(chapter()==chapter_index('penalized'),progress$counts()$glm$n==1,progress$counts()$links$n==1)
  session$setInputs(find_model=1,model_query='negative binomial',model_type='Family',model_category='All')
  stopifnot(chapter()==finder_id,grepl('Find a model',output$page$html,fixed=TRUE),grepl('matching help topic',output$model_results$html,fixed=TRUE))
  session$setInputs(chapter=chapter_index('cao'))
  stopifnot(grepl('course_lab-run',output$page$html,fixed=TRUE),grepl('Application',output$page$html,fixed=TRUE))
})

queries <- c('negative binomial'='negbinomial','NB2'='negbinomial',
  'VGAM::vglm()'='vglm','rcim()'='grc','logit'='logitlink','many zeros'='zipoisson',
  'ZIP'='zipoisson','zero inflation'='zipoisson','zero-inflated poisson'='zipoisson',
  'ordinal logistic regression'='cumulative','counts'='poissonff',
  'binary outcome'='binomialff','continuous response'='uninormal',
  'overdispersed counts'='negbinomial','machinists'='machinists')
for(q in names(queries)){
  rows <- finder_search(q,model_index)$rows
  stopifnot(length(rows)>0,model_catalogue$Topic[rows[1]]==queries[[q]])
}
stopifnot(finder_search('poissson',model_index)$suggestion=='poisson',
  length(finder_search('datasets',model_index)$rows)>0)
shiny::testServer(server,{
  session$setInputs(find_model=1,model_query='NB2',model_type='Family',model_category='Counts and discrete')
  stopifnot(grepl('negbinomial',output$model_results$html))
  session$setInputs(model_type='Dataset')
  stopifnot(grepl('Clear filters',output$model_results$html))
  session$setInputs(model_type='All',model_category='All',model_query='poissson')
  stopifnot(grepl('Try poisson',output$model_results$html))
})
cat('Expanded curriculum, curated analyses and model finder passed.\n')
