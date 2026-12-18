# Shared interfaces for curated, reproducible analyses and package discovery.
experiment_specs <- function() c(series_specs(),list(
  gaitd_sleep=list(label='GT-expansion multiplier',choices=setNames(as.character(1:8),paste('Multiplier',1:8)),default='5',type='integer'),
  ordinal_families=list(label='Ordinal probability model',choices=c('Cumulative logit'='cumulative','Proportional odds (same direction)'='propodds','Adjacent categories'='acat','Continuation ratio'='cratio','Stopping ratio'='sratio'),default='cumulative',type='character'),
  partial_po=list(label='Cumulative-logit constraints',choices=c('Proportional odds'='proportional','Partial proportional odds'='partial','Nonparallel slopes'='nonparallel'),default='partial',type='character'),
  smooth_ordinal=list(label='Ordinal effect specification',choices=c('Linear proportional odds'='linear','Shared smooth: 3 df'='smooth3','Shared smooth: 5 df'='smooth5','Shared smooth, nonparallel factor'='partial'),default='smooth3',type='character'),
  factor_predictors=list(label='Reference wool level',choices=c('A','B'),default='A',type='character'),
  flation_fit=list(label='Generating flation delta',choices=c('Deflation: −0.5'='-0.5','Poisson: 0'='0','Inflation: 0.5'='0.5'),default='0.5',type='numeric'),
  rr_fit=list(label='Interaction rank', choices=c('Rank 1'='1','Rank 2'='2'), default='1', type='integer'),
  rcim=list(label='Interaction rank', choices=c('Rank 0'='0','Rank 1'='1','Rank 2'='2'), default='1', type='integer'),
  cqo=list(label='Optimization starts', choices=c('2 starts'='2','4 starts'='4'), default='2', type='integer'),
  cao=list(label='Optimization starts', choices=c('2 starts'='2','4 starts'='4'), default='2', type='integer'),
  penalized=list(label='Smoothing method', choices=c('Backfitting','O-spline','P-spline'),default='O-spline',type='character'),
  quantiles=list(label='Quantile probability',choices=c('0.25','0.5','0.75'),default='0.5',type='numeric'),
  expectiles=list(label='Asymmetric loss weight',choices=c('0.1','1','10'),default='1',type='numeric'),
  capture=list(label='Generating encounter rate',choices=c('0.5','1.5','3'),default='1.5',type='numeric')))

study_script <- function(id, setting=NULL) {
  stopifnot(id %in% c(names(series_specs()),'rr_fit','rcim','cqo','cao','penalized','continuous','location_scale',
    'bivariate','nominal','quantiles','expectiles','extremes','censored','capture','validation','vfl_fit','gaitd_fit','copula','survival','flation_fit','ordinal_families','partial_po','smooth_ordinal','factor_predictors','gaitd_sleep'))
  code <- readLines(file.path('www','examples','course',paste0(id,'.R')), warn=FALSE)
  if(id %in% names(series_specs()))code<-c(code,readLines('www/examples/course/time_plots.R'))
  spec <- experiment_specs()[[id]]
  if (!is.null(spec)) {
    if (is.null(setting)) setting <- spec$default
    stopifnot(length(setting)==1L, setting %in% unname(spec$choices))
    literal <- if (spec$type=='character') encodeString(setting,quote='"') else
      if(spec$type=='integer')paste0(as.integer(setting),'L') else as.character(as.numeric(setting))
    code[grepl('^setting <- ',code)] <- paste('setting <-',literal)
  }
  paste(code,collapse='\n')
}

run_study <- function(id, setting=NULL) {
  code <- study_script(id,setting)
  env <- new.env(parent=globalenv())
  messages <- warnings <- character()
  # Preserve the session's RNG state; examples deliberately set their own seed.
  had_seed <- exists('.Random.seed',.GlobalEnv,inherits=FALSE)
  if(had_seed) old_seed <- get('.Random.seed',.GlobalEnv)
  on.exit(if(had_seed)assign('.Random.seed',old_seed,.GlobalEnv) else if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv),add=TRUE)
  err <- NULL
  transcript <- capture.output(tryCatch(withCallingHandlers(
    eval(parse(text=code),envir=env),
    warning=function(w){warnings<<-c(warnings,conditionMessage(w));messages<<-c(messages,conditionMessage(w));invokeRestart('muffleWarning')},
    message=function(m){messages<<-c(messages,conditionMessage(m));invokeRestart('muffleMessage')}),
    error=function(e){err<<-conditionMessage(e)}))
  if(!is.null(err))return(list(id=id,setting=setting,code=code,error=err,messages=unique(messages)))
  r <- env$result
  if(id %in% names(series_specs()))r$draw <- env$draw_series
  stopifnot(is.list(r),!is.null(r$fit),all(is.finite(r$predicted)))
  r$warnings <- unique(warnings)
  r$failed <- any(grepl('convergence not obtained|did not converge|failed to converge',warnings,ignore.case=TRUE))
  r$id<-id;r$setting<-setting;r$code<-code;r$messages<-unique(messages)
  if(is.null(r$coefficients))r$coefficients <- coef(r$fit,matrix=TRUE)
  ll <- if(is.null(r$loglik))as.numeric(logLik(r$fit)) else r$loglik
  r$summary <- data.frame(Quantity=c('Training rows','Response columns',if(length(ll))'Log likelihood' else 'Log likelihood (not defined by this family)'),
    Value=c(nrow(as.matrix(r$observed)),ncol(as.matrix(r$observed)),if(length(ll))ll else NA_real_))
  if(!is.null(r$n_trials))r$summary<-rbind(r$summary,data.frame(Quantity='Individuals represented by grouped counts',Value=r$n_trials))
  r
}

study_status <- function(r) {
  if(isTRUE(r$failed))return('The fit did not converge. Estimates and plots are withheld. Check the warnings and model specification before refitting.')
  if(!length(r$warnings))return('Analysis fitted. Check the plot and assumptions before interpreting coefficients.')
  if(r$id=='quantiles' && any(grepl('half-step',r$warnings)))
    return('The fit stopped at a shortened step. Compare the two check losses below. Treat standard errors and residual diagnostics as unreliable.')
  if(r$id=='rcim' && all(r$warnings=='NAs introduced by coercion'))
    return('VGAM checks whether the column labels start with digits. The conversion warning concerns the labels. Verify the fitted table and margins below.')
  if(r$id=='cqo')return('Check the fitting warnings. Very small working weights can signal sparse responses. Compare solutions across starting values before interpreting the gradient.')
  'The model returned estimates with warnings. Review them before using the results.'
}

study_views <- function(id) {
  c('Observed and fitted'='fitted','Response residuals'='residual',
    if(id %in% c('cao','cqo','rr_fit'))c('Fitted responses along the first axis'='curve')
    else if(id=='copula')c('Dependence contours'='curve')
    else if(id=='survival')c('Survival at time 1.5'='curve')
    else if(id %in% c('penalized','continuous','location_scale','quantiles','expectiles'))c('Fitted response curve'='curve'))
}

probability_comparison <- function(models,i) {
  ok <- vapply(models,function(p)all(is.finite(p)) && all(p>=0) &&
    all(abs(rowSums(p)-1)<1e-8),logical(1))
  tagList(
    if(any(!ok))div(class='callout',role='alert',
      paste('Invalid probabilities on the grid. Check for crossing thresholds in',paste(names(models)[!ok],collapse=', '))),
    if(any(ok))lab_table(data.frame(Model=names(models)[ok],
      do.call(rbind,lapply(models[ok],function(p)p[i,])),check.names=FALSE)))
}

study_lab_ui <- function(id, experiment) {
  ns <- shiny::NS(id); spec<-experiment_specs()[[experiment]]
  temporal <- experiment %in% names(series_specs())
  categorical <- experiment %in% c('ordinal_families','partial_po','smooth_ordinal','nominal')
  shiny::div(class='lab-card',shiny::h2('Fit the model'),
    shiny::p(if(is.null(spec))'Select Run analysis, then change Visualization to inspect the same fit from different angles.'
      else paste0('Run the analysis with the initial setting. Record one result, change “',spec$label,'” and run again. Changing Visualization alone keeps the fit fixed.')),
    if(!temporal)study_dataset_ui(experiment),
    if(!is.null(spec))shiny::selectInput(ns('setting'),spec$label,spec$choices,selected=spec$default),
    shiny::actionButton(ns('run'),'Run analysis',class='btn-primary'),
    shiny::uiOutput(ns('status')),
    shiny::div(class='study-results',
    shiny::uiOutput(ns('profile_controls')),shiny::uiOutput(ns('analysis_note')),
    shiny::selectInput(ns('view'),'Visualization',if(temporal)series_views(experiment) else if(categorical)c('Category probabilities'='probability',if(experiment!='nominal')c('Cumulative probabilities'='cumulative'),'Linked predictors'='link','Observed and fitted proportions'='fitted','Proportion residuals'='residual') else study_views(experiment)),
    shiny::div(`aria-describedby`=ns('plot_guide'),role='group',`aria-label`='Analysis plot',shiny::plotOutput(ns('plot'),height='420px')),
    shiny::textOutput(ns('plot_guide'),container=function(...)shiny::p(class='figure-caption',...)),
    if(categorical)shiny::uiOutput(ns('profile_values')),
    shiny::div(class='table-wrap',shiny::tableOutput(ns('metrics'))),
    shiny::div(class='table-wrap',shiny::tableOutput(ns('parameters'))),
    shiny::div(class='table-wrap',shiny::tableOutput(ns('comparison'))),
    shiny::tags$details(shiny::tags$summary('Coefficient matrix and model output'),shiny::verbatimTextOutput(ns('coefficients'))),
    shiny::tags$details(shiny::tags$summary('Coefficient constraint matrices'),shiny::verbatimTextOutput(ns('constraints'))),
    shiny::tags$details(shiny::tags$summary('Dataset preview and variable names'),shiny::tableOutput(ns('preview'))),
    shiny::downloadButton(ns('data'),'Analysis data · CSV')))
}

study_lab_server <- function(id,current) shiny::moduleServer(id,function(input,output,session){
  cache <- new.env(parent=emptyenv())
  selected <- shiny::reactive({x<-current();shiny::req(!is.null(x$experiment));x$experiment})
  setting <- shiny::reactive({spec<-experiment_specs()[[selected()]];if(is.null(spec))NULL else {v<-input$setting;shiny::req(v %in% unname(spec$choices));v}})
  # Hidden outputs may first request the result on the first real click.
  result <- shiny::eventReactive(input$run,{
    shiny::req(input$run > 0)
    key<-paste(selected(),setting(),as.character(packageVersion('VGAM')),collapse=':')
    if(!exists(key,cache,inherits=FALSE)){
      value<-shiny::withProgress(message='Fitting the curated analysis',value=.3,run_study(selected(),setting()))
      assign(key,value,cache)
    }
    get(key,cache,inherits=FALSE)
  },ignoreInit=FALSE)
  fresh <- shiny::reactive({r<-result();shiny::req(identical(r$id,selected()),identical(r$setting,setting()));r})
  valid <- shiny::reactive({
    r <- fresh()
    shiny::req(is.null(r$error),!isTRUE(r$failed))
    r
  })
  output$status<-shiny::renderUI({
    if(is.null(input$run)||input$run==0)return(shiny::p(role='status','Select Run analysis to fit this example.'))
    r<-result()
    if(!identical(r$id,selected())||!identical(r$setting,setting()))return(shiny::p(role='status','Controls changed. Run analysis to update the results.'))
    if(!is.null(r$error))return(shiny::div(class='callout',role='alert',r$error))
    shiny::tagList(shiny::p(role='status',class=if(!isTRUE(r$failed))'fit-available',study_status(r)),
      if(length(r$messages))shiny::tags$details(open=NA,shiny::tags$summary('Fitting warnings and messages'),shiny::tags$ul(lapply(r$messages,shiny::tags$li))))
  })
  profile_data <- reactive({
    profiles <- req(valid()$profiles)
    key <- if(isTRUE(input$profile %in% names(profiles)))input$profile else names(profiles)[1]
    profiles[[key]]
  })
  profile_index <- reactive({
    x <- profile_data()$x
    if(is.null(input$point))ceiling(length(x)/2) else which.min(abs(x-input$point))
  })
  output$profile_controls <- renderUI({
    profiles <- req(valid()$profiles)
    z <- profiles[[1]]
    div(class='lab-controls',
      if(length(profiles)>1)selectInput(session$ns('profile'),'Prediction profile',choices=names(profiles)),
      sliderInput(session$ns('point'),paste(z$xlab,'· nearest grid point'),min(z$x),max(z$x),median(z$x),step=.1))
  })
  output$profile_values <- renderUI({
    req(input$view %in% c('probability','cumulative','link'))
    z <- profile_data()
    i <- profile_index()
    p <- z$probabilities[i,]
    values <- data.frame(Category=names(p),Probability=p)
    if(selected()!='nominal')values$Cumulative <- cumsum(p)
    tagList(h3(sprintf('%s · %.2f',z$xlab,z$x[i])),lab_table(values),
      if(selected()!='nominal')tagList(
        p(sprintf('Subtract consecutive cumulative probabilities to recover the probability of %s. Using rounded values, %.3f − %.3f ≈ %.3f.',
          names(p)[2],sum(p[1:2]),p[1],p[2])),
        h4('Same profile, different models'),
        p(switch(selected(),
          ordinal_families='The multinomial fit ignores severity order. Compare its severe probability with the cumulative fit. Why do cumulative and propodds agree?',
          partial_po='Recall H from Chapter 9. The partial fit shares the age slope across thresholds but frees the factor slopes. Compare it with proportional and nonparallel fits.',
          smooth_ordinal='This new simulation bends the age effect. Compare the linear and smooth fits at the ends of the age range. The partial fit also frees the factor slopes.')),
        probability_comparison(z$alternatives,i)))
  })
  output$analysis_note<-shiny::renderUI({r<-valid();if(!is.null(r$link_label))shiny::div(class='callout',shiny::strong('Linked predictors: '),r$link_label,shiny::p('Read coefficient signs against this definition. Inspect constraints to identify shared effects.'))})
  output$constraints<-shiny::renderPrint({r<-valid();tryCatch(print(constraints(r$fit)),error=function(e)cat('This explicit optimizer does not use a VGAM constraint object.'))})
  output$plot_guide <- shiny::renderText({
    shiny::req(input$view)
    study_plot_guide(valid(),input$view)
  })
  output$plot<-shiny::renderPlot({
    r<-valid();shiny::req(input$view);y<-as.matrix(r$observed);p<-as.matrix(r$predicted)
    if(!is.null(r$draw))return(r$draw(r,input$view))
    shiny::validate(shiny::need(length(y)==length(p),'This family returns a summary with different dimensions. Inspect its parameter and prediction documentation.'))
    par(mar=c(4.8,4.8,1.5,1),bty='l',cex=1.1)
    if(!is.null(r$frequency)&&input$view!='residual'){
      z<-r$frequency;matplot(z$x,cbind(z$observed,z$fitted),type='h',lwd=3,lty=1,col=c('#a5afb7','#17634b'),xlab='Reported sleep duration (hours)',ylab='Proportion / fitted probability');points(z$x,z$fitted,pch=19,col='#17634b');legend('topright',c('Observed','GAITD fitted'),col=c('#a5afb7','#17634b'),lwd=3,bty='n')
    } else if(input$view %in% c('probability','cumulative','link')&&!is.null(r$profiles)){
      z <- profile_data()
      pgrid <- z$probabilities
      shown<-switch(input$view,probability=pgrid,cumulative=t(apply(pgrid,1,cumsum))[,seq_len(ncol(pgrid)-1),drop=FALSE],link=as.matrix(z$eta))
      colors<-c('#17634b','#b06c19','#386b91','#8460ac','#a64750')
      ylab<-switch(input$view,probability='Category probability',cumulative='Cumulative probability',link='Linked predictor (see definition)')
      labels<-if(input$view=='probability')colnames(pgrid) else if(input$view=='cumulative')paste('P(Y ≤',colnames(pgrid)[seq_len(ncol(pgrid)-1)],')') else paste('Predictor',seq_len(ncol(shown)))
      matplot(z$x,shown,type='l',lwd=2.5,lty=seq_len(ncol(shown)),col=colors[seq_len(ncol(shown))],xlab=z$xlab,ylab=ylab,ylim=if(input$view=='link')range(shown) else c(0,1))
      abline(v=z$x[profile_index()],lty=3,col='#354e60')
      legend('topright',labels,col=colors[seq_len(ncol(shown))],lty=seq_len(ncol(shown)),lwd=2,bty='n',cex=.8)
    } else if(input$view=='curve'&&!is.null(r$dependence)){
      plot(r$dependence,pch=19,col=adjustcolor('#17634b',.35),xlab='Uniform margin U',ylab='Uniform margin V')
      z<-seq(.02,.98,length.out=55);density<-outer(z,z,function(u,v)VGAM::dbifrankcop(u,v,apar=r$copula_parameter))
      contour(z,z,density,add=TRUE,col='#a95e19')
    } else if(input$view=='curve'&&!is.null(r$grid)){
      plot(r$grid,r$curve,type='l',lwd=3,col='#17634b',xlab='Covariate (see data dictionary)',ylab=if(is.null(r$curve_label))'Fitted response summary' else r$curve_label)
      if(!is.null(r$truth)){lines(r$grid,r$truth,lty=2,col='#a95e19',lwd=2);legend('topleft',c('Fitted','Generating mean'),col=c('#17634b','#a95e19'),lty=c(1,2),bty='n')}
    } else if(input$view=='curve'&&!is.null(r$latent)){
      o<-order(r$latent);matplot(r$latent[o],p[o,,drop=FALSE],type='l',lwd=2,lty=1,xlab='Estimated first latent axis',ylab='Fitted response mean',col=c('#17634b','#b06c19','#386b91','#8460ac'))
      legend('topright',colnames(p),col=c('#17634b','#b06c19','#386b91','#8460ac'),lty=1,bty='n',cex=.8)
    } else if(input$view=='residual'){
      plot(as.numeric(p),as.numeric(y-p),pch=19,col=adjustcolor('#17634b',.65),xlab='Fitted response summary',ylab='Response residual');abline(h=0,lty=2)
    } else {plot(as.numeric(p),as.numeric(y),pch=19,col=adjustcolor('#17634b',.65),xlab='Fitted response summary',ylab='Observed response');abline(0,1,lty=2,col='#a95e19')}
  },res=110)
  output$metrics<-shiny::renderTable(valid()$summary,digits=4)
  output$parameters<-shiny::renderTable(valid()$parameter_summary,digits=5)
  output$comparison<-shiny::renderTable(valid()$comparison,digits=5)
  output$coefficients<-shiny::renderPrint({r<-valid();print(r$coefficients);cat('\nFamily parameters (when available):\n');tryCatch(print(Coef(r$fit)),error=function(e)cat('Use the linked coefficient matrix above.'))})
  output$preview<-shiny::renderTable(head(valid()$data,8),digits=3)
  code_for_controls<-shiny::reactive({spec<-experiment_specs()[[selected()]];v<-if(is.null(spec))NULL else if(!is.null(input$setting)&&input$setting %in% unname(spec$choices))input$setting else spec$default;study_script(selected(),v)})
  output$extra_examples<-shiny::renderUI({x<-current();if(length(x$extra_examples))shiny::tagList(shiny::h3('Additional analysis'),shiny::tags$ul(lapply(names(x$extra_examples),function(label)shiny::tags$li(shiny::a(label,href=x$extra_examples[[label]],download=NA)))))})
  output$code<-shiny::renderText(code_for_controls())
  output$script<-shiny::downloadHandler(filename=function()paste0(selected(),'-analysis.R'),content=function(file)writeLines(code_for_controls(),file))
  output$data<-shiny::downloadHandler(filename=function()paste0(selected(),'-data.csv'),content=function(file)write.csv(valid()$data,file,row.names=FALSE))
})

rd_section_text <- function(rd,section) {
  sections<-Filter(function(x)identical(attr(x,'Rd_tag'),paste0('\\',section)),rd)
  trimws(gsub('[[:space:]]+',' ',paste(unlist(sections),collapse=' ')))
}
build_model_catalogue <- function() {
  db<-tools::Rd_db('VGAM')
  rows<-lapply(names(db),function(file){
    rd<-db[[file]];value<-rd_section_text(rd,'value');keywords<-rd_section_text(rd,'keyword')
    aliases<-vapply(Filter(function(x)identical(attr(x,'Rd_tag'),'\\alias'),rd),function(x)paste(unlist(x),collapse=''),character(1))
    title<-rd_section_text(rd,'title');description<-rd_section_text(rd,'description')
    type<-if(grepl('vglmff',value,fixed=TRUE))'Family' else if(grepl('link$',aliases[1])||grepl('link function',tolower(title),fixed=TRUE))'Link' else if(grepl('datasets',keywords,fixed=TRUE))'Dataset' else 'Method or reference'
    data.frame(Topic=sub('\\.Rd$','',file),Title=title,Type=type,Aliases=paste(aliases,collapse=', '),Description=substr(description,1,700),stringsAsFactors=FALSE)
  })
  d <- do.call(rbind,rows)
  d$Type[d$Topic %in% c('vglm','vgam','rrvglm','grc','cao','cqo')] <- 'Method or reference'
  d$Package <- "VGAM"
  d$Parameter_structure <- "Consult family documentation"
  d$Reviewed_fitting_functions <- "Consult family documentation"
  reviews <- list(
    poissonff=c("One predictor", "vglm, vgam, rrvglm, rcim, cqo, cao"),
    binomialff=c("Response-dependent", "vglm, vgam, rrvglm, cqo, cao"),
    negbinomial=c("Two predictors per response", "vglm, vgam, rrvglm, cqo, cao"),
    gamma2=c("Two predictors per response", "vglm, vgam, rrvglm, cqo, cao"),
    uninormal=c("Two predictors per response", "vglm, vgam, rrvglm, rcim"),
    binormal=c("Five predictors", "vglm"),
    multinomial=c("Category-dependent", "vglm, vgam, rrvglm, rcim"),
    cumulative=c("Category-dependent", "vglm, vgam"),
    propodds=c("Category-dependent", "vglm, vgam"),
    acat=c("Category-dependent", "vglm, vgam"),
    cratio=c("Category-dependent", "vglm, vgam"),
    sratio=c("Category-dependent", "vglm, vgam"),
    gaitdpoisson=c("Special-value-set dependent", "vglm"))
  for (alias in names(reviews)) {
    hit <- vapply(strsplit(d$Aliases,", ",fixed=TRUE),function(a)alias %in% a,logical(1))
    d$Parameter_structure[hit] <- reviews[[alias]][1]
    d$Reviewed_fitting_functions[hit] <- reviews[[alias]][2]
  }
  d
}
catalogue_category <- function(text) {
  text<-tolower(text)
  patterns<-c('Zeros, alteration and truncation'='inflated|altered|truncat|gaitd|flated|positive poisson|positive negative',
    'Counts and discrete'='negative binomial|negbinomial|poisson|discrete|geometric|zeta|zipf',
    'Categorical and binary'='multinomial|ordinal|cumulative|binomial|binary|categorical|bradley',
    'Extremes'='extreme|pareto|gumbel|frechet|gev',
    'Quantiles and expectiles'='quantile|expectile|asymmetric.*laplace|asymmetric.*normal|\\blms\\b',
    'Censoring and survival'='censor|tobit|survival|hazard',
    'Multivariate and dependence'='bivariate|multivariate|copula|correlat',
    'Continuous distributions'='normal|gamma|beta|weibull|continuous|distribution|laplace|logistic')
  for(n in names(patterns))if(grepl(patterns[[n]],text))return(n)
  'Other documented topics'
}
model_catalogue <- NULL # Loaded explicitly once after curriculum initialization.

model_finder_ui <- function() shiny::tagList(
  shiny::h1('Find a model'),
  shiny::p(class='chapter-intro',sprintf('Search VGAM %s help topics or choose a starting point below.',packageVersion('VGAM'))),
  bslib::navset_tab(id='reference_tabs',
    bslib::nav_panel('Package reference',
      finder_controls(),
      shiny::uiOutput('model_results'),shiny::downloadButton('catalogue_download','Download complete reference · CSV')),
    bslib::nav_panel('Six modelling functions',shiny::uiOutput('function_map')),
    bslib::nav_panel('Course coverage',shiny::uiOutput('coverage_map')),
    bslib::nav_panel('Glossary',glossary_ui())))

function_learning_map <- function() data.frame(
  Function=c('vglm','vgam','rrvglm','rcim','cqo','cao'),
  Purpose=c('Linked distribution parameters and fixed constraints','Smooth additive predictors, including penalized splines','Estimated reduced-rank coefficient structure','Row and column effects with low-rank interactions','Quadratic responses along constrained latent gradients','Smooth responses along constrained latent gradients'),
  Lesson=c('vglm_framework','penalized','rr_fit','rcim','cqo','cao'),stringsAsFactors=FALSE)

model_finder_server <- function(input,output,session,registry) {
  finder_results(input,output,session,registry)
  output$function_map<-shiny::renderUI({m<-function_learning_map();shiny::tagList(shiny::p('Family support differs between fitting functions. In particular, CQO and CAO accept a restricted set; a vglm family is not automatically supported by ordination methods.'),lapply(seq_len(nrow(m)),function(i)shiny::div(class='resource-card',shiny::h2(paste0(m$Function[i],'()')),shiny::p(m$Purpose[i]),shiny::tags$button(type='button',class='btn btn-outline-primary',`data-chapter`=chapter_index(m$Lesson[i]),'Open learning pathway →'))))})
  output$coverage_map<-shiny::renderUI(shiny::tagList(lapply(registry,function(x)shiny::div(class='coverage-row',shiny::tags$button(type='button',class='chapter-link',`data-chapter`=chapter_index(x$id),x$title),shiny::span(class='coverage-badge',x$coverage)))))
  output$catalogue_download<-shiny::downloadHandler(filename=function()paste0('VGAM-',packageVersion('VGAM'),'-reference.csv'),content=function(file)write.csv(model_catalogue,file,row.names=FALSE))
}

glossary_ui <- function() terminology_glossary_ui()

study_dataset_ui <- function(id) {
  metadata<-switch(id,
    gaitd_sleep=list(name='Workshop sleep-duration frequency table',topic=NULL,text='Reported sleep values are loaded from VGAMdata::xs.nz, restricted to complete values from 3–12 hours, and summarized with frequency weights totaling 10,264 reports. Frequency weights reproduce the independent-observation likelihood; they are not survey design weights. The standalone script loads the package records and constructs the frequency table.'),
    ordinal_families=list(name='pneumo · VGAM',topic='pneumo',text='Eight exposure-duration groups representing 371 workers. exposure.time is years; normal, mild and severe are grouped category counts in this order. let=log(exposure.time). Observed/fitted panels compare group proportions, not individual binary indicators. All model comparisons use exactly these counts.'),
    partial_po=list(name='Simulated grouped ordinal outcomes',topic=NULL,text='34 groups: 17 ages from 20 to 70 crossed with two simulated factor levels F/M. Each group contains 80 multinomial observations (2,720 total) in ordered categories none, mild, moderate and severe. age_std=(age−45)/25. Age has a shared linear cumulative-logit effect; factor effects vary by threshold. The sex coding and effects are illustrative, not empirical claims.'),
    smooth_ordinal=list(name='Simulated nonlinear ordinal outcomes',topic=NULL,text='34 groups of 80 observations, with age 20–70 and factor F/M. Counts are ordered none, mild, moderate, severe. The generating cumulative-logit age effect is −0.8 sin(2 age_std), shared across thresholds. The generating factor effect is also shared. This dataset is distinct from the linear partial-odds simulation.'),
    factor_predictors=list(name='warpbreaks · datasets',topic=NULL,text='54 weaving observations. breaks is the count response, wool has levels A/B and tension has levels L/M/H. Changing the reference wool category changes contrast coding while retaining the same count-response model.'),
    flation_fit=list(name='Simulated generally-flated Poisson regression',topic=NULL,text='800 independent counts. x is uniform on [−1,1], parent lambda=exp(0.5+0.7x), and pzero=exp(−lambda exp(−delta)) at the selected delta. Positive counts are sampled from the zero-truncated parent. Only y and x enter fitting; numerical optimization bounds are stated in the script.'),
    copula=list(name='Simulated Frank copula',topic=NULL,text='600 independent pairs with uniform margins and Frank dependence parameter 4. Variables u and v are already probabilities in (0,1); no empirical marginal transformation is performed.'),
    survival=list(name='Simulated right-censored lognormal event times',topic=NULL,text='500 individuals with x uniform on [−1,1]. log(event_time)=0.3+0.6x+N(0,0.5²). observed_time is the smaller of event time and exp(0.8); event indicates an observed event, and log_time is the fitted response. The unavailable-in-practice event_time column is excluded from fitting.'),
    rr_fit=,cqo=,cao=list(name='hspider · VGAM',topic='hspider',text='One row per sampled site. The four response columns Pardlugu, Pardmont, Pardnigr and Pardpull are spider species counts. WaterCon, BareSand, FallTwig, CoveMoss, CoveHerb and ReflLux describe habitat; the script standardizes these six columns to mean zero and SD one. Consult the dataset documentation for original measurements. Species are treated as conditionally independent Poisson responses.'),
    rcim=list(name='auuc · VGAM',topic='auuc',text='Auckland University undergraduate enrolments in 1990, supplied as a labelled contingency table. Each cell is a nonnegative count. CSV downloads use row category, column category and frequency; the R script retains original matrix labels.'),
    continuous=list(name='trees · datasets',topic=NULL,text='31 black cherry trees. Girth is trunk diameter in inches (despite its variable name), Height is feet and Volume is cubic feet. This model uses Volume and log(Girth); Height remains available in the preview but is not a predictor.'),
    location_scale=,quantiles=,expectiles=list(name='cars · datasets',topic=NULL,text='50 observations of speed in mph and stopping distance (dist) in feet. The historical measurements illustrate model behavior. Speed is a predictor; dist is the response. A descriptive association does not establish a modern braking-performance relationship.'),
    bivariate=,nominal=list(name='iris · datasets',topic=NULL,text='150 flowers with sepal and petal length/width in centimetres and a three-level Species factor. The bivariate application uses only the 50 setosa flowers and the two sepal measurements. The multinomial application uses all species and sepal length alone.'),
    extremes=list(name='oxtemp · VGAM',topic='oxtemp',text='Oxford temperature data. The response maxtemp is an annual maximum temperature in degrees Celsius. The intercept-only analysis assumes comparable annual blocks and a stationary distribution; inspect the original dataset documentation for recording details.'),
    validation=list(name='warpbreaks · datasets',topic=NULL,text='54 weaving observations. breaks is a count of yarn breaks, wool has levels A/B, and tension has levels L/M/H. Six rows per wool–tension group are selected for training; three per group are held out. Group membership is retained in both sets.'),
    penalized=list(name='Simulated Poisson regression',topic=NULL,text='500 independent rows: x is uniform on [−1,1], y is a Poisson count with mean exp(0.5 + sin(3x)). Rows 1–350 train the model; rows 351–500 evaluate predictions. The generating curve is visible because this is a teaching simulation.'),
    censored=list(name='Simulated left-censored normal response',topic=NULL,text='300 independent rows. x is uniform on [−1,1]; latent is 0.5 + x plus N(0,0.7²) error; y is max(0,latent). Only y and x enter the Tobit fit. The latent column is retained to explain the observation mechanism.'),
    capture=list(name='Simulated positive encounter counts',topic=NULL,text='Generate independent Poisson encounters for 1,000 individuals at the selected common rate. The observed data contain encounters only for individuals with at least one encounter; unseen zeros are absent. The full generating population is known only in the simulation.'),
    vfl_fit=list(name='Simulated VFL regression',topic=NULL,text='600 independent NB observations. x is uniform on [−1,1]; x_dispersion duplicates x but uses a different constraint direction. mu=exp(1+0.6x), delta=exp(0.4−0.5x), NB size=mu/delta. The response y has variance mu(1+delta).'),
    gaitd_fit=list(name='Simulated GAITD Poisson sample',topic=NULL,text='2,000 independent counts from a modified Poisson parent with rate 3. Zero is truncated; 1 receives altered mass 0.1; 5 receives added mass 0.05; 6 loses mass 0.005. The model estimates its parameters from y, with these special-value sets fixed.'),
    list(name='Analysis data',topic=NULL,text='See the standalone script for the sampling unit and variable definitions.'))
  shiny::tags$details(class='resource-card',shiny::tags$summary(paste('Data dictionary and provenance:',metadata$name)),shiny::p(metadata$text),
    if(!is.null(metadata$topic))shiny::a('Dataset documentation ↗',href=paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',metadata$topic,'.html'),target='_blank',rel='noopener')
    else if(grepl('datasets',metadata$name,fixed=TRUE))shiny::p('Distributed with R. Use help("',sub(' · datasets','',metadata$name,fixed=TRUE),'", package="datasets") for source and recording details.'))
}

chapter_tasks_ui <- function(x) {
  if(x$id=='validation')return(shiny::tagList(
    shiny::h3('Choose a predictive distribution for loom breaks'),
    shiny::p('Run the analysis and compare the mean log scores for the 18 held-out looms. Which model assigned more probability to the observed counts on average? Explain how two models with similar fitted means can give different answers.'),
    shiny::p('Download the script and change the seed. Keep the same training rows for both models within each split. Record the difference in scores across ten splits and report how often the ranking changes.'),
    shiny::tags$details(shiny::tags$summary('Interpret the comparison'),
      shiny::p('Subtract the Poisson score from the negative binomial score. A positive difference favours the negative binomial model. Its additional dispersion can give more probability to unusually large or small counts. Check whether a few observations account for most of the gain.'),
      shiny::p('Each split reuses observations from the same 54 looms. The variation across splits describes sensitivity to the split. It does not give ten independent replications.'))))
  if(x$id=='links')return(shiny::tagList(
    shiny::h3('Recover both negative binomial parameters'),
    shiny::p('Fit an intercept-only negative binomial model to the machinists accident counts. Weight each count by its observed frequency. Inspect the predictor names, undo each link and compare the two results with fitted().'),
    shiny::tags$details(shiny::tags$summary('Worked R solution'),
      r_example_block(r"(library(VGAM)
data(machinists, package = "VGAM")
fit <- vglm(accidents ~ 1, negbinomial(),
            weights = ofreq, data = machinists)
eta <- predict(fit, type = "link")
colnames(eta)
# Compare the two recovered parameters with the single fitted mean below.
exp(eta[1, ])
fitted(fit)[1, ])"),
      shiny::p('Both default links are logarithms. The fitted mean is about 0.483 accidents per machinist and size is about 0.474. The fitted response gives the mean alone. The second predictor still matters because size controls the spread.'))))

  tasks<-switch(if(is.null(x$experiment))'' else x$experiment,
    ordinal_families=c('Compare cumulative() and propodds() with reverse=FALSE. Verify equal fitted probabilities, then explain why their defaults need care.','Compare cratio() and sratio(). Explain how coefficient signs can reverse while category probabilities remain equal.'),
    partial_po=c('Compare proportional, partial and nonparallel models. Identify the coefficient count and shared age constraint in each.','Switch factor profiles, inspect cumulative ordering, and explain why valid predictions on this grid do not justify extrapolation.'),
    smooth_ordinal=c('Compare the linear model with 3- and 5-df shared smooths. Describe category-probability shapes and why training fit alone cannot choose flexibility.','Inspect the partial smooth model constraints. Distinguish a shared smooth from threshold-specific factor effects.'),
    factor_predictors=c('Change the wool reference from A to B. Interpret the reversed coefficient and verify unchanged fitted means.','Explain why log1p() of a skewed predictor is a functional-form decision rather than a correction for zero inflation in the response.'),
    rr_fit=c('Fit ranks 1 and 2 on the same responses. Compare likelihoods and explain the additional freedom.','Reverse the first latent-axis sign in a plotted copy. Explain why response predictions need not change.'),
    rcim=c('Fit rank zero. Reconstruct expected cells as row total × column total / grand total.','Fit rank one. Identify cells with substantial residuals and explain why a better training fit does not settle rank selection.'),
    cqo=c('Compare two and four optimization starts, keeping all other controls fixed.','Inspect each response curve. Distinguish a fitted interior optimum from a peak beyond the observed gradient.'),
    cao=c('Compare the four-species CAO and CQO analyses on the same data. Describe differences in their allowed curve shapes.','Explain why a fitted environmental axis is an association rather than a causal exposure.'),
    penalized=c('Run all three smoothers. Record each held-out mean log score and describe the fitted curve.','Explain why test observations must remain excluded from smoothing selection. Repeat locally with a different seed and assess ranking stability.'),
    quantiles=c('Fit tau=0.25, 0.5 and 0.75. Compare the lines inside the observed speed range.','Inspect convergence warnings before interpretation. Explain why likelihood-based standard errors need additional assumptions.'),
    expectiles=c('Compare weights 0.1, 1 and 10. Explain the role of residual magnitude.','Explain why an asymmetric-loss weight cannot be relabelled as a percentile probability.'),
    capture=c('Compare encounter rates 0.5 and 3. Which produces the larger unseen group?','Propose how unequal catchability could change the population estimate and why a single plug-in estimate is insufficient.'),
    vfl_fit=c('Recover fitted log delta by subtracting log size from log mean. Identify which constraint direction changes the mean.','Compare the generating slopes with estimated slopes and discuss sampling variation.'),
    gaitd_fit=c('Explain how alteration, inflation, deflation and truncation each enter this particular fitted model.','Change a special-value set in a local copy. Check feasibility and discuss whether changing the model changed the scientific question.'),
    c('Reproduce the chapter example and interpret a fitted quantity on its original scale.','State one assumption that the displayed fit does not verify, and propose a relevant diagnostic.'))
  shiny::tagList(shiny::h2('Practice with the analysis'),shiny::tags$ol(lapply(tasks,shiny::tags$li)),
    shiny::tags$details(shiny::tags$summary('What a complete answer should include'),shiny::p('Give the model specification and relevant parameterization, report the fitted quantity with units or a probability interpretation, inspect warnings and diagnostics, and explain the limits of the conclusion. Include the script and sessionInfo() so someone else can reproduce your analysis.')))
}

chapter_help_url <- function(x) {
  package <- if(is.null(x$help_package))'VGAM' else x$help_package
  topic <- x$help
  if(package=='stats' && topic=='lm')return('https://stat.ethz.ch/R-manual/R-devel/library/stats/html/lm.html')
  if(package=='VGAMdata' && topic=='alaplace1')return('https://cran.r-project.org/web/packages/VGAMdata/refman/VGAMdata.html#topic+alaplace1')
  if(package=='VGAM'&&!is.null(model_catalogue)){
    hit<-vapply(strsplit(model_catalogue$Aliases,', ',fixed=TRUE),function(a)topic %in% a,logical(1))
    if(any(hit))topic<-model_catalogue$Topic[which(hit)[1]]
  }
  paste0('https://search.r-project.org/CRAN/refmans/',package,'/html/',utils::URLencode(topic,reserved=TRUE),'.html')
}
