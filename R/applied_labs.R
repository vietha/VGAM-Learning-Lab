# Only internal templates and validated choices enter the reproducible scripts.
slope_choices <- c('Separate coefficients'='free','Shared coefficient'='shared',
                   'First predictor only'='first','Second predictor only'='second')
slope_matrix <- function(key) {
  stopifnot(length(key)==1L,key %in% slope_choices)
  switch(key,free=diag(2),shared=matrix(1,2,1),first=matrix(c(1,0)),second=matrix(c(0,1)))
}
matrix_tex <- function(m) {
  m <- as.matrix(m)
  paste0('\\begin{pmatrix}',paste(apply(m,1,function(x)paste(format(round(x,4),trim=TRUE),collapse=' & ')),collapse='\\\\'),'\\end{pmatrix}')
}
lab_table <- function(d, digits=4) {
  d <- as.data.frame(d,check.names=FALSE)
  div(class='table-wrap',tabindex=0,tags$table(class='learning-table',
    tags$thead(tags$tr(lapply(names(d),function(k)tags$th(scope='col',k)))),
    tags$tbody(lapply(seq_len(nrow(d)),function(i)tags$tr(lapply(d,function(col)
      tags$td(if(is.numeric(col))format(signif(col[i],digits),trim=TRUE) else as.character(col[i]))))))))
}
lab_lines <- function(...) paste(c(...),collapse='\n')
nb_script <- function(key) {
  slope_matrix(key)
  lab_lines('library(VGAM)',
    '# One sample for every candidate model. The generating size is constant.',
    'set.seed(81)','d <- data.frame(x = runif(600))',
    'd$y <- rnbinom(600, mu = exp(1 + d$x), size = 2)',
    switch(key,
      first=c('# The default zero = "size" fixes the second slope at zero.',
              'fit <- vglm(y ~ x, negbinomial(), data = d)'),
      second=c('# Fix the first slope. Only log size can change with x.',
               'fit <- vglm(y ~ x, negbinomial(zero = 1), data = d)'),
      free=c('# Estimate separate effects on log mean and log size.',
             'fit <- vglm(y ~ x, negbinomial(zero = NULL), data = d)'),
      shared=c('# Keep two intercepts and use the same slope in both equations.',
               'H <- list("(Intercept)" = diag(2), x = matrix(c(1, 1), ncol = 1))',
               'fit <- vglm(y ~ x, negbinomial(zero = NULL), data = d, constraints = H)')),
    '# Read the two rows of H in the order of the coefficient columns.',
    'print(constraints(fit)$x)','print(coef(fit, matrix = TRUE))',
    'print(cbind(estimate = coef(fit), SE = sqrt(diag(vcov(fit)))))',
    '# Each observation contributes two consecutive rows to the expanded design.',
    'X <- model.matrix(fit, type = "lm")',
    'D <- model.matrix(fit, type = "vlm")',
    'print(dim(X))','print(dim(D))',
    '# Build the expanded rows from the two intercepts and the actual slope constraint.',
    'H_x <- constraints(fit)$x',
    'expanded <- do.call(rbind, lapply(X[, "x"], function(x) cbind(diag(2), x * H_x)))',
    'stopifnot(max(abs(D - expanded)) < 1e-7)',
    '# Multiply first, then pair the log mean and log size for each observation.',
    'eta <- matrix(D %*% coef(fit), ncol = 2, byrow = TRUE)',
    'stopifnot(max(abs(eta - predict(fit, type = "link"))) < 1e-7)',
    'print(head(cbind(d, mean = exp(eta[,1]), size = exp(eta[,2]))))',
    '# Order by x before joining the fitted values.',
    'idx <- order(d$x)',
    'parameters <- exp(eta[idx, , drop = FALSE])',
    'print(head(parameters))')
}
xij_script <- r"---(library(VGAM)
# Adapted from example 5 in ?vglm. Each eye uses its own measurement.
set.seed(17)
d <- data.frame(left = runif(1000), right = runif(1000), term = runif(1000))
d$y1 <- rbinom(1000, 1, plogis(-1 + 2*d$left))
d$y2 <- rbinom(1000, 1, plogis(-1 + 2*d$right))
# term names the slope block. xij replaces its values for the three predictors.
# The third predictor models log odds ratio and has no slope.
fit <- vglm(cbind(y1, y2) ~ term, binom2.or(exchangeable = TRUE, zero = 3),
  xij = list(term ~ left + right + fill1(left)),
  form2 = ~ term + left + right + fill1(left), data = d)
print(coef(fit, matrix = TRUE))
print(constraints(fit)$term)
print(d[1, ])
print(model.matrix(fit)[1:3, ]))---"

diagnostic_cases <- c('Extra variation'='dispersion','Correlated predictors'='correlation',
  'Separation'='separation','Overfitting'='overfit','Limited information'='weak',
  'Influential observation'='influence')
diagnostic_notes <- c(
  dispersion='Check the Pearson ratio against 1. If the fitted mean is adequate but counts vary more than expected, investigate heterogeneity or a negative binomial model before using Poisson standard errors.',
  correlation='Look at the standard errors for both slopes. When x and z almost coincide, the data tell us little about changing one while holding the other fixed. Seek independent variation.',
  separation='A threshold can perfectly separate successes from failures. A large finite output at the iteration limit is not a finite maximum likelihood estimate. Inspect overlap and consider bias reduction.',
  overfit='The flexible polynomial can follow training noise. Compare error on new observations before choosing flexibility. Keep a separate final test sample after tuning.',
  weak='When x barely varies, the slope is poorly determined even with the same sample size. Compare its standard error and seek a wider range of x before extrapolating.',
  influence='Compare the slope with and without the last observation. Check its provenance and report sensitivity before deciding whether exclusion is justified.')
diagnostic_script <- function(problem,level) {
  stopifnot(length(problem)==1L,problem %in% diagnostic_cases,length(level)==1L,level %in% c('baseline','stress'))
  stress <- level=='stress'
  lab_lines('# Controlled simulation. Change one feature while keeping the random draws fixed.',
    'set.seed(424)','x <- seq(-1, 1, length.out = 80)',
    switch(problem,
    dispersion=c('mu <- exp(1 + x)',if(stress)'y <- rnbinom(80, mu = mu, size = 0.6)' else 'y <- rpois(80, mu)',
      'fit <- glm(y ~ x, poisson())','check <- c(Pearson_ratio = sum(residuals(fit, type="pearson")^2)/df.residual(fit))'),
    correlation=c(if(stress)'z <- x + rnorm(80, sd = 0.01)' else 'z <- x + rnorm(80)',
      'y <- 2 + x + z + rnorm(80)','fit <- lm(y ~ x + z)','check <- c(correlation = cor(x, z))'),
    separation=c(if(stress)'y <- as.integer(x > 0)' else 'y <- rbinom(80, 1, plogis(3*x))',
      'fit <- glm(y ~ x, binomial())','check <- c(iterations = fit$iter, overlap = max(x[y==0]) - min(x[y==1]))'),
    overfit=c('y <- 1 + x + rnorm(80)','test <- 1 + x + rnorm(80)',
      if(stress)'fit <- lm(y ~ poly(x, 25))' else 'fit <- lm(y ~ x)',
      'check <- c(training_MSE = mean(resid(fit)^2), test_MSE = mean((test - fitted(fit))^2))'),
    weak=c(if(stress)'x <- x/100','y <- 1 + x + rnorm(80)','fit <- lm(y ~ x)','check <- c(range_of_x = diff(range(x)))'),
    influence=c('y <- 1 + x + rnorm(80)',if(stress)c('x[80] <- 5','y[80] <- -10'),
      'fit <- lm(y ~ x)','check <- c(last_Cook_D = unname(cooks.distance(fit)[80]),',
      '  slope_without_last = unname(coef(lm(y ~ x, subset = 1:79))[2]))')),
    '# Read the diagnostic before interpreting the estimate.',
    'print(check)','print(head(coef(summary(fit))[, 1:2, drop = FALSE], 4))')
}
builder_data <- c('Yarn breaks · warpbreaks'='yarn','Recorded plant presence · hunua'='plant',
                  'Simulated counts · excess zeros'='counts')
builder_choices <- function(dataset) {
  stopifnot(length(dataset)==1L,dataset %in% builder_data)
  switch(dataset,
    yarn=list(response='breaks',term=c('Wool'='wool','Tension'='tension','Both'='both'),
              family=c('Poisson'='pois','Negative binomial'='nb'),link=c('Log'='log')),
    plant=list(response=c('agaaus','beitaw'),term=c('Altitude'='linear','Smooth altitude'='smooth'),
               family=c('Binomial'='bin'),link=c('Logit'='logit','Probit'='probit')),
    counts=list(response='y',term=c('Intercept only'='constant','Linear x'='linear'),
                family=c('Poisson'='pois','Negative binomial'='nb','Zero-inflated Poisson'='zip',
                         'Hurdle Poisson'='hurdle','Positive observations only'='positive'),link=c('Log mean or rate'='log')))
}
builder_script <- function(dataset,response,term,family,link,restriction='first') {
  spec <- builder_choices(dataset)
  for(k in names(spec)) {
    value <- get(k)
    stopifnot(is.character(value),length(value)==1L,value %in% spec[[k]])
  }
  stopifnot(length(restriction)==1L,restriction %in% c('first','free'))
  rhs <- switch(term,constant='1',linear=if(dataset=='plant')'altitude' else 'x',
    smooth='s(altitude, df = 3)',both='wool + tension',wool='wool',tension='tension')
  fam <- switch(family,pois='poissonff()',nb=if(restriction=='free')'negbinomial(zero = NULL)' else 'negbinomial()',
    bin=if(link=='logit')'binomialff(link = "logitlink")' else 'binomialff(link = "probitlink")',
    zip='zipoisson()',hurdle='zapoisson()',positive='pospoisson()')
  lab_lines('library(VGAM)',switch(dataset,
    plant=c('data("hunua", package = "VGAM")','d <- hunua'),
    yarn='d <- datasets::warpbreaks',
    counts=c('# Simulate structural zeros and ordinary Poisson counts.',
      'set.seed(42)','d <- data.frame(x = runif(800, -1, 1))',
      'd$y <- rzipois(800, lambda = exp(0.8 + d$x), pstr0 = plogis(-1 - d$x))',
      if(family=='positive')c('# Change the target to counts conditional on observation above zero.',
      'd <- subset(d, y > 0)'))),
    '# The response is on the left. The family maps parameters to predictors.',
    sprintf('fit <- %s(%s ~ %s, %s, data = d)',if(term=='smooth')'vgam' else 'vglm',response,rhs,fam),
    'print(coef(fit, matrix = TRUE))','print(constraints(fit))',
    '# Compare link columns with the response summary returned by the family.',
    'print(head(cbind(predict(fit, type = "link"), response = predict(fit, type = "response"))))')
}

count_comparison_script <- r"---(library(VGAM)
# Same training and evaluation rows for all four unconditional models.
set.seed(42)
d <- data.frame(x = runif(800, -1, 1))
d$y <- rzipois(800, lambda = exp(0.8 + d$x), pstr0 = plogis(-1 - d$x))
train <- d[1:600, ]
test <- d[601:800, ]
models <- list(Poisson = vglm(y ~ x, poissonff(), data = train),
  NB = vglm(y ~ x, negbinomial(), data = train),
  ZIP = vglm(y ~ x, zipoisson(), data = train),
  Hurdle = vglm(y ~ x, zapoisson(), data = train))
# The hurdle probability covers all zeros. ZIP can also generate Poisson zeros.
evaluate <- function(name) {
  fit <- models[[name]]
  eta <- as.matrix(predict(fit, newdata = test, type = "link"))
  mass <- switch(name,
    Poisson = function(y) dpois(y, exp(eta[,1])),
    NB = function(y) dnbinom(y, mu = exp(eta[,1]), size = exp(eta[,2])),
    ZIP = function(y) dzipois(y, lambda = exp(eta[,2]), pstr0 = plogis(eta[,1])),
    Hurdle = function(y) dzapois(y, lambda = exp(eta[,2]), pobs0 = plogis(eta[,1])))
  expected <- vapply(0:7, function(k) sum(mass(rep(k, nrow(test)))), numeric(1))
  mu <- drop(predict(fit, newdata = test, type = "response"))
  list(metrics = data.frame(Model = name, AIC = AIC(fit),
    Mean_log_score = mean(log(mass(test$y))), Mean_error = mean(test$y - mu)),
    frequency = c(expected, nrow(test) - sum(expected)))
}
scores <- lapply(names(models), evaluate)
comparison <- do.call(rbind, lapply(scores, "[[", "metrics"))
frequency <- cbind(Observed = tabulate(pmin(test$y, 8) + 1, nbins = 9),
  do.call(cbind, lapply(scores, "[[", "frequency")))
colnames(frequency) <- c("Observed", names(models))
rownames(frequency) <- c(0:7, "8+")
print(comparison)
print(round(frequency, 2))
# Inspect the assumptions behind similar scores before drawing conclusions.
print(lapply(models, function(m) cbind(Estimate = coef(m), SE = sqrt(diag(vcov(m)))))))---"

# Text comes exclusively from the templates above. Never accept code from a browser.
run_applied <- function(code) {
  env <- new.env(parent=environment(run_applied))
  warnings <- character()
  failure <- NULL
  transcript <- withr::with_preserve_seed(capture.output(tryCatch(withCallingHandlers(
    eval(parse(text=code),env), warning=function(w) {
      warnings <<- unique(c(warnings,conditionMessage(w)))
      invokeRestart('muffleWarning')
    }),error=function(e) failure <<- conditionMessage(e))))
  list(data=env,code=code,warnings=warnings,error=failure,transcript=paste(transcript,collapse='\n'))
}
lab_titles <- c(constraints='Fit your chosen constraint',design='Reconstruct a fitted observation',
  inference='When estimates become unreliable',zip='Which model predicts the counts?',
  software='Build a model in R')
applied_ui <- function(id) {
  if(!id %in% names(lab_titles))return(NULL)
  div(class='lab-card applied-lab',h2(lab_titles[[id]]),
    switch(id,
      constraints=p('The graph above uses your chosen coefficients. Now estimate the free slopes from the same 600 simulated counts as the chapter script. The true size is 2. Which slopes, if any, must be exactly zero? Choose a restriction based on how x could affect the process. Check the standard errors and compare predictions on new data before adding a size slope.'),
      design=tagList(radioButtons('design_task','Fitted example',c('Negative binomial'='nb','Paired measurements with xij'='xij'),inline=TRUE),
        conditionalPanel("input.design_task == 'nb'",p('The model uses the slope structure above. Find the two rows for the selected observation and multiply them by the free coefficients.')),
        conditionalPanel("input.design_task == 'xij'",p('Two eyes share a slope but use different measurements. The third predictor describes their association. Compare the first two entries of the final design column with left and right. The term variable names the block and its placeholder values are replaced by xij. Adapted from example 5 in ?vglm.'))),
      inference=tagList(p('Run the baseline, then introduce a problem. Compare the diagnostic and the precision of the slopes. All samples here are simulated.'),
        selectInput('problem_kind','Investigation',diagnostic_cases),
        radioButtons('problem_level','Sample',c('Baseline'='baseline','Introduce problem'='stress'),inline=TRUE)),
      zip=p('All models see the same 600 training counts and 200 held-out counts. Predict which models will miss the zero frequency. Lower training AIC and higher test log score are preferred. A small mean error can hide a poor distributional fit.'),
      software=tagList(p('Choose a response and a model. Read the generated call before fitting. Use the first six predictions to explain how the link columns become a response.'),
        selectInput('build_data','Dataset',builder_data),uiOutput('build_fields'),
        conditionalPanel("input.build_family == 'nb' && input.build_term != 'constant'",
          radioButtons('build_nb','Size equation',c('Intercept only'='first','Same covariates as mean'='free'))),
        uiOutput('builder_note'))),
    tags$details(tags$summary('R script for these settings'),r_example_block(textOutput('applied_code',inline=TRUE))),
    div(class='download-row',actionButton('applied_run','Run analysis',class='btn-primary'),
      downloadButton('applied_download','Download selected script')),
    uiOutput('applied_status'),uiOutput('applied_results'))
}
applied_server <- function(input,output,session,chapter_key) {
  last_structure <- reactiveVal('free')
  observeEvent(input$core_constraint,{
    if(chapter_key()=='constraints' && input$core_constraint %in% slope_choices)last_structure(input$core_constraint)
  })
  observeEvent(input$core_design,{
    if(chapter_key()=='design' && input$core_design %in% slope_choices)last_structure(input$core_design)
  })
  observeEvent(chapter_key(),{
    if(chapter_key() %in% c('design','constraints')){
      field <- if(chapter_key()=='design')'core_design' else 'core_constraint'
      updateSelectInput(session,field,selected=last_structure())
    }
  })
  output$build_fields <- renderUI({
    spec <- builder_choices(req(input$build_data))
    div(class='lab-controls',selectInput('build_response','Response',spec$response),
      selectInput('build_term','Predictors',spec$term),selectInput('build_family','Family',spec$family),
      selectInput('build_link','Link for mean, probability or rate',spec$link))
  })
  output$builder_note <- renderUI({
    p(switch(req(input$build_family),
      pois='Variance equals the conditional mean. Check the residual spread.',
      nb='Size controls extra variation. Allowing it to vary costs additional coefficients.',
      bin='The fitted response is the probability of recorded presence. Compare links at the altitude limits.',
      zip='The first logit describes structural zeros. The second predictor is the log Poisson rate.',
      hurdle='The first logit describes all zeros. Positive observations follow a zero-truncated Poisson law.',
      positive='Only positive counts enter this fit. Predictions condition on being observed. Do not compare its AIC with fits to the full sample.'))
  })
  script <- reactive({
    id <- chapter_key()
    req(id %in% names(lab_titles))
    switch(id,
      constraints=nb_script(req(input$core_constraint)),
      design=if(req(input$design_task)=='xij')xij_script else nb_script(req(input$core_design)),
      inference=diagnostic_script(req(input$problem_kind),req(input$problem_level)),
      zip=count_comparison_script,
      software={
        spec <- builder_choices(req(input$build_data))
        args <- list(response=input$build_response,term=input$build_term,family=input$build_family,link=input$build_link)
        for(k in names(spec))req(length(args[[k]])==1,args[[k]] %in% spec[[k]])
        do.call(builder_script,c(list(dataset=input$build_data),args,list(restriction=if(args$family=='nb' && args$term!='constant')req(input$build_nb) else 'first')))
      })
  })
  output$applied_code <- renderText(script())
  output$applied_download <- downloadHandler(function()paste0('vgam-',chapter_key(),'-selected.R'),function(f)writeLines(script(),f))
  result <- reactiveVal(NULL)
  observeEvent(chapter_key(),result(NULL),priority=10)
  observeEvent(input$applied_run,{
    code <- script()
    result(withProgress(message='Fitting selected model',run_applied(code)))
  },ignoreInit=FALSE)
  output$applied_status <- renderUI({
    r <- result()
    if(is.null(r))return(p(role='status','Run the analysis to see estimates.'))
    if(!identical(r$code,script()))return(p(role='status','Settings changed. Run the new specification to update estimates.'))
    if(!is.null(r$error))return(p(role='alert',r$error))
    if(length(r$warnings))div(role='alert',class='callout',p('Inspect these warnings before using any estimates. Failed convergence or a singular fit makes inference unreliable.'),p(paste(r$warnings,collapse=' ')))
  })
  active <- reactive({
    r <- req(result())
    req(is.null(r$error),identical(r$code,script()))
    r
  })
  output$applied_results <- renderUI({
    r <- active()
    e <- r$data
    id <- chapter_key()
    if(id=='inference')return(tagList(p(diagnostic_notes[[input$problem_kind]]),p('Points are observations. The line joins fitted values in x order.'),
      plotOutput('diagnostic_plot',height='260px'),tags$pre(r$transcript)))
    if(any(grepl('did not converge|failed to converge|convergence not obtained',r$warnings,ignore.case=TRUE)))return(NULL)
    if(id=='zip')return(tagList(lab_table(e$comparison),
      selectInput('comparison_family','Compare with observed frequencies',names(e$models),selected='ZIP'),
      plotOutput('frequency_plot',height='280px'),lab_table(data.frame(Count=rownames(e$frequency),e$frequency)),
      p('Mean error is observed minus predicted count. Compare zero and upper-tail frequencies separately. Similar predictions cannot identify the mechanism that produced a zero.'),
      tags$details(tags$summary('Parameter estimates and standard errors'),lapply(names(e$models),function(name){m <- e$models[[name]];tagList(h4(name),lab_table(data.frame(Parameter=names(coef(m)),Estimate=coef(m),SE=sqrt(diag(vcov(m))))))}))))
    if(id=='software')return(tagList(p('Read the coefficient matrix first, then the restriction for each term and finally the first six predictions.'),tags$pre(r$transcript)))
    if(identical(r$code,xij_script))return(tagList(
      lab_table(data.frame(Predictor=c('Left logit','Right logit','Log odds ratio'),
        Value=model.matrix(e$fit)[1:3,3],Slope=coef(e$fit,matrix=TRUE)['term',])),
      p('The first two rows use different measurements with the same fitted slope. The association row has no slope.'),
      tags$details(tags$summary('Inspect the fitted object'),tags$pre(r$transcript))))
    B <- coef(e$fit,matrix=TRUE)
    tagList(
      p(sprintf('The ordinary design has %d rows and %d columns. The expanded design has %d rows and %d columns, one for each free coefficient.',nrow(e$X),ncol(e$X),nrow(e$D),ncol(e$D))),
      if(id=='constraints')tagList(
        h3('What did VGAM estimate?'),
        math_block(sprintf(r"(H_x=%s,\quad \log\mu=%.3f%+.3f x,\quad \log k=%.3f%+.3f x)",matrix_tex(constraints(e$fit)$x),B[1,1],B[2,1],B[1,2],B[2,2])),
        p('Read the rows of H in predictor order. A zero row fixes a slope. Two identical rows share a slope. A small estimated slope can still be free.'),
        plotOutput('nb_parameters',height='330px'),
        p('The dashed lines show the generating mean and size. For the same mean, a smaller size k gives more variability.')),
      tags$details(tags$summary('Read constraints(fit)$x and coef(fit, matrix = TRUE)'),
        tags$pre(paste(capture.output(print(constraints(e$fit)$x),print(B)),collapse='\n'))),
      lab_table(data.frame(Parameter=names(coef(e$fit)),Estimate=coef(e$fit),SE=sqrt(diag(vcov(e$fit))))),
      sliderInput('design_obs','Observation',1,600,1,step=1),uiOutput('design_selected'),
      if(id=='constraints')plotOutput('nb_fitted_mass',height='250px'))
  })
  observation <- reactive({
    r <- active()
    req(chapter_key() %in% c('constraints','design'),!identical(r$code,xij_script))
    i <- req(input$design_obs)
    req(i %in% 1:600)
    e <- r$data
    list(i=i,x=e$d$x[i],y=e$d$y[i],H=constraints(e$fit)$x,D=e$D[2*i-c(1,0),,drop=FALSE],
         gamma=coef(e$fit),eta=e$eta[i,],pars=exp(e$eta[i,]))
  })
  output$design_selected <- renderUI({
    a <- observation()
    tagList(p(sprintf('Observation %d has x = %.4f and y = %d. The ordinary row is (1, %.4f).',a$i,a$x,a$y,a$x)),
      div(class='selected-rows',strong(sprintf('Expanded rows %d and %d',2*a$i-1,2*a$i)),
        p('Highlighted entries multiply the corresponding free coefficients. A zero contributes nothing to that row.'),
        div(class='table-wrap',tags$table(class='learning-table',
          tags$thead(tags$tr(tags$th('Predictor'),lapply(names(a$gamma),tags$th))),
          tags$tbody(lapply(1:2,function(j)tags$tr(tags$th(c('log mean','log size')[j]),
            lapply(a$D[j,],function(v)tags$td(if(v==0)'0' else tags$mark(format(round(v,4))))))))))),
      math_block(paste0('H_x=',matrix_tex(a$H),',\\quad D_i=[I_2\\mid x_i H_x]')),
      math_block(paste0(matrix_tex(a$D),matrix_tex(a$gamma),'\\approx',matrix_tex(a$eta))),
      p(sprintf('Both rows match predict(fit, type = "link") before rounding. Exponentiating gives mean %.3f and size %.3f.',a$pars[1],a$pars[2])))
  })
  output$nb_parameters <- renderPlot({
    e <- active()$data
    req(chapter_key()=='constraints')
    x <- e$d$x[e$idx]
    par(mfrow=c(2,1),mar=c(3,4,1,1),mgp=c(1.8,.55,0))
    for(j in 1:2){
      truth <- if(j==1)exp(1+x) else rep(2,length(x))
      matplot(x,cbind(e$parameters[,j],truth),type='l',lty=1:2,lwd=2,
        col=c('#00796d','#994015'),xlab='x',ylab=c('Mean','Size k')[j])
      abline(v=observation()$x,lty=3)
    }
  })
  output$nb_fitted_mass <- renderPlot({
    req(chapter_key()=='constraints')
    a <- observation()
    y <- 0:min(100,max(10,qnbinom(.995,mu=a$pars[1],size=a$pars[2])))
    plot(y,dnbinom(y,mu=a$pars[1],size=a$pars[2]),type='h',lwd=3,col='#17634b',xlab='Possible count',ylab='Fitted probability')
    abline(v=a$pars[1],lty=2)
  })
  output$frequency_plot <- renderPlot({
    req(chapter_key()=='zip')
    f <- active()$data$frequency
    k <- req(input$comparison_family)
    req(k %in% colnames(f)[-1])
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0))
    bars <- barplot(f[,1],col='#a7c6bd',border=NA,ylim=c(0,max(f)*1.1),
                    xlab='Count',ylab='Held-out frequency')
    lines(drop(bars),f[,k],type='b',pch=16,col='#624884',lwd=2)
    legend('topright',c('Observed',k),pch=c(15,16),col=c('#719789','#624884'),bty='n')
  })
  output$diagnostic_plot <- renderPlot({
    req(chapter_key()=='inference')
    e <- active()$data
    plot(e$x,e$y,pch=16,col='#526878',xlab='x',ylab='Observed and fitted response')
    lines(e$x,fitted(e$fit),lwd=2,col='#17634b')
  })
}

# Inspect one weighted least-squares step using the same seeded sample as the trace.
irls_step <- function(step) {
  stopifnot(length(step)==1L,step %in% 0:8)
  withr::with_preserve_seed({
    set.seed(42)
    x <- runif(120,-1,1)
    y <- rpois(120,exp(.3+.6*x))
    b <- unlist(poisson_irls_trace()[step+1,2:3],use.names=FALSE)
    eta <- b[1]+x*b[2]
    mu <- exp(eta)
    z <- eta+(y-mu)/mu
    list(rows=data.frame(x,y,eta,mu,weight=mu,z),beta=b,
         next_beta=lm.wfit(cbind(1,x),z,w=mu)$coefficients)
  })
}
foundation_server <- function(input,output,session) {
  for(direction in c('back','forward','reset'))local({
    action <- direction
    observeEvent(input[[paste0('irls_',action)]],{
      i <- req(input$irls_iteration)
      updateSliderInput(session,'irls_iteration',value=switch(action,back=max(0,i-1),forward=min(8,i+1),reset=0))
    },ignoreInit=FALSE)
  })
  output$irls_detail <- renderUI({
    i <- req(input$irls_iteration)
    a <- irls_step(i)
    tagList(h3('One weighted update'),
      p('The first four observations are shown. All 120 enter the fit. For Poisson counts with a log link, the current mean is the weight.'),
      math_block(r"(\mu=\exp(X\beta),\quad z=\eta+(y-\mu)/\mu,\quad W=\operatorname{diag}(\mu))"),
      lab_table(head(a$rows,4)),
      math_block(paste0('\\hat\\beta_{',i,'}=',matrix_tex(a$beta),'\\quad\\longrightarrow\\quad',matrix_tex(a$next_beta))),
      p('For several predictors the scalar weight becomes a block for each observation. A proposed update can be shortened if a full step gives invalid parameters or a worse objective. Check the score and the fitting messages before interpreting apparent stability.'))
  })
  output$constraint_math <- renderUI({
    H <- slope_matrix(req(input$core_constraint))
    g <- c(req(input$core_gamma1),if(ncol(H)==2)req(input$core_gamma2))
    b <- drop(H%*%g)
    p1 <- exp(b)
    tagList(math_block(paste0('\\beta_x=H_x\\gamma_x=',matrix_tex(H),matrix_tex(g),'=',matrix_tex(b))),
      p(sprintf('With both intercepts zero, at x = 1 the mean is exp(%.2f) = %.3f and size is exp(%.2f) = %.3f. The probability of zero is %.3f.',b[1],p1[1],b[2],p1[2],dnbinom(0,mu=p1[1],size=p1[2]))))
  })
  output$nb_equations <- renderUI({
    a <- req(input$nb_mean_slope)
    b <- req(input$nb_size_slope)
    math_block(sprintf(r"(\begin{aligned}\log\mu&=\log 4+(%.2f)x\\\log\kappa&=\log 2+(%.2f)x\end{aligned})",a,b))
  })
  output$linked_pmf <- renderPlot({
    x <- req(input$linked_x)
    v <- vglm_link_calculation(req(input$linked_model),x,req(input$link_a0),req(input$link_a1),req(input$link_b0),req(input$link_b1))
    y <- 0:min(120,max(12,ceiling(v$mean*2)))
    prob <- if(input$linked_model=='zip')dzipois(y,lambda=v$second,pstr0=v$first) else dnbinom(y,mu=v$first,size=v$second)
    par(mar=c(4,4,1,1))
    plot(y,prob,type='h',lwd=3,col='#17634b',xlab='Count (displayed range)',ylab='Probability')
    points(0,v$pzero,pch=19,col='#a45416')
  })
}

# A normal approximation for an estimable contrast under the Poisson GLM.
contrast_demo <- function(fit) {
  B <- coef(fit)
  V <- vcov(fit)
  choices <- intersect(c('tensionM','tensionH'),names(B))
  if(!length(choices))return(p('Add tension to compare high and medium tension within the same wool type.'))
  L <- as.numeric(names(B)=='tensionH')-as.numeric(names(B)=='tensionM')
  delta <- sum(B*L)
  se <- sqrt(drop(t(L)%*%V%*%L))
  ci <- exp(delta+c(-1,1)*qnorm(.975)*se)
  small <- glm(breaks~wool,poisson(),data=datasets::warpbreaks)
  tests <- c(Wald=drop(t(B[choices])%*%solve(V[choices,choices],B[choices])),
             LikelihoodRatio=deviance(small)-deviance(fit),
             Score=tail(anova(small,fit,test='Rao')$Rao,1))
  tagList(h3('High versus medium tension'),
    math_block(r"(\hat\delta=\hat\beta_H-\hat\beta_M,\qquad SE(\hat\delta)=\sqrt{L^\mathsf T V L})"),
    p(sprintf('The log contrast is %.3f (SE %.3f). At fixed wool type the estimated rate ratio is %.3f with a nominal 95%% interval of %.3f to %.3f.',delta,se,exp(delta),ci[1],ci[2])),
    p('Now test both tension coefficients jointly against zero. All three tests below use two degrees of freedom.'),
    lab_table(data.frame(Test=names(tests),Statistic=tests,Nominal_p=pchisq(tests,2,lower.tail=FALSE))),
    p('The Pearson ratio is far above 1. These Poisson intervals and tests may overstate precision. Revisit the variance assumption in the count-model chapters.'))
}
