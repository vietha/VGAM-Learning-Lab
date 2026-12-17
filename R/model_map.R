# Introduce the model map in Chapter 1 and compare fitted models in Chapter 14.
model_lessons <- c(glm='GLM',gam_foundations='GAM',vglm_framework='VGLM',smooth='VGAM')
model_names <- c(LM='Linear model',GLM='Generalized linear model',GAM='Generalized additive model',
                 VGLM='Vector generalized linear model',VGAM='Vector generalized additive model')
model_formula <- c(LM=r"(\mu=a+bx)",GLM=r"(g(\mu)=a+bx)",GAM=r"(g(\mu)=a+f(x))",
                   VGLM=r"(\eta_j=a_j+b_j x)",VGAM=r"(\eta_j=a_j+f_j(x))")
model_summary <- c(
  LM='One slope adds the same amount to the mean at each step.',
  GLM='Choose a response family and link. One slope gives equal changes on the link scale.',
  GAM='Estimate a smooth effect. Its slope can change along the predictor scale.',
  VGLM='Several equations describe one distribution. Each can have its own slope.',
  VGAM='Allow smooth effects in one or more equations. Their shapes can differ.')
model_script <- 'examples/five-models.R'

intro_examples <- c(
  LM='For every ten extra arrivals, average waiting time might rise by five minutes. A straight line describes that steady change.',
  GLM='Daily demand is a count. A Poisson model can describe how the expected count changes by a fixed percentage for each degree of warming.',
  GAM='Demand may rise on both cold and hot days. A smooth curve can show where demand is lowest and how quickly it rises on either side.',
  VGLM='Two groups can have the same average demand and different risks of exceeding capacity. In a negative binomial model, separate equations can describe the average and the variability.',
  VGAM='As temperatures rise, average demand might climb gradually while day-to-day variation rises sharply during heatwaves. Separate curves can describe both patterns.')

intro_map <- function() {
  question <- function(topic, prompt, explanation, example) {
    tags$section(class='cover-question',
      h3(topic), p(strong(prompt)), p(explanation),
      p(class='cover-example',strong('Example. '),example))
  }
  tagList(
    h2(id='regression-questions','Three fundamental questions in regression'),
    p('We call the outcome the ',strong('response variable'),'. An ',strong('explanatory variable'),' (or ',strong('predictor'),') is a quantity we use to explain or predict variation in the response.'),
    question('1. Distribution',
      'What probability distribution describes the response for given values of the predictors?',
      'A distribution tells us which outcomes are possible and how likely each is. The first step is to consider what we measure and how we record it.',
      'Daily demand for a service is a count. A Poisson distribution assigns probabilities to zero, one, two or more requests. A waiting time, measured in minutes, calls for a different distribution.'),
    question('2. Parameters',
      'Which parameters of the distribution depend on the predictors?',
      'A parameter describes a feature of a distribution. The Poisson model has one parameter, the mean. Its variance equals that mean. A negative binomial model adds a second parameter so the variance can exceed the mean.',
      'Demand might become more variable on hot days even if the average stays the same. We can let temperature enter a separate equation for that variability.'),
    question('3. Functional relationship',
      'Is the relationship linear or nonlinear on the chosen scale?',
      tagList('A ',strong('link function'),' puts a parameter on the scale used in the regression equation. On that scale, a straight line gives the same change for every one-unit increase in a predictor. A ',strong('smooth curve'),' lets the slope vary.'),
      'Demand may be lowest on mild days. A one-degree rise could be associated with lower demand on a cold day and higher demand on a hot day. A U-shaped curve can capture both effects.'))
}

# Use stable lesson IDs so links follow changes to the course order.
modelling_map <- function(registry) {
  glossary <- course_terms()
  first_use <- function(key) {
    strong(glossary[[key]]$full,' (',span(class='cover-acronym',key),')')
  }
  stage <- function(n, title, prompt, lessons, ...) {
    ids <- match(lessons,names(registry))
    stopifnot(!anyNA(ids))
    tags$details(class=paste('workflow-step',paste0('step-',n)),
      open=if(n==1)NA, id=paste0('workflow-',n),
      tags$summary(span(class='step-number',n),
        span(strong(title),span(class='step-prompt',prompt))),
      div(class='step-body',...,
        if(length(ids))div(class='step-links',lapply(ids,function(i)
          tags$button(type='button',class='math-link',`data-chapter`=i,
            paste(i,chapter_display_title(registry[[i]]),sep=' · '))))))
  }
  tagList(
    h2(id='model-map','The statistical modelling process'),
    p('The three questions guide model specification. The next steps use data to estimate the model, draw conclusions and check predictions. Open each stage to follow a hypothetical analysis of daily demand for a service.'),
    div(class='workflow',
      stage(1,'Model specification','What should the model describe?',
        c('glm','gam_foundations','vglm_framework','links','constraints','smooth'),
        p('Start with a ',first_use('LM'),'. A ',first_use('GLM'),' lets us choose a distribution and a link.'),
        p('The left branch leads to a VGLM, which allows several equations. The right branch leads to a ',first_use('GAM'),', which allows smooth effects. A VGAM combines both ideas.'),
        radioButtons('intro_model','Select a model to see what it can describe',width='100%',
          choiceNames=lapply(names(model_names),function(k)tagList(strong(k),span(model_names[[k]]))),
          choiceValues=as.list(names(model_names)),selected='GLM'),
        div(class='callout',role='status',textOutput('intro_example')),
        p('For the next steps, start with a Poisson model for daily demand. Use a log link to keep the predicted mean positive. For simplicity, temperature is the only predictor.')),
      stage(2,'Model fitting and parameter estimation','What can past demand tell us about the slope?',
        c('likelihood','irls','penalized'),
        p('For a linear model, ',first_use('OLS'),' chooses coefficients that minimize the sum of squared errors. For our Poisson model, the ',first_use('MLE'),' is the set of coefficients that makes the observed counts most likely.'),
        math_block(r"(\log(\mu)=\beta_0+\beta_1 T)"),
        p('Here T is temperature in °C and μ is expected demand at that temperature. The intercept β₀ gives log mean demand at 0°C. A fitted slope β₁ of 0.05 means that each additional degree multiplies the expected count by exp(0.05), about a 5.1% increase.'),
        p('For this Poisson model, ',strong('Fisher scoring'),' takes the form of ',first_use('IRLS'),'. Each step updates the weights and fits another weighted regression. For smooth curves, a penalty can discourage unnecessary bends.'),
        p(strong('Check convergence before interpreting the fit. '),'Read any fitting warnings. If the algorithm stopped before the estimates settled, investigate the data and model specification before using the results.')),
      stage(3,'Statistical inference and prediction','One fitted model, two questions',
        c('vglm_framework','inference','boundary','ts_start','validation'),
        p('Estimating a parameter is part of statistical inference. The same fitted model can tell us how uncertain that estimate is and what might happen on a future day.'),
        h3('Parameter inference'),
        p('How much does expected demand change with temperature? Suppose the estimated slope is 0.05 and its ',first_use('SE'),' is 0.02. An approximate 95% Wald ',first_use('CI'),' on the log scale is'),
        math_block(r"(\begin{aligned}&0.05\pm1.96(0.02)\\&\approx[0.011,\,0.089]\end{aligned})"),
        p('On the original scale, this corresponds to an increase in mean demand of about 1.1% to 9.3% per degree, assuming the model is appropriate. A ',strong('Wald test'),' compares the estimated effect with its standard error when testing for zero effect. A ',strong('likelihood ratio test'),' compares fits with and without the effect. A ',strong('score test'),' uses the slope of the log-likelihood under the null hypothesis.'),
        h3('Predictive inference'),
        p('Suppose we expect two requests tomorrow. What is the probability of receiving more than three? Under the Poisson model, subtract the probability of at most three requests from one.'),
        math_block(r"(\begin{aligned}P(Y>3)&=1-P(Y\leq 3)\\&\approx 0.143\end{aligned})"),
        p('We would expect more than three requests on about 14 out of 100 comparable days. This calculation treats the fitted mean as known. Uncertainty in that estimate also matters when making predictions.'),
        p('A ',strong('prediction interval'),' describes a range of plausible counts for tomorrow. Even if we knew the mean exactly, individual days would still vary.')),
      stage(4,'Model assessment, diagnostics and reliability','Can we trust the estimated effects and the predictions?',
        c('families','case_counts','boundary','validation'),
        p(strong('Check the fit. '),'Plot the ',strong('residuals'),', the differences between observed and fitted counts, against temperature. A U-shaped pattern suggests a missing curve. More variation than the Poisson model allows suggests trying a negative binomial model.'),
        p(strong('Check the inference. '),'Near a parameter boundary, a growing standard error can make a larger estimate look less significant in a Wald test. This is the ',first_use('HDE'),'.'),
        p('The ',first_use('WSDM'),' uses derivatives of the signed Wald statistic to assess how its behaviour changes as the estimate moves.'),
        p('When it exists, the ',first_use('COPS'),' provides a reference point. The ',first_use('COPSD'),' measures distance from that centre and can flag estimates approaching a boundary.'),
        p(strong('Check predictions on new days. '),'Set aside later days before fitting. Among days with a predicted risk near 14%, how often were there more than three requests? Compare models on the same days. If both underestimate demand during heatwaves, revisit the temperature effect.'),
        tags$button(type='button',class='math-link workflow-return','↩ Revisit model specification'))))
}

course_cover <- function(x, registry) {
  div(class='course-cover',
    div(id='theory',
      span(class='eyebrow','Introduction'),
      h1(x$subtitle),
      p(class='chapter-intro',x$introduction),
      p('The ',strong('conditional mean'),' is the average outcome for a given set of conditions. Depending on the question, we may also want to know how widely outcomes vary, how often a count is zero or how likely each response category is.'),
      p('A ',strong('vector generalized linear model (',span(class='cover-acronym','VGLM'),')'),' lets us write several equations for one response distribution. One equation might describe the mean and another the spread. A ',strong('vector generalized additive model (',span(class='cover-acronym','VGAM'),')'),' also lets these relationships follow smooth curves.'),
      p('In this course, you’ll use the ',strong('VGAM package for R'),' to fit models, interpret their predictions and test your assumptions against data.'),
      tags$button(type='button',class='btn btn-primary',`data-chapter`=match('r_basics',names(registry)),'Start with data and R →'),
      x$sections[['A richer view of regression']],
      modelling_map(registry),
      h2(id='capacity','From average demand to the risk of a bed shortage'),
      p('A hospital ward has three beds available tomorrow. Past records show that two patients per day needed a bed on average. What is the chance that more than three will need one tomorrow?'),
      p('Compare three hypothetical wards. Each averages two patients a day. In the first, exactly two need beds every day. In the second, demand follows a Poisson distribution. In the third, zero and four are equally likely. Each patient needs one bed for the day.'),
      div(class='capacity-demo',
        radioButtons('intro_beds','Available beds',choices=as.character(1:5),selected='3',inline=TRUE),
        strong('Chance that demand exceeds capacity'),
        div(role='status',uiOutput('intro_risk')),
        p('Try one bed, then four. Which ward has the greatest risk each time?')),
      p('With three beds, the risks are 0%, 14.3% and 50%. Changing capacity changes the cutoff. The three distributions of demand stay fixed.'),
      h3('Where regression enters'),
      p('Tomorrow may be hotter than a typical day. To learn whether that matters, pair each day’s temperature with the number of patients who needed a bed, including those turned away. The response is demand. The predictor is temperature.'),
      p('Suppose a Poisson regression gives an expected count of two at 20°C and a slope of 0.05 on the log scale. Hold capacity fixed and change the temperature. Watch how a change in the predicted mean changes the risk.'),
      div(class='capacity-demo',
        sliderInput('intro_temp','Temperature (°C)',min=10,max=30,value=20,step=1,width='100%'),
        div(role='status',textOutput('intro_forecast'))),
      p('The Poisson model ties the variance to the mean. If hot days show more variation than this model predicts, a negative binomial VGLM can give temperature a separate role in the dispersion equation. A VGAM can also capture a rise in demand at both ends of the temperature range.'),
      h2(id='scope','Applications across the course'),
      p('The same three questions arise across the course. What changes is the decision you need to make and the kind of evidence you have.'),
      tags$ul(class='cover-list',
        tags$li(strong('Counts and unusual patterns. '),'Investigate why counts vary more than a Poisson model predicts, why zeros are common and why people report some values more often than others.'),
        tags$li(strong('Categorical and ordinal responses. '),'Estimate the probability of each outcome, from unordered choices to ordered levels of symptom severity.'),
        tags$li(strong('Ecology and multivariate data. '),'Use reduced-rank regression and ordination to uncover environmental gradients shared by several species. Explore how encounters with marked animals can help estimate population size.'),
        tags$li(strong('Distributions, survival and extremes. '),'Predict a high percentile, model the dependence between two outcomes or estimate survival when follow-up ends before an event occurs.'),
        tags$li(strong('Time series. '),'Use VGAMextra to study how past observations inform forecasts, how several series move together and how volatility changes over time.')),
      h2(id='audience','Who this course is for'),
      p('This course is for students, researchers and practitioners who want to understand the choices behind a regression analysis in R. It helps to be comfortable reading a data frame, interpreting a plot and working with averages and probabilities.'),
      p('You can start without prior experience in vector regression or time series. The mathematical foundations lessons cover probability, calculus, matrix algebra and statistical inference. Read them alongside the course whenever you need a refresher.'),
      h2(id='outcomes','What you will learn'),
      p('By the end of the course, you should be able to explain which model you chose, what it predicts and how much confidence to place in that prediction.'),
      tags$ul(class='cover-list',
        tags$li('Choose a response distribution that reflects how the observations were collected.'),
        tags$li('Explain which of the five regression frameworks suits your question and what assumptions that choice introduces.'),
        tags$li('Specify links for different parameters and decide when equations should share a coefficient or allow a curved effect.'),
        tags$li('Fit models with VGAM and its companion packages, then translate the results into expected counts, probabilities or other quantities that matter for a decision.'),
        tags$li('Check model assumptions, interpret fitting warnings and compare predictions against new observations.'),
        tags$li('Reproduce an analysis in R and explain the uncertainty and limitations of your conclusions.')),
      h2(id='guide','How to use this course'),
      p('Start with the question in each lesson. In Explore, predict what will happen before changing a control. In Application, examine the data, run the analysis and compare the fitted results with your prediction. Download the R script to repeat the analysis or try a different assumption.'),
      p('Open Prerequisites for related lessons, or find Mathematical Foundations in the menu. Use the exercises to check your reasoning. Your answers and progress are saved in this browser on this device. Clearing site data removes them.')),
    h2(id='routes','Choose your learning path'),
    x$sections[['Explore the course']],
    tags$details(id='check',class='ex-section cover-practice',
      tags$summary('Optional review questions'),uiOutput('course_exercise')))
}

add_model_review <- function(registry) {
  prior <- names(model_lessons)
  review <- list(id='model_review',title='Comparing LM, GLM, GAM, VGLM and VGAM',
    subtitle='One response, five models and two ways to extend a GLM.',
    introduction='A fitted curve can bend because of a link or because of a smooth effect. The spread can change even when the mean stays nearly constant. Use the same batches to see which modelling choice accounts for each difference.',
    objectives=c('Trace the relationships between the five models','Distinguish a change in the mean from a change in spread','Compare probabilities above a common limit'),
    time='20–30 min',coverage='Interactive summary',part=registry$penalized$part,
    prerequisite_ids=prior,prerequisites=paste(vapply(registry[prior],chapter_display_title,character(1)),collapse=', '),
    terms=names(model_names),source=1L,slide_pages='3:9',book_ref='Yee (2015), Chapters 3 and 4',
    help='uninormal',lab='none',code=paste(readLines(file.path('www',model_script),warn=FALSE),collapse='\n'),
    question='Which model can fit separate smooth temperature effects on both mean moisture and log SD?',
    choices=c('A Gaussian LM with constant SD','A VGAM with two unrestricted smooths','A GLM with one log mean predictor'),
    answer=2L,explanation='A vector of predictors lets the two parameters vary. Separate smooths let their effects have different shapes.')
  registry <- append(registry,list(model_review=review),after=match('penalized',names(registry)))
  sections <- model_review_sections(registry)
  registry$model_review$sections <- sections
  registry$model_review$stages <- setNames(as.list(names(sections)),names(sections))
  registry$orientation$sections[['Explore the course']] <- course_overview(registry)
  registry
}

model_review_sections <- function(registry) {
  keys <- names(model_names)
  list('Moisture after drying'=tagList(
    p('Suppose each batch yields one moisture measurement. Can two models agree on the average and disagree on how often moisture exceeds 4%? All five fits use the same 600 simulated batches and Gaussian errors. Temperature is measured in tens of degrees from 80°C, so x = 0.5 at 85°C.'),
    p('Start with GAM, then choose VGAM and compare it with GAM. Switch from the mean to the standard deviation (SD), then inspect the distribution at 85°C. The probability above 4% is the area to the right of the cutoff.'),
    h3(id='map-fits',tabindex='-1','Fitted curves'),
    radioButtons('map_model','Model to inspect',keys,selected='GAM',inline=TRUE),
    div(class='callout',role='status',textOutput('map_takeaway')),
    conditionalPanel("input.map_model == 'VGAM'",
      radioButtons('map_base','Compare VGAM with',c('GAM','VGLM'),inline=TRUE)),
    uiOutput('map_equation'),
    div(class='lab-controls',
      selectInput('map_view','Show',c('Mean moisture'='mean','Standard deviation'='sd','Distribution at one temperature'='density','Chance above 4%'='above4')),
      sliderInput('map_temp','Temperature (°C)',70,90,85,step=1)),
    plotOutput('map_plot',height='345px'),
    div(class='table-wrap',tableOutput('map_values')),
    tags$button(type='button',class='math-link',`data-lesson-target`='map_model-label','↑ Choose another model'),
    div(class='callout',role='status',textOutput('map_reading')),
    tags$details(class='explore-review',tags$summary('How to judge the comparison'),
      p('At 85°C, the fitted means for GAM and VGAM are both about 3.5%. The wider VGAM distribution puts more probability above 4%. Try 75°C. A change in spread can move probability in either direction, depending on where the cutoff lies relative to the mean.'),
      p('The curves describe fitted distributions for individual batches. They omit uncertainty in the estimates. With new batches, compare observed exceedance frequencies with predicted probabilities across temperature ranges. Check residuals for remaining curvature and changing spread.'),
      p('Moisture is bounded. A Gaussian approximation may be adequate well inside the bounds, but it assigns some probability to impossible values. Chapter 6 shows a beta model for fractions strictly between zero and one.'))
    ),'Comparison at a glance'=tagList(
    p('Ask three questions. Which distribution can generate the response? Which of its parameters should depend on the covariates? Is a single slope adequate for each effect?'),

    p('Here x is one covariate, a is an intercept, b is a slope and f is an estimated smooth. In the fitted examples s denotes the constant SD, and c, d and h play the corresponding roles for log SD. The index j identifies a linked parameter or contrast. Select a model name to read its lesson.'),
    div(class='table-wrap',tags$table(class='learning-table',
      tags$thead(tags$tr(tags$th('Model'),tags$th('Predictor'),tags$th('Interpretation'))),
      tags$tbody(lapply(keys,function(k){
        lesson <- if(k=='LM')'glm' else names(model_lessons)[match(k,model_lessons)]
        tags$tr(tags$td(tags$button(type='button',class='math-link',`data-chapter`=match(lesson,names(registry)),k)),
          tags$td(math_inline(model_formula[[k]])),tags$td(model_summary[[k]]))
      })))),
    p('These are representative forms. A straight line in x is only one linear specification. Adding a known term such as x² still gives a model linear in its coefficients. A smooth learns the shape subject to a flexibility constraint. The model class depends on the specification, so vgam() can also fit a GAM.'),
    tags$details(class='explore-review',tags$summary('Reproduce the five fits in R'),
      p('The GAM fixes the temperature effect on log SD at zero. Its constant SD is estimated. The VGLM and VGAM free that effect with zero = NULL. For the LM and GLM, the script estimates constant SD from the mean squared residual.'),
      tags$a(href=model_script,download='five-models.R',class='btn btn-outline-primary','Download R script'),
      r_example_block(registry$model_review$code)),
    tags$details(class='explore-review',tags$summary('Where do the other VGAM functions fit?'),
      p('With many predictors, rrvglm() can replace a large set of coefficients by a few shared scores. The ordination functions cqo() and cao() model quadratic or smooth responses along those scores. For two-way tables, rcim() models row and column effects and their interaction.'),
      div(class='math-links',lapply(c('rr_fit','cqo','cao','rcim'),function(key)
        tags$button(type='button',class='math-link',`data-chapter`=match(key,names(registry)),chapter_display_title(registry[[key]]))))),
    p(class='figure-caption','Adapted from T. W. Yee, Auckland workshop, 16 December 2026, introductory slides 3–9. The comparison uses simulated teaching data.')))
}

fit_model_map <- function(){
  env <- new.env(parent=environment())
  withr::with_preserve_seed(sys.source(file.path('www',model_script),envir=env))
  list(d=env$d,temperature=env$grid$temperature,curves=env$curves)
}

capacity_risks <- function(beds) {
  c('Always two'=as.numeric(2 > beds),
    'Poisson'=stats::ppois(beds,lambda=2,lower.tail=FALSE),
    'Zero or four'=mean(c(0,4) > beds))
}

model_map_server <- function(input,output) {
  output$intro_risk <- renderUI({
    req(input$intro_beds %in% as.character(1:5))
    risks <- capacity_risks(as.integer(input$intro_beds))
    tagList(lapply(names(risks),function(label){
      pct <- 100 * risks[[label]]
      div(class='capacity-row',span(label),
        span(class='capacity-track',`aria-hidden`='true',
          span(style=sprintf('width:%.5f%%',pct))),
        strong(sprintf('%.1f%%',pct)))
    }))
  })
  output$intro_forecast <- renderText({
    req(input$intro_beds %in% as.character(1:5),input$intro_temp)
    beds <- as.integer(input$intro_beds)
    mu <- 2 * exp(0.05 * (input$intro_temp - 20))
    risk <- stats::ppois(beds,lambda=mu,lower.tail=FALSE)
    sprintf('At %d°C, predicted mean demand is %.2f patients. The chance of needing more than %d %s is %.1f%%.',
      input$intro_temp,mu,beds,if(beds==1)'bed' else 'beds',100*risk)
  })
  output$intro_example <- renderText({
    k <- req(input$intro_model)
    req(k %in% names(intro_examples))
    paste(k, '·', intro_examples[[k]])
  })
  fits <- reactive(fit_model_map())
  pair <- reactive({
    k <- req(input$map_model)
    req(k %in% names(model_names))
    other <- switch(k,LM='GLM',GLM='LM',GAM='GLM',VGLM='GLM',VGAM=req(input$map_base))
    req(other %in% names(model_names))
    c(k,other)
  })
  selected <- reactive({
    t <- req(input$map_temp)
    r <- fits()
    i <- match(t,r$temperature)
    req(!is.na(i))
    do.call(rbind,lapply(r$curves[pair()],function(z)z[i,]))
  })
  output$map_takeaway <- renderText({
    k <- pair()[1]
    paste(k,'·',model_summary[[k]])
  })
  output$map_equation <- renderUI({
    k <- pair()[1]
    eq <- c(LM=r"(\mu=a+bx,\quad\sigma=s)",GLM=r"(\log\mu=a+bx,\quad\sigma=s)",
            GAM=r"(\log\mu=a+f(x),\quad\sigma=s)",
            VGLM=r"(\log\mu=a+bx,\quad\log\sigma=c+dx)",
            VGAM=r"(\log\mu=a+f(x),\quad\log\sigma=c+h(x))")
    tagList(h3(paste(k,'and',pair()[2])),
      p(switch(k,LM=,GLM='Only the mean link changes. One line gives equal differences in mean moisture, the other gives equal ratios. Both estimate a constant SD.',
        GAM='Both models use a log mean and constant SD. The GAM estimates a smooth in place of one fixed slope.',
        VGLM='Both use a straight line for log mean. The VGLM also estimates a slope for log SD. Both equations use the same observations.',
        VGAM=if(pair()[2]=='GAM')'Both allow a smooth log mean. The VGAM also estimates a smooth log SD. Joint fitting can change the fitted mean too.' else 'Both have separate equations for log mean and log SD. The VGAM replaces both slopes with smooths.')),
      lapply(pair(),function(key)math_block(eq[[key]],key)))
  })
  output$map_values <- renderTable({
    z <- selected()
    data.frame(Model=pair(),Temperature=input$map_temp,Mean=z$mean,SD=z$sd,
      'Above 4%'=sprintf('%.2f%%',100*z$above4),check.names=FALSE)
  },digits=3,rownames=FALSE)
  output$map_reading <- renderText({
    z <- selected()
    sprintf('At %d°C, %s predicts %.2f%% mean moisture with an SD of %.2f percentage points. Its estimated chance of exceeding 4%% is %.2f%%, compared with %.2f%% for %s.',
            input$map_temp,pair()[1],z$mean[1],z$sd[1],100*z$above4[1],100*z$above4[2],pair()[2])
  })
  output$map_plot <- renderPlot({
    z <- selected()
    r <- fits()
    v <- req(input$map_view)
    cols <- c('#13654d','#98471c')
    par(mar=c(4.3,4.5,1,1),mgp=c(2.7,.8,0),bty='l')
    if(v=='density'){
      x <- seq(min(4,z$mean-4*z$sd),max(4,z$mean+4*z$sd),length.out=501)
      y <- sapply(1:2,function(j)dnorm(x,z$mean[j],z$sd[j]))
      matplot(x,y,type='n',xlab='Moisture (%)',ylab='Probability density',ylim=c(0,max(y)*1.28))
      for(j in 1:2)polygon(c(4,x[x>=4],max(x)),c(0,y[x>=4,j],0),col=adjustcolor(cols[j],.16),border=NA)
      abline(v=4,lty=3)
    } else {
      x <- r$temperature
      y <- sapply(r$curves[pair()],function(curve)curve[[v]])
      if(v=='above4')y <- 100*y
      top <- max(y,if(v=='mean')r$d$y)
      matplot(x,y,type='n',xlab='Temperature (°C)',ylab=switch(v,mean='Mean moisture (%)',sd='SD (percentage points)',above4='Chance above 4% (%)'),ylim=c(0,top*1.25))
      if(v=='mean')points(r$d$temperature,r$d$y,col='#63748144',pch=16,cex=.7)
      abline(v=input$map_temp,lty=3)
      points(rep(input$map_temp,2),y[x==input$map_temp,],col=cols,pch=16)
    }
    matlines(x,y,lty=1:2,col=cols,lwd=3)
    legend('top',pair(),lty=1:2,col=cols,lwd=3,horiz=TRUE,bty='n')
  },res=105)
}

beta_fraction_ui <- function() {
  rich(
    p('Suppose a laboratory measures the fraction of a sample retained after drying. Values lie strictly between 0 and 1. A beta distribution can describe continuous fractions. If observations include exact zeros or ones, first investigate how those values arose.'),
    p('Write μ for the mean fraction and φ for precision. The two shape parameters that R needs are μφ and (1 − μ)φ. Larger precision concentrates values closer to the same mean.'),
    math_block(r"(Y\mid x\sim\operatorname{Beta}(\mu\phi,(1-\mu)\phi),\qquad \operatorname{Var}(Y\mid x)=\frac{\mu(1-\mu)}{1+\phi})"),
    math_block(r"(\begin{aligned}\eta_1&=\log\frac{\mu}{1-\mu}=a+bx &\mu&=\frac{1}{1+e^{-\eta_1}}\\
      \eta_2&=\log\phi=c+dx &\phi&=e^{\eta_2}\end{aligned})"),
    p('Read across each row. The first link maps a fraction to the real line. The second maps a positive precision to the real line. At x = 0, the intercepts alone give the two parameters after applying the inverse links.'),
    div(class='lab-card',h3('How often will a fraction exceed 0.40?'),
      p('Hold μ at 0.30 and raise φ from 20 to 100. Compare the shaded tail with the original curve. Then move μ above 0.40 and repeat. Which way does the tail probability change?'),
      div(class='lab-controls',sliderInput('fraction_mu','Mean fraction μ',.15,.75,.30,step=.01),
          sliderInput('fraction_phi','Precision φ',10,150,50,step=5,ticks=FALSE)),
      plotOutput('fraction_plot',height='300px'),textOutput('fraction_result'),
      tags$details(tags$summary('Calculate these probabilities in R'),r_example_block(textOutput('fraction_code',inline=TRUE)))),
    p('A larger precision reduces variance at any fixed mean. With the mean below the limit this can leave fewer batches above it. With the mean above the limit, concentration can put more batches above it. The two predictors jointly determine the tail.'),
    p('In betaff(zero = 2), the second predictor has an estimated intercept but no covariate slope. In betaff(zero = NULL), both predictors can use x. The restriction sets d to zero, leaving φ positive.'),
    tags$details(tags$summary('Fit both beta regressions to the same simulated fractions'),
      r_example_block(beta_fit_code),
      p('Compare the x row of each coefficient matrix. With a free precision slope, exp(d) is the factor by which precision changes for a unit increase in x. The first slope has a different interpretation because the mean uses a logit link.')))
}

beta_fit_code <- 'library(VGAM)
set.seed(306)
x <- runif(600, -1, 1)
mu <- plogis(-0.8 + 0.5*x)
phi <- exp(3 + x)
d <- data.frame(x, y = rbeta(length(x), mu*phi, (1-mu)*phi))
fixed <- vglm(y ~ x, betaff(zero = 2), data = d)
varying <- vglm(y ~ x, betaff(zero = NULL), data = d)
coef(fixed, matrix = TRUE)
coef(varying, matrix = TRUE)'

fraction_server <- function(input,output){
  shapes <- reactive({
    mu <- req(input$fraction_mu)
    phi <- req(input$fraction_phi)
    c(mu*phi,(1-mu)*phi)
  })
  output$fraction_plot <- renderPlot({
    s <- shapes()
    x <- seq(0,1,length.out=501)
    y <- dbeta(x,s[1],s[2])
    base <- dbeta(x,6,14)
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    plot(x,y,type='n',ylim=c(0,max(y,base)*1.4),xlab='Retained fraction',ylab='Density')
    polygon(c(.4,x[x>=.4],1),c(0,y[x>=.4],0),col='#f3c892',border=NA)
    lines(x,base,col='#556489',lty=2,lwd=2)
    lines(x,y,col='#14654c',lwd=3)
    abline(v=.4,lty=3)
    legend('top',c('Selected','Mean 0.30, precision 20'),col=c('#14654c','#556489'),lty=1:2,lwd=2,bty='n',cex=.85)
  },res=105)
  output$fraction_result <- renderText({
    s <- shapes()
    sprintf('Beta(%.2f, %.2f) has variance %.5f. The probability above 0.40 is %.2f%%. The dashed reference gives %.2f%%.',
      s[1],s[2],input$fraction_mu*(1-input$fraction_mu)/(1+input$fraction_phi),
      100*pbeta(.4,s[1],s[2],lower.tail=FALSE),100*pbeta(.4,6,14,lower.tail=FALSE))
  })
  output$fraction_code <- renderText({
    s <- shapes()
    sprintf('pbeta(0.40, shape1 = %.2f, shape2 = %.2f, lower.tail = FALSE)',s[1],s[2])
  })
}

normal_scoring_ui <- function(){
  rich(h3('One measurement, two score components'),
    p('Take the Gaussian case with η₁ = μ and η₂ = log σ. Here the mean uses the identity link. Write r = (y − μ)/σ for the standardized residual. A measurement above the fitted mean suggests raising μ. A measurement far from the mean in either direction also suggests increasing σ.'),
    math_block(r"(\ell_i=-\tfrac12\log(2\pi)-\eta_2-\tfrac12(y-\eta_1)^2e^{-2\eta_2})"),
    p('Differentiate with respect to each predictor. The first derivative with respect to the mean keeps the sign of the error. The second component depends on the squared error.'),
    math_block(r"(u_i=\begin{pmatrix}r/\sigma\\r^2-1\end{pmatrix},\qquad
       W_i=\begin{pmatrix}1/\sigma^2&0\\0&2\end{pmatrix})"),
    p('The negative second derivatives give observed information. Fisher scoring takes their expectation under the current model. The cross term 2r/σ averages to zero because E(r) = 0. The scale term 2r² averages to 2 because E(r²) = 1. Other families can have nonzero cross terms.'),
    p('Suppose y = 7, μ = 5 and σ = 2. Then r = 1. The score is (0.5, 0) and the diagonal weights are 0.25 and 2. Dividing each score by its weight gives the working adjustment (2, 0).'),
    math_block(r"(z_i=\begin{pmatrix}5\\\log 2\end{pmatrix}+\begin{pmatrix}2\\0\end{pmatrix}
      =\begin{pmatrix}7\\\log 2\end{pmatrix})"),
    tags$details(tags$summary('What changes if y = 1?'),
      p('Now r = −2, so the score is (−1, 3). The working adjustments are −4 and 1.5. The first suggests a lower mean and the second a larger log SD. These are targets for one row. The weighted fit combines all rows before updating any coefficient.')),
    h3('From predictor scores to coefficient scores'),
    p('Let Dᵢ be the design block for one observation, with one row per predictor and one column per free coefficient. Multiplying by its transpose sends each predictor score back to the coefficients that generated it. Independent observations contribute additively.'),
    math_block(r"(U_\beta=\sum_i D_i^{\mathsf T}u_i,\qquad I_\beta=\sum_i D_i^{\mathsf T}W_iD_i,\qquad I_\beta\Delta\beta=U_\beta)"),
    p('For example, a shared slope has column (x, x)ᵀ. At x = 2 the score (−1, 3) contributes 2(−1) + 2(3) = 4 to that slope. With a mean-only column (2, 0)ᵀ the contribution is −2. A constraint can even change the direction suggested by a single observation.'))
}

vector_smooth_ui <- function(){
  rich(
    p('In a scalar GAM, several smooth terms can still produce just one number per observation. A vector generalized additive model (VGAM) can produce several numbers. For a drying experiment, temperature x may affect the average moisture and the consistency of batches in different ways.'),
    math_block(r"(\begin{aligned}
      \eta_1(x)&=\log\mu(x)=a+f(x)\\
      \eta_2(x)&=\log\sigma(x)=c+h(x)
    \end{aligned})"),
    p('Here we choose a log link for the positive mean as well as the SD. Suppose f falls by 0.20 as the temperature rises and h rises by 0.30. The mean is multiplied by 0.82 and the SD by 1.35. Batches become drier on average but less consistent.'),
    p('Each measurement contributes to the same Gaussian log likelihood. At a given temperature a larger fitted SD reduces the weight of a mean error. A change in the mean also changes the residuals used to estimate spread. The two smooths are therefore fitted jointly.'),
    tags$details(tags$summary('How the smooths enter the vector equation'),
      math_block(r"(\boldsymbol\eta_i=\boldsymbol o_i+B^{\mathsf T}x_i+\sum_k H_k\boldsymbol f_k^*(x_{ik}))"),
      p('The offset o is known. The matrix B contains ordinary coefficients. The columns of H distribute the free smooths among the predictors. An identity matrix allows two separate curves. A single column (1, 0)ᵀ sends a curve only to the first equation. A column (1, 1)ᵀ shares a curve on the link scale.'),
      p('Centering a smooth separates its average level from the intercept. The smoother controls how rapidly the effect can change. With few observations near an endpoint, a bend in a scale curve can be driven by a small number of unusual measurements.')))
}
