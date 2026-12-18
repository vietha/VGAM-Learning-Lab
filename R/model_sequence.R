# Each displayed step is part of the standalone download. Only the validated
# year and spline degrees of freedom vary. No learner-entered R is evaluated.
trend_ids <- c('r_basics','glm','gam_foundations')
trend_steps <- function(id,year=1900,df=4) {
  stopifnot(length(id)==1,id %in% trend_ids,length(year)==1,is.numeric(year),year %in% 1860:1959,
            length(df)==1,is.numeric(df),df %in% 3:8)
  first <- id=='r_basics'
  gam <- id=='gam_foundations'
  steps <- list(
    data=lab_lines(if(gam)c('# Install once if needed with install.packages("VGAM")','library(VGAM)'),
      if(first)'data("discoveries", package = "datasets")',
      '# One row per year. The built-in series starts in 1860.',
      'd <- data.frame(year = as.numeric(time(discoveries)),',
      '                count = as.numeric(discoveries))',
      '# Measure time in decades from 1900.',
      'd$x <- (d$year - 1900) / 10','print(head(d))',
      if(first)c('str(d)','print(summary(d$count))')),
    inspect=if(first)'plot(d$year, d$count, xlab = "Year", ylab = "Annual count")',
    fit=lab_lines(
      if(!gam)c('# Fit a straight line to annual counts.','linear <- lm(count ~ x, data = d)','print(coef(linear))'),
      if(first)c('# Read the Estimate column for the intercept and slope.','print(summary(linear))'),
      if(!first)c('# The log link keeps the expected count positive.',
        'generalized <- glm(count ~ x, family = poisson(link = "log"), data = d)',
        '# Convert the log slope to a multiplier per decade.',
        'print(exp(coef(generalized)["x"]))'),
      if(gam)c('# Keep the Poisson family. Let the time effect bend.',
        sprintf('additive <- vgam(count ~ s(x, df = %d), poissonff(), data = d)',df))),
    predict=lab_lines(sprintf('year <- %d',year),
      '# Use the same units as the fitted model.',
      'new_year <- data.frame(x = (year - 1900) / 10)',
      if(!gam)'lm_mean <- as.numeric(predict(linear, newdata = new_year))',
      if(!first)c('# type = "response" gives counts on average, in the units of y.',
                  'glm_mean <- as.numeric(predict(generalized, newdata = new_year, type = "response"))'),
      if(gam)'gam_mean <- as.numeric(predict(additive, newdata = new_year, type = "response"))',
      'observed <- d$count[d$year == year]',
      if(first)c('print(c(observed = observed, fitted = lm_mean,',
                 '        residual = observed - lm_mean))')
      else if(gam)'print(c(observed = observed, GLM = glm_mean, GAM = gam_mean))'
      else 'print(c(observed = observed, LM = lm_mean, GLM = glm_mean))'),
    plot=lab_lines('# Draw the observations first, then add fitted means.',
      'plot(d$year, d$count, xlab = "Year", ylab = "Annual count", col = "grey60")',
      if(!gam)'lines(d$year, fitted(linear), col = "#245797", lty = 2, lwd = 2)',
      if(!first)'lines(d$year, fitted(generalized), col = "#14654c", lwd = 2)',
      if(gam)'lines(d$year, as.numeric(fitted(additive)), col = "#994015", lty = 3, lwd = 2)',
      'abline(v = year, lty = 3, col = "grey40")',
      if(first)c('segments(year, lm_mean, year, observed, col = "#994015", lwd = 2)',
                 'points(year, observed, pch = 16)')
      else if(gam)'legend("topright", c("GLM", "GAM"), col = c("#14654c", "#994015"), lty = c(1,3), lwd = 2)'
      else 'legend("topright", c("LM", "GLM"), col = c("#245797", "#14654c"), lty = c(2,1), lwd = 2)'))
  if(first) steps$residual <- lab_lines(
    '# The residual is the observed count minus the fitted mean.',
    'errors <- residuals(linear)',
    'plot(d$year, errors, xlab = "Year", ylab = "Residual")',
    'abline(h = 0, lty = 2)',
    'points(year, errors[d$year == year], pch = 16)',
    '# Check whether the line misses high or low in each 20-year period.',
    'period <- cut(d$year, breaks = seq(1860, 1960, 20), right = FALSE)',
    'print(tapply(errors, period, mean))')
  if(!first) steps$compare <- lab_lines(
    '# Compare equal 30-year intervals without rounding the fitted values.',
    'rows <- d$year %in% c(1870, 1900, 1930)',
    'g <- fitted(generalized)[rows]',
    if(gam)'a <- as.numeric(fitted(additive))[rows]' else 'a <- fitted(linear)[rows]',
    if(gam)'print(data.frame(year = d$year[rows], GLM = g, GAM = a))'
    else 'print(data.frame(year = d$year[rows], LM = a, GLM = g))',
    if(gam)'print(diff(a))  # A sign change indicates a turn between these intervals.'
    else 'print(diff(a))  # Constant change in the LM mean.',
    'print(g[2:3] / g[1:2])  # Constant ratio in the Poisson GLM.')
  steps
}
trend_script <- function(id,year=1900,df=4)paste(unlist(trend_steps(id,year,df)),collapse='\n\n')

trend_code_ui <- function(key)r_example_block(textOutput(paste0('trend_',key,'_code'),inline=TRUE))

first_regression_ui <- function(key,content) {
  switch(key,
    'Inspecting the annual series'=tagList(
      p('Open a new R script in RStudio. Run each block in order with Ctrl+Enter or Cmd+Enter, or follow the results here. The arrow <- stores a result, $ selects a column and # starts a comment.'),
      content,trend_code_ui('data'),uiOutput('trend_head'),
      p('The zero in 1862 is a recorded count. A missing value would mean the count is unknown. Where do the larger counts cluster?'),
      trend_code_ui('inspect'),plotOutput('trend_raw',height='235px')),
    'Prediction and residuals for 1900'=tagList(content,
      p('Move the slider to 1862. With zero recorded discoveries, what sign do you expect for the residual?'),
      sliderInput('trend_year','Year in the sample',1860,1959,1900,step=1,sep=''),
      uiOutput('trend_prediction'),plotOutput('trend_plot',height='330px'),
      p('The vertical segment shows the gap between the observed count and the fitted line.'),
      trend_code_ui('predict'),tags$details(tags$summary('Plot the fitted line in R'),trend_code_ui('plot')),
      tags$details(tags$summary('Try changing the time unit in R'),tagList(p('Replace x with year in the model formula. Will the fitted mean in 1900 change? Run these lines after the first fit.'),
          r_example_block('annual <- lm(count ~ year, data = d)\ncoef(annual)\npredict(annual, newdata = data.frame(year = 1900))'),
          p('The slope is one tenth as large because the unit is now a year. The fitted mean stays the same. The new intercept refers to year zero, far outside this sample.')))),
    content)
}

trend_ui <- function(id) {
  gam <- id=='gam_foundations'
  step <- trend_code_ui
  tagList(
    h3('1 · Inspect the observations'),step('data'),
    h3('2 · Fit the model'),
    p(switch(id,
      glm='Start with the same straight line as Chapter 2. Change the family and link. Predict whether the two models will agree near 1900.',
      gam_foundations='Start with the Poisson GLM. Replace x with s(x) and keep the log link. The VGAM package fits this one-predictor GAM using vgam().')),
    if(gam)sliderInput('trend_df','Target degrees of freedom for the smooth',3,8,4,step=1),
    step('fit'),uiOutput('trend_coef'),
    h3('3 · Predict a year'),
    sliderInput('trend_year','Year in the sample',1860,1959,1900,step=1,sep=''),
    step('predict'),uiOutput('trend_prediction'),
    h3('4 · Plot the fitted trend'),
    radioButtons('trend_view','Plot scale',c('Observations and means'='all','Zoom in on fitted means'='means'),inline=TRUE),
    plotOutput('trend_plot',height='330px'),
    p('Zoom in to separate the fitted curves. The vertical line marks your chosen year. Switch back to see how much the observations vary around the curves.'),
    step('plot'),
    tagList(h3('5 · Compare equal intervals'),div(class='table-wrap',tableOutput('trend_table')),
      uiOutput('trend_comparison'),tags$details(tags$summary('Calculate the changes in R'),step('compare'))),
    p('These fits describe the recorded years. Changes in recording practice and dependence between years limit what we can conclude about the underlying trend.'),
    tags$details(tags$summary('Try it yourself in R'),
      switch(id,
        glm=tagList(p('Why does predict() return a different number when you omit type = "response"?'),
          r_example_block('eta <- predict(generalized, newdata = new_year)\nc(log_mean = eta, mean_count = exp(eta))'),
          p('The default prediction is the log mean. Compare its exponential with glm_mean in step 3.')),
        gam_foundations=tagList(p('Find the year with the highest fitted mean. Repeat the fit with different degrees of freedom. Does the estimated peak stay put?'),
          r_example_block('peak <- which.max(fitted(additive))\nd$year[peak]'),
          p('This locates a peak of the fitted curve among the observed years. The year with the highest recorded count can differ.')))),
    if(id=='glm')tags$details(tags$summary('Another application · count or probability?'),
      p('Set the slope to 1 and intercept to 0. Switch from Poisson to Bernoulli. The same predictor now describes a probability.'),core_explore_ui('glm')))
}
trend_server <- function(input,output,current) {
  key <- reactive({id <- current()$id; req(id %in% trend_ids);id})
  degrees <- reactive(if(key()=='gam_foundations')req(input$trend_df) else 4)
  steps <- reactive(trend_steps(key(),req(input$trend_year),degrees()))
  for(k in c('data','inspect','fit','predict','plot','compare','residual'))local({
    part <- k
    output[[paste0('trend_',part,'_code')]] <- renderText(steps()[[part]])
  })
  output$trend_script <- renderText(paste(unlist(steps()),collapse='\n\n'))
  # Changing the selected year or the plot range does not refit the models.
  trends <- reactive({
    id <- key()
    code <- trend_steps(id,df=degrees())
    e <- new.env(parent=environment(trend_steps))
    invisible(capture.output(eval(parse(text=c(code$data,code$fit)),e)))
    models <- switch(id,r_basics=list(LM=e$linear),glm=list(LM=e$linear,GLM=e$generalized),
                     gam_foundations=list(GLM=e$generalized,GAM=e$additive))
    list(data=e$d,means=sapply(models,function(m)as.numeric(fitted(m))),models=models)
  })
  output$trend_head <- renderUI({
    req(key()=='r_basics')
    d <- trends()$data
    tagList(lab_table(head(d)),p(sprintf('Across %d years the annual count ranges from %d to %d, with a mean of %.1f.',
      nrow(d),min(d$count),max(d$count),mean(d$count))))
  })
  output$trend_raw <- renderPlot({
    req(key()=='r_basics')
    d <- trends()$data
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    plot(d$year,d$count,xlab='Year',ylab='Annual count',col='#245797')
  })
  output$trend_residuals <- renderPlot({
    req(key()=='r_basics')
    t <- trends()
    year <- req(input$trend_year)
    errors <- residuals(t$models$LM)
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    plot(t$data$year,errors,xlab='Year',ylab='Residual',col='#245797')
    abline(h=0,lty=2)
    points(year,errors[t$data$year==year],pch=16,cex=1.4,col='#994015')
  })
  output$residual_periods <- renderUI({
    req(key()=='r_basics')
    t <- trends()
    starts <- seq(1860,1940,20)
    period <- cut(t$data$year,breaks=c(starts,1960),right=FALSE)
    errors <- residuals(t$models$LM)
    lab_table(data.frame(Years=paste(starts,starts+19,sep='–'),
      'Mean residual'=as.numeric(tapply(errors,period,mean)),check.names=FALSE))
  })
  output$trend_coef <- renderUI({
    t <- trends()
    if(key()=='r_basics'){
      b <- coef(t$models$LM)
      return(tagList(lab_table(data.frame(Term=names(b),Estimate=unname(b))),
        p(sprintf('The fitted mean in 1900 is %.3f. A slope of %.3f means the fitted average falls by %.3f discoveries per decade.',b[1],b[2],abs(b[2])))))
    }
    ratio <- exp(coef(t$models$GLM)[2])
    p(sprintf('The GLM multiplies the fitted mean by %.4f each decade, a decrease of %.2f%%.',ratio,100*(1-ratio)),
      if(key()=='gam_foundations')' The GAM can give different changes in different decades.')
  })
  output$trend_prediction <- renderUI({
    t <- trends()
    year <- req(input$trend_year)
    i <- match(year,t$data$year)
    req(!is.na(i))
    y <- t$data$count[i]
    m <- t$means[i,]
    div(class='callout',if(key()=='r_basics'){
      b <- coef(t$models$LM)
      sprintf('In %d, x = %.1f. The line gives %.3f + (%.3f) × %.1f ≈ %.3f. We observed %d, so the residual is %d − %.3f ≈ %.3f.',year,t$data$x[i],b[1],b[2],t$data$x[i],m,y,y,m,y-m)
    } else sprintf('In %d the recorded count was %d. Fitted means are %.3f (%s) and %.3f (%s).',year,y,m[1],names(m)[1],m[2],names(m)[2]))
  })
  output$trend_plot <- renderPlot({
    t <- trends()
    year <- req(input$trend_year)
    i <- match(year,t$data$year)
    req(!is.na(i))
    show <- key()=='r_basics'||!identical(input$trend_view,'means')
    colors <- c(LM='#245797',GLM='#14654c',GAM='#994015')[colnames(t$means)]
    types <- c(LM=2,GLM=1,GAM=3)[colnames(t$means)]
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    plot(t$data$year,t$data$count,type=if(show)'p' else 'n',col='grey60',xlab='Year',
      ylab=if(show)'Annual count' else 'Fitted mean',ylim=range(if(show)t$data$count,t$means))
    matlines(t$data$year,t$means,lty=types,col=colors,lwd=2.5)
    abline(v=year,lty=3,col='grey40')
    if(show){
      if(key()=='r_basics')segments(year,t$means[i,1],year,t$data$count[i],col='#994015',lwd=3)
      points(year,t$data$count[i],pch=16)
    }
    points(rep(year,ncol(t$means)),t$means[i,],pch=seq_len(ncol(t$means)),col=colors,cex=1.4)
    legend('topright',names(colors),col=colors,lty=types,lwd=2,bg='white',cex=.85)
  })
  sample_means <- reactive({
    t <- trends()
    t$means[t$data$year %in% c(1870,1900,1930),,drop=FALSE]
  })
  output$trend_table <- renderTable(data.frame(Year=c('1870','1900','1930'),sample_means()),digits=3)
  output$trend_comparison <- renderUI({
    req(key()!='r_basics')
    m <- sample_means()
    ratios <- m[2:3,'GLM']/m[1:2,'GLM']
    changes <- diff(m[,if(key()=='glm')'LM' else 'GAM'])
    p(sprintf('The two GLM ratios are %.3f and %.3f. The %s changes are %+.3f and %+.3f discoveries.',ratios[1],ratios[2],if(key()=='glm')'LM' else 'GAM',changes[1],changes[2]))
  })
  reactive(paste(unlist(steps()),collapse='\n\n'))
}
model_sequence <- function(registry) {
  x <- registry$glm
  a <- x$sections
  x$title <- 'From Linear Models (LMs) to Generalized Linear Models (GLMs)'
  x$subtitle <- 'Additive and multiplicative changes in the mean'
  x$introduction <- 'Suppose an extra hour of observation adds two events on average. A linear model can describe that constant increase. If each hour instead multiplies the expected count by 1.5, a generalized linear model with a log link expresses that pattern directly.'
  x$objectives <- c('Identify the mean and error in a linear model','Recognize the distribution, predictor and link in a GLM','Compare additive and multiplicative effects on the same observations')
  x$sections <- list(
    '1 · Linear model (LM)'=rich(
      prose('Let Y be the observed response and x an explanatory variable. The conditional mean μ(x) is the average response we expect among observations with the same x. In a simple linear model that average follows a straight line.'),
      math_block(r"(\underbrace{Y_i}_{\text{observation}}=\underbrace{\beta_0+\beta_1 x_i}_{\text{mean}}+\underbrace{\varepsilon_i}_{\text{error}})"),
      prose('The intercept is the expected response at x = 0. The slope is the change in that expectation when x increases by one. The error is the departure of an observation from its expected value. For a mean of 2 + 2x, the expected values at x = 0, 1 and 2 are 2, 4 and 6. Each step adds two.'),
      prose('In the usual Gaussian model the error has conditional mean zero and constant variance σ². We estimate σ as well as the intercept and slope. Only the mean has a regression equation. A second estimated parameter need not mean a second predictor.'),
      tags$details(tags$summary('Least squares and the Gaussian error assumption'),a[['The LM is the starting point']])),
    '2 · Generalized linear model (GLM)'=rich(
      prose('The same straight line gives a mean of −2 at x = −2. That would be impossible for a count. A GLM keeps a linear predictor and uses a link function to connect it to the mean. A response distribution describes variation around that mean.'),
      math_block(r"(\eta_i=\beta_0+\beta_1x_i,\qquad g(\mu_i)=\eta_i,\qquad \mu_i=g^{-1}(\eta_i))"),
      prose('Read this from left to right when predicting. Calculate the predictor η, then undo the link g to get μ. With a normal response, constant variance and identity link g(μ) = μ, this gives the familiar Gaussian LM. The LM is a special case of the GLM.'),
      prose('For a binary observation, μ is a probability. The logit link gives η = log[μ/(1 − μ)]. A predictor of zero gives probability 0.5. For a Poisson count with the log link, that same zero gives a mean of 1. The link applies to the conditional mean, so an observed count of zero causes no log-of-zero problem.'),
      tags$details(tags$summary('The three components in general notation'),prose(a[['1 · A random component']]),a[['2 · A systematic component']],a[['3 · A link to the mean']])),
    '3 · Poisson GLM for counts'=rich(
      prose('Choose a Poisson distribution and a log link. The conditional mean must be positive, so exponentiate the predictor to return to the count scale.'),
      math_block(r"(\log\mu=\log 2+x\log 1.5\quad\Longrightarrow\quad\mu=2(1.5)^x)"),
      prose('At x = 0, 1 and 2 the expected counts are 2, 3 and 4.5. Each step multiplies the mean by 1.5. A fractional mean is possible even though each observed count is an integer.'),
      tags$details(tags$summary('The exponential family and the canonical log link'),a[['The exponential-family foundation']],a[[bridges$glm$title]])),
    '4 · LM and Poisson GLM on the same data'=rich(
      prose('Return to the annual discoveries from Chapter 2. For a 30-year interval, x increases by three. The LM adds three times its slope. The Poisson GLM multiplies the mean by the exponential of three times its slope.'),
      math_block(r"(\mu_{LM}(x+3)-\mu_{LM}(x)=3\beta_1,\qquad \frac{\mu_{GLM}(x+3)}{\mu_{GLM}(x)}=e^{3\gamma_1})"),
      prose('Here β₁ and γ₁ are the slopes estimated separately by lm() and glm(). In Explore, check both expressions for 1870 to 1900 and 1900 to 1930.')),
    '5 · Checking the Poisson assumptions'=rich(render_lesson_section(a[['Assumptions matter']]),render_lesson_section(a[['Conditional variation comes first']]),
      prose('Both models above use one straight-line predictor. Chapter 4 changes the shape of that predictor while keeping the Poisson distribution and log link.')),
    'Review question'=a[['Review question']])
  x$teaching_section_names <- names(x$sections)
  x$code <- trend_script('glm')
  registry$glm <- x

  x <- registry$gam_foundations
  a <- x$sections
  x$prerequisites <- registry$glm$title
  x$title <- 'From GLMs to Generalized Additive Models (GAMs)'
  x$subtitle <- 'A smooth effect allows the slope to change.'
  x$introduction <- 'A historical count might rise for several decades and then fall. The Poisson model in Chapter 3 has one slope for the entire period. A generalized additive model (GAM) can learn where the trend changes direction while still predicting positive means.'
  x$objectives <- c('Locate the smooth term in a GAM','Compare a GLM and a GAM with the same response distribution and link','Explain how a smoothing penalty controls flexibility')
  x$sections <- list(
    '1 · The GLM starting point'=rich(
      prose('Return to the yearly discoveries data. The response Y is a count, μ is its expected value and x measures time in decades. A Poisson generalized linear model (GLM) with one linear time term gives'),
      math_block(r"(\log\mu(x)=\beta_0+\underbrace{\beta_1x}_{\text{linear effect}})"),
      prose('Every decade adds the same β₁ to the log mean. On the count scale each decade multiplies the mean by the same factor. An exponential curve can bend, but this specification cannot change direction.'),
      tags$details(tags$summary('Curvature from the inverse link'),a[[bridges$gam_foundations$title]])),
    '2 · Generalized additive model (GAM)'=rich(
      prose('Replace the term β₁x with a smooth function f(x). We keep the Poisson distribution and the log link. The fitted function now determines how the effect of a decade varies across the record.'),
      math_block(r"(\log\mu(x)=\beta_0+\underbrace{f(x)}_{\text{smooth effect}})"),
      prose('If f rises by 0.2 over one decade, the mean multiplies by exp(0.2) ≈ 1.22. If it falls by 0.3 over the next decade, the mean multiplies by exp(−0.3) ≈ 0.74. One fitted curve can describe both changes.')),
    '3 · Additive effects with several predictors'=rich(
      prose('The word additive describes how effects combine on the predictor scale. In a study with age and temperature, each variable can have its own smooth function.'),
      math_block(r"(g(\mu)=\beta_0+f_1(\mathrm{age})+f_2(\mathrm{temperature}))"),
      prose('Hold temperature fixed and compare two ages. The temperature contribution cancels when subtracting the predictors. If the effect of age itself depends on temperature, this additive specification needs an interaction.')),
    '4 · Estimating the smooth and controlling flexibility'=rich(
      prose('A basis function is a building block for a curve. The model estimates how much of each building block to use. A penalty makes rapid turns costly so the curve need not chase every unusual observation.'),
      prose('For a concrete example, suppose a fitted curve changes slope after x = 1. The function max(0, x − 1) is zero until that point and then grows linearly. Adding a multiple of this function to a line makes a simple linear spline.'),
      math_block(r"(f(x)=0.3x-0.5\max(0,x-1))"),
      prose('The slope is 0.3 before the join and −0.2 after it. At x = 0, 1 and 2 the contributions are 0, 0.3 and 0.1. This example has a visible corner. Cubic splines can join pieces with continuous first and second derivatives.'),
      a[['Basis Functions and Smoothing Penalties']],
      tags$details(tags$summary('Basis coefficients and the penalized likelihood'),
        prose('The first expression builds a smooth from basis functions. In the second, the penalty subtracts a cost for roughness from the log likelihood. This is a penalized spline formulation. In the next example, df = 4 sets a target for the effective degrees of freedom of the smooth fitted by backfitting.'),
        a[['Mathematical formulation']],render_lesson_section(a[['Application and interpretation']]),a[['Numerical example']],
        tags$details(tags$summary('Optional R example · compare two spline penalties'),r_example_block(x$code))),
      render_lesson_section(a[['Diagnostics and limitations']])),
    '5 · Poisson GLM and GAM on the same data'=rich(
      prose('In R the model formula changes from count ~ x to count ~ s(x, df = 4). The s() term requests a smooth. The VGAM package fits this single-predictor GAM with vgam() and poissonff().'),
      prose('In Explore, compare the sign of each change in the fitted mean before and after 1900. If the direction changes, a single linear time effect on the log scale cannot describe both intervals.')),
    'Review question'=a[['Review question']])
  x$teaching_section_names <- names(x$sections)
  x$code <- trend_script('gam_foundations')
  x$coverage <- 'Interactive lesson'
  registry$gam_foundations <- x
  registry$likelihood$prerequisites <- x$title
  registry
}
