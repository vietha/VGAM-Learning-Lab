# Use the same observations and time units in both comparisons.
comparison_script <- function(gam) {
  paste(c(if(gam)'library(VGAM)',
    'd <- data.frame(year = as.numeric(time(discoveries)),',
    '                count = as.numeric(discoveries))',
    'd$x <- (d$year - 1900) / 10',
    if(!gam)'linear <- lm(count ~ x, data = d)',
    'generalized <- glm(count ~ x, family = poisson(link = "log"), data = d)',
    if(gam)'additive <- vgam(count ~ s(x, df = 4), family = poissonff(), data = d)',
    if(gam)'models <- list(GLM = generalized, GAM = additive)' else 'models <- list(LM = linear, GLM = generalized)',
    'means <- sapply(models, function(m) as.numeric(predict(m, newdata = d, type = "response")))',
    'print(cbind(year = d$year, means)[d$year %in% c(1870,1900,1930), ])',
    'plot(d$year, d$count, xlab = "Year", ylab = "Annual count", col = "grey65")',
    'matlines(d$year, means, col = c("#245797","#14654c"), lty = c(2,1), lwd = 2)',
    'legend("topright", colnames(means), col = c("#245797","#14654c"), lty = c(2,1), lwd = 2)'),collapse='\n')
}
model_comparison <- function(gam) {
  rich(prose('R’s discoveries series records annual counts of notable inventions and scientific discoveries from 1860 to 1959. Both models use the same 100 observations. The variable x measures decades from 1900, so x = 0 represents 1900.'),
    selectInput('trend_view','Compare fitted means',c('Both models','First model only','Second model only') |>
      setNames(if(gam)c('GLM and GAM','GLM only','GAM only') else c('LM and GLM','LM only','GLM only'))),
    plotOutput('trend_plot',height='340px'),
    div(class='table-wrap',tableOutput('trend_table')),
    prose(if(gam)'The straight log-mean trend can only rise, fall or stay level. The fitted smooth rises toward 1900 and then falls. Compare the fitted means in the table to see the change in direction.'
      else 'The two lines nearly overlap here. Look at the equal 30-year intervals in the table. The LM gives equal differences before rounding. The Poisson GLM gives equal ratios.'),
    prose('These are descriptive fits. Changes in how discoveries were recorded and dependence between nearby years limit what we can infer about historical trends.'),
    prose(if(gam)'Open View R code in Exercises to reproduce this comparison.' else 'Open View R code in Explore to reproduce this comparison.'))
}
trend_server <- function(input,output,current) {
  trends <- reactive({
    id <- current()$id
    req(id %in% c('glm','gam_foundations'))
    # Evaluate only the fixed data preparation and fitting statements.
    code <- strsplit(comparison_script(id=='gam_foundations'),'\n',fixed=TRUE)[[1]]
    env <- new.env(parent=globalenv())
    eval(parse(text=code[seq_len(which(startsWith(code,'means <-')))]),env)
    list(data=env$d,means=env$means)
  })
  output$trend_plot <- renderPlot({
    t <- trends()
    keep <- switch(req(input$trend_view),'First model only'=1,'Second model only'=2,1:2)
    cols <- c('#245797','#14654c')[keep]
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    plot(t$data$year,t$data$count,xlab='Year',ylab='Annual count',col='grey65')
    matlines(t$data$year,t$means[,keep,drop=FALSE],lty=c(2,1)[keep],col=cols,lwd=2.5)
    legend('topright',colnames(t$means)[keep],col=cols,lty=c(2,1)[keep],lwd=2,bg='white')
  })
  output$trend_table <- renderTable({
    t <- trends()
    data.frame(Year=as.character(t$data$year),t$means)[t$data$year %in% c(1870,1900,1930),]
  },digits=2)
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
    '4 · LM and Poisson GLM on the same data'=model_comparison(FALSE),
    '5 · Checking the Poisson assumptions'=rich(render_lesson_section(a[['Assumptions matter']]),render_lesson_section(a[['Conditional variation comes first']]),
      prose('Both models above use one straight-line predictor. Chapter 4 changes the shape of that predictor while keeping the Poisson distribution and log link.')),
    'Review question'=a[['Review question']])
  x$teaching_section_names <- names(x$sections)
  x$code <- comparison_script(FALSE)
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
    '4 · Poisson GLM and GAM on the same data'=rich(
      prose('In R the model formula changes from count ~ x to count ~ s(x, df = 4). The s() term requests a smooth. The VGAM package fits this single-predictor GAM with vgam() and poissonff().'),
      model_comparison(TRUE)),
    '5 · Estimating the smooth and controlling flexibility'=rich(
      prose('A basis function is a building block for a curve. The model estimates how much of each building block to use. A penalty makes rapid turns costly so the curve need not chase every unusual observation.'),
      prose('For a concrete example, suppose a fitted curve changes slope after x = 1. The function max(0, x − 1) is zero until that point and then grows linearly. Adding a multiple of this function to a line makes a simple linear spline.'),
      math_block(r"(f(x)=0.3x-0.5\max(0,x-1))"),
      prose('The slope is 0.3 before the join and −0.2 after it. At x = 0, 1 and 2 the contributions are 0, 0.3 and 0.1. This example has a visible corner. Cubic splines can join pieces with continuous first and second derivatives.'),
      a[['Basis Functions and Smoothing Penalties']],
      tags$details(tags$summary('Basis coefficients and the penalized likelihood'),
        prose('The first expression builds a smooth from basis functions. In the second, the penalty subtracts a cost for roughness from the log likelihood. This is a penalized spline formulation. The s() example above uses a backfitting smoother with a specified degrees-of-freedom target.'),
        a[['Mathematical formulation']],render_lesson_section(a[['Application and interpretation']]),a[['Numerical example']]),
      render_lesson_section(a[['Diagnostics and limitations']])),
    'Review question'=a[['Review question']])
  x$teaching_section_names <- names(x$sections)
  x$code <- paste(comparison_script(TRUE),'# Separate illustration of a spline penalty',x$code,sep='\n\n')
  registry$gam_foundations <- x
  registry$likelihood$prerequisites <- x$title
  registry
}
