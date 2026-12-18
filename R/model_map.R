# Introduce the model map in Chapter 1 and compare fitted models in Chapter 14.
model_lessons <- c(glm='GLM',gam_foundations='GAM',vglm_framework='VGLM',smooth='VGAM')
model_names <- c(LM='Linear model',GLM='Generalized linear model',GAM='Generalized additive model',
                 VGLM='Vector generalized linear model',VGAM='Vector generalized additive model')
model_script <- 'examples/five-models.R'

intro_examples <- list(
  LM=c('A linear mean and constant variance',
    'In the classical Gaussian linear model, outcomes at each set of predictor values follow a normal distribution. The mean is linear in the coefficients, and the variance is constant.',
    'A straight line could describe how average waiting time rises with demand. The model assumes the same spread around that line on quiet and busy days.'),
  GLM=c('A choice of distribution and link',
    'A GLM models the mean through a link function. The chosen family specifies how the variance relates to the mean, sometimes with an additional dispersion parameter held constant across observations.',
    'For a Poisson count, the variance equals the mean. If expected demand rises from two to four requests, the variance rises from two to four as well.'),
  GAM=c('A smooth relationship for the mean',
    'A GAM can replace a constant slope on the link scale with a smooth curve. In a single-equation GAM, the response family still determines how variance relates to the mean.',
    'A Poisson GAM can capture high demand on both cold and hot days. At two temperatures with the same expected demand, it predicts the same variance.'),
  VGLM=c('Separate equations for different parameters',
    'A VGLM can give several distribution parameters their own linear predictors. In a negative binomial model, one equation can describe the mean and another the size parameter. Together they determine the variance.',
    'Two days can both have expected demand of two requests. With size four the variance is three, while with size one it is six. The second equation can explain this difference.'),
  VGAM=c('Smooth effects in several equations',
    'A VGAM allows each linked parameter to have its own smooth relationship with the predictors. The chosen distribution still connects those parameters to the variance.',
    'Mean demand might rise on both cold and hot days, while the negative binomial size drops sharply only in extreme heat. A VGAM can learn both shapes.'))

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
  keys <- names(model_names)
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
        p('Start with the LM and follow the arrows. From the GLM, the left branch adds equations for other parameters. The right branch leads to a ',first_use('GAM'),', which allows smooth effects. A VGAM combines both ideas.'),
        radioButtons('intro_model','Select a model to compare its assumptions',width='100%',
          choiceNames=lapply(keys,function(k)tagList(strong(k),span(model_names[[k]]))),
          choiceValues=as.list(keys),selected='LM'),
        div(class='callout',role='status',`aria-atomic`='true',uiOutput('intro_example')),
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
      p('In a classical Gaussian ',strong('linear model (',span(class='cover-acronym','LM'),')'),', the average response can change with the predictors while the spread stays constant. A ',strong('generalized linear model (',span(class='cover-acronym','GLM'),')'),' lets us choose other distributions for outcomes such as counts or binary responses.'),
      p('But two groups with the same mean can differ in how much their outcomes vary. A ',strong('vector generalized linear model (',span(class='cover-acronym','VGLM'),')'),' can use separate equations to describe how predictors relate to the mean and dispersion. When those relationships are nonlinear, a ',strong('vector generalized additive model (',span(class='cover-acronym','VGAM'),')'),' can estimate a different smooth curve for each.'),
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
      p('Start with the question in each lesson. In Explore, predict what will happen before changing a control. In Application, examine the data, run the analysis and compare the fitted results with your prediction. Open the downloaded script in RStudio. Run each expression from the top with Ctrl+Enter or Cmd+Enter. Lines starting with # are comments. After an assignment with <-, type the object name to inspect it.'),
      p('Open Prerequisites for related lessons, or find Mathematical Foundations in the menu. Use the exercises to check your reasoning. Your answers and progress are saved in this browser on this device. Clearing site data removes them.')),
    h2(id='routes','Choose your learning path'),
    x$sections[['Explore the course']],path_ui('orientation'),
    tags$details(id='check',class='ex-section cover-practice',
      tags$summary('Optional review questions'),uiOutput('course_exercise')))
}

add_model_review <- function(registry) {
  prior <- names(model_lessons)
  review <- list(id='model_review',title='Comparing LM, GLM, GAM, VGLM and VGAM',
    subtitle='What changes when we move from a linear model to a VGAM?',
    introduction='A curved relationship and a changing spread are two different features of data. A model can capture one and miss the other. The five frameworks in this chapter give us different ways to address them. We will compare the assumptions behind each framework and trace how those assumptions shape its predictions.',
    objectives=c('Choose a framework from the response distribution, the parameters of interest and the shape of the effects','Distinguish curvature caused by a link from curvature learned from data','Explain why models with similar fitted means can give different probabilities of exceeding a threshold'),
    time='35–45 min',coverage='Interactive analysis',part=registry$penalized$part,
    prerequisite_ids=prior,prerequisites=paste(vapply(registry[prior],chapter_display_title,character(1)),collapse=', '),
    terms=names(model_names),source=1L,slide_pages='3:9',book_ref='Yee (2015), Chapters 3 and 4',
    help='uninormal',lab='none',code=paste(readLines(file.path('www',model_script),warn=FALSE),collapse='\n'),
    question='Which model can fit separate smooth effects of x on both the mean and the log standard deviation?',
    choices=c('A Gaussian LM with constant SD','A VGAM with two unrestricted smooths','A GLM with one log mean predictor'),
    answer=2L,explanation='A vector of predictors lets the two parameters vary. Separate smooths let their effects have different shapes.')
  registry <- append(registry,list(model_review=review),after=match('penalized',names(registry)))
  theory <- model_review_theory()
  application <- model_review_sections(registry)
  registry$model_review$sections <- c(theory,application)
  registry$model_review$worked_sections <- names(application)
  registry$model_review$stages <- setNames(as.list(names(theory)),names(theory))
  registry$orientation$sections[['Explore the course']] <- course_overview(registry)
  registry
}

# Keep the columns in the same order as the fitted curves and results.
model_capabilities <- list(
  'Non-Gaussian response families'=c('GLM','GAM','VGLM','VGAM'),
  'Links other than the identity'=c('GLM','GAM','VGLM','VGAM'),
  'Variance can depend on the mean through the family'=c('GLM','GAM','VGLM','VGAM'),
  'Smooth effect on the linked mean'=c('GAM','VGAM'),
  'Separate predictor for scale or dispersion'=c('VGLM','VGAM'),
  'Smooth effects on multiple parameters'='VGAM')

capability_table <- function() {
  keys <- names(model_names)
  group <- function(label)tags$tr(tags$th(scope='rowgroup',colspan=length(keys)+1,class='cap-group',label))
  fit_row <- function(label,values)tags$tr(tags$th(scope='row',label),
    lapply(values,function(value)tags$td(value)))
  div(class='cap-scroll',role='region',tabindex='0',`aria-label`='Comparison of regression frameworks',
    tags$table(class='cap-table',
      tags$thead(tags$tr(tags$th(scope='col','Model feature'),
        lapply(keys,function(k)tags$th(scope='col',title=model_names[[k]],k)))),
      tags$tbody(class='cap-options',
        group('What each framework allows'),
        lapply(names(model_capabilities),function(feature){
          tags$tr(tags$th(scope='row',feature),lapply(keys,function(k){
            yes <- k %in% model_capabilities[[feature]]
            tags$td(span(`aria-hidden`='true',if(yes)'✓' else '—'),
              span(class='visually-hidden',if(yes)'Yes' else 'No'))
          }))
        })),
      tags$tbody(class='cap-fits',
        group('What we fit here · Gaussian response throughout'),
        fit_row('Link for the mean',c('Identity',rep('Log',4))),
        fit_row('Effect of x on the linked mean',c('Linear','Linear','Smooth','Linear','Smooth')),
        fit_row('Log standard deviation',c(rep('Constant',3),'Linear','Smooth')))))
}

dispersion_illustration <- function() {
  tags$details(class='explore-review dispersion-example',
    tags$summary('Mathematical illustration · Mean and dispersion'),
    p('Let Y be a count and x an explanatory variable. Write μ for the mean count at a given x. In a ',strong('Poisson GLM'),', one equation fixes both the mean and the variance.'),
    math_block(r"(\begin{aligned}\log\mu&=\beta_0+\beta_1 x\\ \operatorname{Var}(Y\mid x)&=\mu\end{aligned})"),
    p('A ',strong('negative binomial VGLM'),' can give the mean and the size parameter k separate equations. Smaller values of k imply more variation at a fixed mean.'),
    math_block(r"(\begin{aligned}\log\mu&=\beta_{10}+\beta_{11}x\\ \log k&=\beta_{20}+\beta_{21}x\\ \operatorname{Var}(Y\mid x)&=\mu+\frac{\mu^2}{k}\end{aligned})"),
    p('For example, at a mean of 2 the Poisson variance is 2. The negative binomial variance is 3 when k is 4 and rises to 6 when k is 1. Giving k its own slope lets this spread change with x even when the mean stays at 2.'),
    p('The ',a('VGAM negative binomial family',href='https://search.r-project.org/CRAN/refmans/VGAM/html/negbinomial.html',target='_blank',rel='noopener'),' estimates a constant size by default. To model changes in size, allow predictors in the second equation.'),
    p('In a ',strong('VGAM'),', two smooth functions can describe different responses to x.'),
    math_block(r"(\begin{aligned}\log\mu&=\beta_{10}+f_1(x)\\ \log k&=\beta_{20}+f_2(x)\end{aligned})"),
    p('For instance, the mean might rise at both ends of the observed range while the spread increases mainly at the upper end.'))
}

map_colours <- c(LM='#225c9b',GLM='#b34c0d',GAM='#007459',VGLM='#7943a2',VGAM='#ad2557')
map_styles <- c(LM='solid',GLM='44',GAM='13',VGLM='1343',VGAM='73')

model_review_theory <- function() {
  list(
    'The distribution, the link and the predictor'=tagList(
      p('Let Y be the response and x an explanatory variable. For each value of x, a probability distribution describes the outcomes we might observe. A regression equation connects x to a feature of that distribution, such as its mean.'),
      p('A ',strong('link function'),' puts a parameter on the scale of a regression equation. For example, a log link lets us describe a positive mean using a predictor that can take any real value. For M equations, write'),
      math_block(r"(g_j(\theta_j(x))=\eta_j(x),\quad j=1,\ldots,M)"),
      p('Here ',math_inline('\\theta_j'),' is parameter j, ',math_inline('g_j'),' its link and ',math_inline('\\eta_j'),' its predictor. The inverse link recovers the parameter. This notation covers the mean and scale models below. More generally, a predictor may describe a contrast such as the log odds of one category relative to another.'),
      p('Count equations separately from explanatory variables. Ten variables can contribute to a single equation for the mean. Conversely, one variable can enter two equations, one for the mean and one for the spread.'),
      h3('Comparing the five frameworks'),
      p('The upper rows show which features are available (✓) or excluded (—) in the formulations studied here. We use the classical Gaussian LM with constant variance and the single-mean-equation forms of GLM and GAM. The lower rows show the specific choices used in the derivations and R analysis.'),
      capability_table(),
      p(strong('Why does the GLM column allow changing variance? '),'In a Poisson GLM, the variance equals the mean. In the Gaussian GLM below, the variance stays constant even when the mean changes. The family determines this relationship. A separate equation for dispersion gives us another way to model variation.'),
      p('Read the lower rows from the GLM column. Moving to GAM changes the shape of the mean predictor. Moving to VGLM gives the spread its own slope. VGAM lets both predictors be smooth. To isolate these choices, assume independent observations with the same conditional family throughout.'),
      math_block(r"(Y_i\mid x_i\sim N(\mu_i,\sigma_i^2))"),
      p('The conditional mean is μ and the conditional variance is σ². We model log σ to keep the standard deviation positive. A constant log σ means that one standard deviation is estimated for all values of x.')),
    'LM and GLM · What changes with the link?'=tagList(
      p('A Gaussian GLM with the identity link gives the classical LM. To see what changing the link alone does, keep the variance constant and switch to a log link for a positive mean. In each equation a is the intercept and b is the slope on the link scale. Their fitted values can differ between models.'),
      math_block(r"(\begin{aligned}\text{LM: }\mu(x)&=a+bx\\ \text{GLM: }\mu(x)&=\exp(a+bx)\end{aligned})"),
      p('Increase x by one unit. In the LM the mean changes by b units. In the GLM we can divide the new mean by the old one.'),
      math_block(r"(\frac{\mu(x+1)}{\mu(x)}=\frac{e^{a+b(x+1)}}{e^{a+bx}}=e^b)"),
      p('For a log-scale slope of −0.2, the ratio is about 0.819. A mean of 5 falls to 4.09, while a mean of 3 falls to 2.46. The proportional change is identical. The absolute changes differ, so the curve bends on the response scale.'),
      p('A link transforms a parameter. For positive observations, fitting an LM to log Y targets the conditional mean of log Y. Exponentiating that fitted mean generally gives a different answer. For example, averaging log outcomes and exponentiating gives a geometric mean, while a log link models the logarithm of the arithmetic mean.')),
    'GLM and GAM · Where does curvature come from?'=tagList(
      p('A log link with a single linear term in x forces the proportional change to be the same everywhere. A generalized additive model estimates a smooth function f from the data.'),
      math_block(r"(\begin{aligned}\log\mu(x)&=a+f(x)\\ \frac{\mu(x+1)}{\mu(x)}&=e^{f(x+1)-f(x)}\end{aligned})"),
      p('The ratio can now depend on where the interval starts. Increasing x from zero to one might reduce the mean sharply, while increasing it from one to two might make little difference. A smooth can also change direction. With f(x) = bx we recover the linear predictor.'),
      p('A polynomial such as a + bx + cx² is also linear in its coefficients. Its degree is chosen in advance. A spline uses several basis functions and controls their combined flexibility. Too little flexibility can hide a change in slope. Too much can turn random fluctuations into apparent structure.'),
      p('The Gaussian GAM in this example still estimates a single standard deviation. A better fit to the mean cannot by itself describe systematic changes in the remaining spread.')),
    'GLM and VGLM · Which parameters vary?'=tagList(
      p('Return to the log-mean GLM. Keep its linear predictor and add a second equation for log standard deviation, with intercept c and slope d. The vector in VGLM refers to the predictors. Each observation still has one response.'),
      math_block(r"(\begin{pmatrix}\log\mu_i\\ \log\sigma_i\end{pmatrix}=\begin{pmatrix}a\\c\end{pmatrix}+x_i\begin{pmatrix}b\\d\end{pmatrix})"),
      p('A one-unit increase in x multiplies the mean by exp(b), the standard deviation by exp(d) and the variance by exp(2d). If d = 0.3, the standard deviation increases by about 35% and the variance by about 82%.'),
      p('A constraint matrix H determines which predictors include the effect of x. With a single free slope b, the first matrix assigns it to the mean only. The identity matrix allows two free slopes.'),
      math_block(r"(H_{\text{mean}}=\begin{pmatrix}1\\0\end{pmatrix},\quad H_{\text{both}}=\begin{pmatrix}1&0\\0&1\end{pmatrix})"),
      p('Setting d to zero leaves c free, so the common standard deviation is estimated. This recovers the Gaussian log-mean GLM specification. The two equations use the same observations and their coefficients are fitted jointly.'),
      dispersion_illustration()),
    'From GAM and VGLM to VGAM'=tagList(
      p('The two extensions address different restrictions. A GAM can relax the shape of the mean. A VGLM can relax the assumption of constant spread. A VGAM allows the effects of x in both equations to be smooth.'),
      math_block(r"(\begin{aligned}\log\mu_i&=a+f(x_i)\\ \log\sigma_i&=c+h(x_i)\end{aligned})"),
      p('Set h to zero to recover the constant-spread GAM. Set f(x) = bx and h(x) = dx to recover the VGLM. With f(x) = bx and h(x) = 0 we recover the log-mean GLM. The identity-link LM uses a different link. These relationships hold for the specifications shown here.'),
      p('Why can changing the spread equation also change the fitted mean? Consider one observation’s contribution to the Gaussian negative log-likelihood, omitting a constant.'),
      math_block(r"(-\ell_i=\log\sigma_i+\frac{(y_i-\mu_i)^2}{2\sigma_i^2})"),
      p('With constant σ, minimizing over the mean coefficients reduces to minimizing squared errors. With varying σ, the same residual contributes one quarter as much to the squared-error term if the fitted standard deviation doubles. The log term limits the benefit of inflating σ. The mean fit therefore gives greater weight to observations in regions with smaller spread.'),
      p('Smoothing also controls complexity. Choose the amount of flexibility using scientific knowledge, residual patterns and validation on new observations. An improved fit to the training data alone cannot establish that a more flexible model predicts better.')),
    'From fitted parameters to a probability'=tagList(
      p('A fitted mean answers a question about the centre of the distribution. To predict whether a new observation exceeds a threshold t, we also need its spread. Under the Gaussian model we standardize t and use the standard normal cumulative distribution function Φ.'),
      math_block(r"(P(Y>t\mid x)=1-\Phi\!\left(\frac{t-\mu(x)}{\sigma(x)}\right))"),
      p('Suppose the threshold is one standard deviation above the mean. The upper tail contains about 15.9% of the probability. Double the standard deviation while holding the mean and threshold fixed. The threshold is now only half a standard deviation above the mean, so the probability rises to 30.9%.'),
      p('The direction of the change depends on the location of the threshold. If it lies below the mean, increasing the spread lowers the exceedance probability toward one half. If it equals the mean, the probability is exactly one half for every positive standard deviation.'),
      p('In Application, use the same five specifications to predict a threshold crossing. Check whether differences in risk come from a change in the fitted mean, the spread or both.')))
}

model_review_sections <- function(registry) {
  keys <- names(model_names)
  chunks <- strsplit(registry$model_review$code,'\n# ---- [A-Za-z]+\n')[[1]]
  stopifnot(length(chunks)==5L)
  code <- function(i)r_example_block(trimws(chunks[[i]]))
  list('A quality check for a drying process'=tagList(
    p('A producer dries a powdered ingredient in batches. Each batch must contain at most 4% moisture. Two models predict average moisture near 3.5% at the same temperature. Will they agree on how often a batch fails the quality check?'),
    p('The response Y is the moisture percentage of one batch. Our target is the probability that Y exceeds 4% at a specified drying temperature. We fit all five models to the same 600 simulated batches so that differences in the predictions come from the modelling choices.'),
    math_block(r"(x=\frac{T-80}{10})"),
    p('We centre temperature T at 80°C and measure changes in units of 10°C. At 85°C, x is 0.5. This gives the intercept a useful interpretation at the centre of the observed range.')),
    'Simulate moisture measurements'=tagList(
    p('Each row represents one independent batch. Temperature ranges from 70°C to 90°C. We generate moisture y as a percentage with a curved mean and changing spread. Knowing the generating process lets us see what each fitted model can miss.'),
    tags$a(href=model_script,download='five-models.R',class='btn btn-outline-primary','Download complete R script'),
    code(1),
    p('At 80°C, x is zero. The generating mean is exp(1.4), about 4.06%, and the standard deviation is exp(−0.9), about 0.41 percentage points. The fitted models see only x and y.')),
    'Fit the five models in R'=tagList(
    p('Use lm() and glm() from R for the first two fits. The VGAM family uninormal() supplies a Gaussian mean and standard deviation. Its default link for the standard deviation is logarithmic. We explicitly choose a log link for the mean.'),
    code(2),
    p('Match the last three calls to the lower rows of the Theory table. The formula y ~ x gives a straight line on the link scale. The term s(x, df = 4) estimates a smooth with controlled flexibility. The same log link is used for the mean in all three calls.'),
    p('With zero = "sd", temperature has zero effect on log standard deviation. The intercept is still estimated. This makes the first vgam() call a GAM. With zero = NULL, both equations receive the temperature term. The vglm() call fits two linear predictors and the last vgam() call fits two smooths.')),
    'Recover the mean, spread and risk'=tagList(
    p('Predict at the same temperatures for all five models. For the LM the mean is already on the response scale. For the other four models, exponentiate the log mean. The three VGAM package fits also return log standard deviation in the second column.'),
    code(3),
    p('The LM and GLM each return one prediction per row. For each fit separately, take the square root of the mean squared residual, using the Gaussian maximum likelihood divisor n. This gives one constant standard deviation per model. The upper tail from pnorm() is the probability that one batch exceeds 4%.'),
    code(4),
    p('The script prints probabilities as proportions. For example, 0.164 corresponds to 16.4% in the results table.')),
    'Fitted curves and predictions'=tagList(
    p('Start at 85°C. Use the legend to leave only GAM and VGAM visible. Their mean curves nearly coincide there. Switch to standard deviation, then to the chance above 4%. Which model predicts more failed batches?'),
    div(class='lab-controls',
      selectInput('map_view','Show',c('Mean moisture'='mean','Standard deviation'='sd','Distribution at one temperature'='density','Chance above 4%'='above4')),
      sliderInput('map_temp','Temperature (°C)',70,90,85,step=1)),
    checkboxGroupInput('map_lines','Visible models',width='100%',inline=TRUE,
      choiceNames=lapply(keys,function(k)tagList(span(class='curve-key',style=paste0('background:',map_colours[k]),`aria-hidden`='true'),k)),
      choiceValues=as.list(keys),selected=keys),
    actionButton('map-all','Show all models',class='math-link'),
    plotOutput('map_plot',height='345px'),
    div(role='status',textOutput('map_reading')),
    div(class='table-wrap',tableOutput('map_values')),
    tags$details(class='explore-review',tags$summary('Draw the mean, spread and risk curves in R'),code(5))
    ),'Interpreting the predictions'=tagList(
    p('At 85°C, the GAM estimates a mean of 3.49% and a standard deviation of 0.53 percentage points. The VGAM gives 3.51% and 0.62 points. Using the unrounded estimates, the 4% limit lies 0.98 standard deviations above the GAM mean and 0.79 above the VGAM mean. The predicted failure rates are 16.4% and 21.4%, a difference of five percentage points.'),
    p('At 75°C both means are about 4.99%, already above the limit. The VGAM now estimates a narrower spread, putting about 99.9% of batches above the limit compared with 97.1% for the GAM. Switch to the distribution view to see why the small area below 4% matters.'),
    p('Select Show all models to see all five rows. Compare LM with GLM to isolate the link choice, GLM with GAM to investigate curvature and GLM with VGLM to investigate changing spread. Compare GAM with VGAM to see what a smooth spread equation adds. The smallest predicted failure rate does not identify the most accurate model.'),
    p('These probabilities describe individual batches and treat the fitted parameters as known. To assess the predictions, compare observed and predicted exceedance rates on new batches across temperatures.'),
    p('Moisture is bounded. A Gaussian approximation may be adequate well inside the bounds, but it assigns some probability to impossible values. Chapter 6 introduces beta regression for fractions strictly between zero and one.'),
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

model_map_server <- function(input,output,session) {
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
  output$intro_example <- renderUI({
    k <- req(input$intro_model)
    req(k %in% names(intro_examples))
    entry <- intro_examples[[k]]
    tagList(strong(paste(k,'·',entry[1])),p(entry[2]),p(strong('Example. '),entry[3]))
  })
  fits <- reactive(fit_model_map())
  observeEvent(input[['map-all']],{
    updateCheckboxGroupInput(session,'map_lines',selected=names(model_names))
  },ignoreInit=TRUE)
  visible <- reactive(intersect(names(model_names),input$map_lines))
  selected <- reactive({
    r <- fits()
    i <- match(req(input$map_temp),r$temperature)
    req(!is.na(i))
    do.call(rbind,lapply(r$curves,function(z)z[i,]))
  })
  output$map_values <- renderTable({
    keys <- visible()
    if(!length(keys))return(NULL)
    z <- selected()[keys,,drop=FALSE]
    data.frame(Model=keys,'Mean (%)'=z$mean,'SD (points)'=z$sd,
      'Above 4%'=sprintf('%.2f%%',100*z$above4),check.names=FALSE)
  },digits=3,rownames=FALSE)
  output$map_reading <- renderText({
    if(!length(visible())) return('Select a model in the legend or choose Show all models.')
    hint <- switch(req(input$map_view),
      mean='Dots show the observed batches. The vertical line marks the selected temperature.',
      sd='A horizontal line means constant spread across temperatures.',
      density='The area under each curve to the right of 4% is its exceedance probability.',
      above4='Each curve gives the estimated probability of exceeding the moisture limit.')
    sprintf('%s The table gives predictions at %d°C.',hint,input$map_temp)
  })
  output$map_plot <- renderPlot({
    keys <- visible()
    if(!length(keys))return(NULL)
    r <- fits()
    v <- req(input$map_view)
    par(mar=c(4.3,4.5,1,1),mgp=c(2.7,.8,0),bty='l')
    if(v=='density'){
      z <- selected()
      x <- seq(min(4,z$mean-4*z$sd),max(4,z$mean+4*z$sd),length.out=501)
      y <- sapply(names(model_names),function(k)dnorm(x,z[k,'mean'],z[k,'sd']))
      matplot(x,y,type='n',xlab='Moisture (%)',ylab='Probability density',ylim=c(0,max(y)*1.08))
      for(k in keys)polygon(c(4,x[x>=4],max(x)),c(0,y[x>=4,k],0),col=adjustcolor(map_colours[k],.12),border=NA)
      abline(v=4,lty=3)
    } else {
      x <- r$temperature
      y <- sapply(r$curves,function(curve)curve[[v]])
      if(v=='above4')y <- 100*y
      top <- max(y,if(v=='mean')r$d$y)
      matplot(x,y,type='n',xlab='Temperature (°C)',ylab=switch(v,mean='Mean moisture (%)',sd='SD (percentage points)',above4='Chance above 4% (%)'),ylim=c(0,top*1.08))
      if(v=='mean')points(r$d$temperature,r$d$y,col='#63748144',pch=16,cex=.7)
      abline(v=input$map_temp,lty=3)
      points(rep(input$map_temp,length(keys)),y[x==input$map_temp,keys],col=map_colours[keys],pch=16)
    }
    matlines(x,y[,keys,drop=FALSE],lty=map_styles[keys],col=map_colours[keys],lwd=2.5)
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
# zero = 2 holds precision constant. Compare the second slope across fits.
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
    sprintf('# lower.tail = FALSE returns the probability above the threshold.\npbeta(0.40, shape1 = %.2f, shape2 = %.2f, lower.tail = FALSE)',s[1],s[2])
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
