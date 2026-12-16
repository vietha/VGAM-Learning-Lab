# One definition registry for chapter introductions, first-use expansions and the glossary.
course_terms <- function() {
  term<-function(full,definition,acronym=TRUE)list(full=full,definition=definition,acronym=acronym)
  list(
    stationarity=term('stationarity','For weak stationarity, the mean and variance stay constant and covariance depends only on the distance between observations.',FALSE),
    innovation=term('innovation','The difference between a new observation and its expected value given the available past.',FALSE),
    covariance=term('covariance','The average product of two variables’ deviations from their respective means. A positive value indicates that they tend to move together.',FALSE),
    noise=term('white noise','A sequence with zero mean, constant finite variance and zero correlation across distinct times.',FALSE),
    unitroot=term('unit root','A root equal to one in the autoregressive polynomial. In a random walk, this lets shocks persist indefinitely.',FALSE),
    lag=term('lag','The number of time steps separating two observations.',FALSE),
    ACF=term('autocorrelation function','Correlation between a series and its lagged values at each time separation.'),
    PACF=term('partial autocorrelation function','Correlation at a lag after removing intermediate linear effects.'),
    AR=term('autoregression','A model that uses past response values to predict the present.'),
    MA=term('moving average','A weighted combination of current and past innovations.'),
    ARMAX=term('autoregressive moving average model with external predictors','Combines past responses, past innovations and explanatory variables.'),
    ARIMA=term('autoregressive integrated moving average model','Models dependence after differencing the series.'),
    ARIMAX=term('autoregressive integrated moving average model with external predictors','Includes explanatory variables alongside integrated time series dynamics.'),
    VAR=term('vector autoregression','A system in which each series can depend on past values of every series.'),
    ARCH=term('autoregressive conditional heteroskedasticity','Conditional variance responds to past squared innovations.'),
    GARCH=term('generalized autoregressive conditional heteroskedasticity','Adds lagged conditional variances to the variance equation.'),
    cointegration=term('cointegration','A stationary combination of individually integrated series.',FALSE),
    ECM=term('error correction model','Relates short-run changes to a lagged deviation from equilibrium.'),
    GAITD=term('generally altered, inflated, truncated and deflated','A regression framework that replaces, adds, excludes or subtracts probability at specified response values while preserving a valid probability distribution.'),
    VGAM=term('vector generalized additive model','A model with several linked predictors that may contain smooth additive effects. VGAM is also the name of the R package.'),
    VGLM=term('vector generalized linear model','A regression model linking distribution parameters or parameter functions to a vector of linear predictors.'),
    GLM=term('generalized linear model','A response distribution, linear predictor and link connecting the conditional mean to that predictor.'),
    GAM=term('generalized additive model','A generalized regression model with smooth additive covariate effects.'),
    LM=term('linear model','A model whose mean predictor is linear in its regression coefficients.'),
    'RR-VGLM'=term('reduced-rank vector generalized linear model','A VGLM whose coefficient structure is represented through a smaller number of estimated latent covariate combinations.'),
    'DRR-VGLM'=term('doubly constrained reduced-rank vector generalized linear model','A reduced-rank model with specified structure on both covariate weights and response loadings.'),
    RCIM=term('row–column interaction model','A model for matrix responses that separates row effects, column effects and an optional low-rank interaction.'),
    CQO=term('constrained quadratic ordination','A covariate-based latent-gradient model with quadratic response predictors, often used for species response curves.'),
    CAO=term('constrained additive ordination','A covariate-based latent-gradient model with smooth response functions.'),
    NB=term('negative binomial','A count family with a mean and size parameter; in the usual mean–size parameterization its variance is mean plus squared mean divided by size.'),
    NB2=term('type-2 negative binomial','The negative-binomial mean–variance form Var(Y)=μ+μ²/κ, with positive size κ.'),
    ZIP=term('zero-inflated Poisson','A mixture of a structural-zero component and a Poisson count component, which can also produce zeros.'),
    ZAP=term('zero-altered Poisson','A law with separately specified zero probability and a positive-Poisson conditional distribution for positive values.'),
    VFL=term('variance factorized loglinear','A model expressing conditional variance as a nominal variance times an interpretable factor with a loglinear component.'),
    GTE=term('generally truncated expansion','A count-model construction that expands the response lattice and excludes intervening values; support restrictions accompany the scale change.'),
    GT=term('generally truncated','A model that excludes a specified subset of the parent support and conditions on the remaining values.'),
    PMF=term('probability mass function','A function assigning probabilities to the possible values of a discrete response; these probabilities are nonnegative and sum to one.'),
    CDF=term('cumulative distribution function','The probability that a response is at or below a specified value.'),
    MLE=term('maximum likelihood estimate','A parameter value maximizing the likelihood of the observed data under the specified model.'),
    IRLS=term('iteratively reweighted least squares','An estimation algorithm that repeatedly updates working responses and weights from the current model fit.'),
    AIC=term('Akaike information criterion','A likelihood-based model-comparison measure combining goodness of fit with a parameter-count penalty; comparisons require compatible likelihoods and response data.'),
    BIC=term('Bayesian information criterion','A likelihood-based comparison criterion with a parameter penalty that also depends on sample size.'),
    SE=term('standard error','An estimate of the sampling variability of an estimated quantity under specified model and sampling assumptions.'),
    SD=term('standard deviation','The square root of a variance, expressed in the original measurement units.'),
    CI=term('confidence interval','An interval constructed by a procedure with stated repeated-sampling coverage under its assumptions.'),
    HDE=term('Hauck–Donner effect','A decrease in Wald evidence as an estimate moves farther from the null in a problematic parameter-space region.'),
    COPS=term('centre of the parameter space','A parameter-space centre defined through information geometry; observed and expected information can define different centres.'),
    COPSD=term('centre of the parameter space distance','The package-defined diagnostic distance used to assess proximity to problematic parameter-space regions.'),
    WSDM=term('Wald statistic derivative measure','A diagnostic constructed from signed-Wald derivatives and their root landmarks.'),
    MLM=term('multinomial logit model','A joint category-probability model using log ratios relative to a reference category.'),
    OLS=term('ordinary least squares','Estimation by minimizing the unweighted sum of squared residuals.'),
    AFT=term('accelerated failure time','An event-time model in which covariate effects multiply conditional time quantiles.'),
    EDF=term('effective degrees of freedom','A measure of fitted model flexibility that accounts for the effect of smoothing or regularization.'),
    UBRE=term('unbiased risk estimator','A predictive-risk criterion used in some automatic smoothing-parameter procedures.'),
    parent=term('parent distribution','The baseline probability law modified by special-value operations; it is not automatically the latent true distribution.',FALSE),
    link=term('link function','A transformation connecting a distribution parameter or parameter function to a linear or additive predictor.',FALSE),
    support=term('support','The values to which the probability model can assign positive probability.',FALSE),
    likelihood=term('likelihood','The probability model evaluated at observed data and treated as a function of unknown parameters.',FALSE),
    heaping=term('heaping','Concentration of recorded values at preferred reporting points, such as multiples of five or ten.',FALSE),
    seeping=term('seeping','Deficits at selected recorded values, sometimes occurring near reporting heaps.',FALSE),
    constraint=term('constraint matrix','A matrix specifying which coefficient combinations are allowed for an explanatory term.',FALSE),
    overdispersion=term('overdispersion','Conditional variance exceeding a specified reference model; the comparison depends on the mean specification and reference family.',FALSE),
    censoring=term('censoring','Retention of an observation whose exact response is replaced by a bound or interval.',FALSE),
    truncation=term('truncation','Exclusion of response values from the observable support, requiring conditioning on the retained values.',FALSE),
    latent=term('latent variable','An unobserved or estimated lower-dimensional quantity; in reduced-rank regression it is a covariate combination.',FALSE))
}
chapter_primary_terms <- function(x) {
  if(!is.null(x$terms))return(x$terms)
  specific<-list(r_basics=c('support','likelihood'),vglm_framework=c('VGLM','link'),orientation=c('VGAM','VGLM'),glm=c('LM','GLM','link'),gam_foundations=c('GAM','EDF'),
    likelihood=c('likelihood','MLE'),links=c('link','VGLM'),irls=c('IRLS','MLE'),constraints=c('constraint','VGLM'),
    design=c('constraint','VGLM'),inference=c('SE','CI','AIC'),smooth=c('VGAM','GAM'),penalized=c('VGAM','EDF','UBRE'),
    reducedrank=c('RR-VGLM','latent'),rr_fit=c('RR-VGLM','latent'),drr=c('DRR-VGLM','constraint'),rcim='RCIM',cqo='CQO',cao='CAO',
    families=c('PMF','NB'),case_counts=c('NB','PMF'),zip=c('ZIP','parent'),case_zeros=c('ZIP','NB'),
    continuous=c('CDF','SD'),location_scale=c('SD','SE'),bivariate=c('CDF','SD'),copula='CDF',
    categorical=c('MLM','CDF'),factor_predictors=c('GLM','link'),nominal='MLM',case_ordinal=c('CDF','link'),
    ordinal_families=c('CDF','MLM'),partial_po=c('constraint','CDF'),smooth_ordinal=c('VGAM','EDF'),
    quantiles=c('CDF','CI'),expectiles=c('OLS','CDF'),extremes=c('CDF','MLE'),censored='censoring',
    survival=c('AFT','censoring'),capture=c('truncation','PMF'),case_ecology=c('GLM','VGAM'),
    vfl=c('VFL','NB','overdispersion'),gaitd=c('GAITD','parent','GTE'),flation=c('ZAP','parent'),
    boundary=c('HDE','COPS','COPSD','WSDM'),software=c('VGAM','VGLM'),validation=c('AIC','BIC'),companions='VGAM')
  specific[[x$id]]
}
chapter_display_title <- function(x) {
  titles<-c(gaitd='Generally Altered, Inflated, Truncated and Deflated Regression',
    irls='Vector Generalized Linear Model Estimation: Fisher Scoring and Iteratively Reweighted Least Squares',
    rr_fit='Reduced-Rank Vector Generalized Linear Models: Hunting Spiders',
    reducedrank='Reduced-Rank Vector Generalized Linear Models and Ordination')
  if(x$id %in% names(titles))unname(titles[[x$id]]) else x$title
}
terminology_glossary_ui <- function() {
  terms<-course_terms();order<-order(vapply(terms,`[[`,character(1),'full'))
  shiny::tagList(lapply(names(terms)[order],function(key){t<-terms[[key]];shiny::tags$details(class='resource-card',
    shiny::tags$summary(if(t$acronym)paste0(t$full,' (',key,')') else t$full),shiny::p(t$definition))}))
}
