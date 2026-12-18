# Section keys belong to the source lessons. Group them by learning task for display.
# "context", "worked" and "example" identify the narrative, derivation and numeric example.
reading_plan <- function() {
  route <- function(prior, goals, ...) {
    list(prior=prior, goals=goals, stages=list(...))
  }
  list(
    orientation=route(character(),c('Explain how predictors can change the mean, variability and probability of extreme outcomes','Trace how five regression models handle different outcomes, changing spread and curved effects'),
      'Three choices in regression'='A richer view of regression',
      'From observations to predictions'=c('context','worked','example'),
      'A path through the course'=c('Who this course is for','Learn by changing one thing at a time','Explore the course','Continue learning')),
    r_basics=route('orientation',c('Inspect annual counts and identify the response','Fit a line with lm() and interpret its coefficients','Predict a mean and check residuals for patterns'),
      'The prediction problem'='model',
      'Exploring the data'='context',
      'Understanding linear regression'='formula',
      'Fitting and interpreting the model in R'='Application and interpretation',
      'Predicting a mean and calculating a residual'='worked',
      'Limitations of a straight line'='Diagnostics and limitations',
      'Beyond linear regression'='example'),
    likelihood=route('glm',c('Turn independent probabilities into a likelihood','Estimate a Poisson rate from a sample','Interpret the score and curvature on two scales'),
      'Probability and likelihood'='Start from a probability model',
      'Maximum likelihood for a Poisson rate'='Work it out for one Poisson rate',
      'Score and information at the maximum'=c('Score is slope; information is curvature','context','example'),
      'From the rate to the log rate'='worked'),
    vglm_framework=route(c('glm','likelihood'),c('Distinguish mean-dependent variance from a separate scale equation','Build a VGLM with separate mean and size predictors','Connect a fitted mean and precision to a tail probability'),
      'From one GLM predictor to a vector of predictors'=c('model','Application and interpretation','example'),
      'Conditional mean and variance'='Conditional spread',
      'A negative binomial VGLM for mean and size'='worked',
      'The general VGLM equation'=c('context','formula'),
      'Beta regression for a bounded fraction'='Mean and precision',
      'Reading the fitted predictors in R'='Diagnostics and limitations'),
    links=route('vglm_framework',c('Choose a link that respects the parameter domain','Recover two parameters using inverse links','Distinguish a link from a transformation of the data'),
      'One parameter, one link'=c('1 · Know what each symbol represents','2 · A link is a change of parameter scale','example'),
      'Choosing a link for a probability, mean or scale'=c('3 · Choose the link by the parameter’s domain','context'),
      'Two log links in a negative binomial VGLM'=c('4 · The VGLM has a vector of predictors','5 · NB: two positive parameters, two log links'),
      'A logit and a log link for zero-inflated counts'='6 · ZIP: one logit link and one log link',
      'From model output to the response scale'=c('7 · Distinguish three transformations','8 · Read an actual fitted object'),
      'Link derivatives and changes in variance'=c('9 · Links also matter for fitting','worked')),
    irls=route(c('likelihood','links'),c('Calculate a Fisher scoring step','Construct a working response and its weight','Check convergence in a model with several predictors'),
      'From the likelihood score to Fisher scoring'='Turn likelihood into an iterative update',
      'Iteratively reweighted least squares for Poisson counts'=c('Derive the Poisson log-link case','context','example'),
      'Working responses for binary data'='worked',
      'From scalar weights to VGLM weight blocks'='Extend weights from scalars to blocks',
      'Convergence checks'='Convergence needs inspection'),
    constraints=route(c('vglm_framework','links'),c('Read the rows and columns of the coefficient matrix','Distinguish shared slopes from zero slopes','Verify a constraint using the fitted object'),
      'Which slopes should be free?'='The coefficient matrix',
      'Building the constraint matrix for one term'=c('Work through H, one term at a time','Mathematical foundation'),
      'Interpreting shared slopes and fixed zeros'=c('context','worked','example'),
      'Negative binomial constraints in VGAM'=c('Two useful family arguments','A concrete example: negative binomial','Interpret before simplifying')),
    design=route(c('r_basics','constraints'),c('Construct one design row per observation','Stack the rows for several predictors','Recognize redundant columns and offsets'),
      'The ordinary regression design'='Small design: observations by explanatory terms',
      'A VGLM design for two predictors'=c('worked','Big design: stack predictors within each observation','example'),
      'Different covariates for different predictors'='The xij facility allows predictor-specific values',
      'Offsets and identifiable coefficients'=c('context','Offsets and identifiability')),
    inference=route(c('likelihood','vglm_framework'),c('Calculate uncertainty for a coefficient difference','Compare Wald, likelihood-ratio and score tests','Use residuals to assess the fitted distribution'),
      'Standard errors and coefficient contrasts'=c('Regular inference has conditions','worked'),
      'Three tests of the same hypothesis'=c('Compare three hypothesis tests','context','example'),
      'Residuals, deviance and dispersion'=c('Residuals ask a different question','Deviance, dispersion and AIC'),
      'Inference near a parameter boundary'='Follow the evidence to the workshop'),
    smooth=route(c('gam_foundations','vglm_framework'),c('Replace a linear predictor term with a smooth','Interpret a contrast between two points on a smooth','Compare smooth predictors for the mean and the standard deviation'),
      'From a VGLM to a vector generalized additive model (VGAM)'=c('Replace a linear effect with a smooth','context'),
      'A smooth effect on the response scale'=c('worked','example'),
      'Identifying and fitting smooth components'=c('Mathematical foundation','Penalization and identifiability','Fit and compare with care'),
      'Separate smooths for location and scale'='Vector smooths',
      'Smoothing and rank restrictions'='Beyond this learning path'),
    penalized=route(c('smooth','irls'),c('Distinguish backfitting from penalized spline fitting','Trace the effect of a penalty on a coefficient','Compare smooths on held-out observations'),
      'Backfitting, O-splines and P-splines'='model',
      'The penalty in the likelihood'=c('formula','context'),
      'From an unpenalized update to a penalized update'=c('worked','Penalized score equations'),
      'Comparing predictive probabilities'='example'),
    reducedrank=route(c('constraints','design'),c('Represent several slope vectors with one score','Count the free dimensions of a rank-one model','Interpret latent axes in ordination'),
      'From separate slopes to a common score'='worked',
      'Reduced-rank VGLM factorization'=c('A low-dimensional coefficient structure','A small rank-one example'),
      'Identifying a latent axis'=c('context','example'),
      'Environmental gradients and ordination'='Where ordination fits'),
    rr_fit=route('reducedrank',c('Convert habitat measurements to site scores','Relate species loadings to expected counts','Compare one and two gradients'),
      'A reduced-rank model for spider counts'='model',
      'From environmental measurements to site scores'=c('formula','context'),
      'From site scores to species counts'=c('example','worked'),
      'Comparing fitted gradients'='Latent representation and identifiability'),
    drr=route('rr_fit',c('Locate the loadings and weights in a reduced-rank model','Restrict an environmental gradient','Check the dimensions of both constraint matrices'),
      'Ordinary and doubly constrained reduced rank'=c('model','example'),
      'Constraints on weights and loadings'=c('formula','context'),
      'A restricted matrix product'='worked',
      'Checking a proposed restriction'=c('Application and interpretation','Diagnostics and limitations')),
    rcim=route(c('glm','reducedrank'),c('Calculate expected counts from the margins','Add a rank-one interaction','Interpret association through an odds ratio'),
      'Independence in a two-way table'=c('model','example'),
      'Row–column interaction models (RCIMs)'='formula',
      'From an interaction to an odds ratio'='worked',
      'Fixed and random margins'='context'),
    cqo=route('rr_fit',c('Distinguish a monotone trend from a species optimum','Locate a quadratic peak','Check whether the optimum is supported by sampled sites'),
      'From a linear gradient to constrained quadratic ordination'='model',
      'Site scores and quadratic response curves'=c('formula','example'),
      'The optimum and the observed range'=c('worked','context')),
    cao=route(c('cqo','smooth'),c('Identify the symmetry imposed by a quadratic response','Replace the quadratic with a smooth','Compare responses on either side of a peak'),
      'From quadratic to constrained additive ordination'=c('model','example'),
      'A smooth for each species'='formula',
      'Measuring asymmetry and checking the fit'=c('worked','context')),
    location_scale=route(c('links','constraints'),c('Separate changes in mean and standard deviation','Invert the scale link','Compute a conditional prediction interval'),
      'From a constant spread to a location–scale model'='model',
      'Two predictors for a normal response'=c('formula','example'),
      'Prediction intervals and tail probabilities'=c('worked','context')),
    families=route('glm',c('Compute count probabilities from a Poisson model','Explain how rate variation creates overdispersion','Compare the negative binomial and Poisson limits'),
      'The Poisson count model'=c('A family specifies more than a mean','context'),
      'A negative binomial model from varying rates'='worked',
      'Comparing count probabilities'=c('Write the Poisson and NB PMFs','example'),
      'Mean, variance and the Poisson limit'=c('Mean–variance relations and the Poisson limit','Use the mechanism to choose the next question')),
    case_counts=route(c('families','r_basics'),c('Fit two models to the same grouped counts','Convert probabilities into expected frequencies','Locate discrepancies in the zero group and tail'),
      'Machinists and the frequency table'='context',
      'Poisson and negative binomial fits'='3 · Specify and fit two complete distributions',
      'From fitted probabilities to expected frequencies'=c('worked','example')),
    zip=route('families',c('Separate two sources of zeros','Combine the mixing probability and count rate','Calculate the structural share among recorded zeros'),
      'Zero counts under a Poisson model'='Why an ordinary Poisson can struggle',
      'The zero-inflated Poisson (ZIP) mixture'=c('A mixture with a scientific interpretation','context'),
      'Two predictors for two mechanisms'=c('Two parameters, two predictors','Mathematical foundation','example'),
      'The source of a recorded zero'=c('worked','Zeros are evidence, not a diagnosis')),
    case_zeros=route(c('zip','case_counts'),c('Compare competing explanations for possum counts','Derive the distribution among positive counts','Assess whether detection can be separated from absence'),
      'Zero counts in a wildlife survey'='context',
      'Poisson, negative binomial and zero-inflated fits'='3 · Fit competing explanations',
      'Evidence from positive counts'=c('worked','example')),
    continuous=route(c('glm','links'),c('Choose a distribution for a positive outcome','Connect gamma shape to variance','Distinguish a log mean from a mean of logarithms'),
      'Support and positive continuous responses'=c('model','context'),
      'Gamma regression for mean and shape'=c('formula','example'),
      'Gamma and lognormal predictions'='worked'),
    bivariate=route('location_scale',c('Specify the two marginal distributions','Convert correlation to covariance','Predict one measurement given another'),
      'A pair of normal measurements'='model',
      'The covariance matrix'=c('formula','example'),
      'Conditional means and remaining uncertainty'=c('worked','context')),
    copula=route('bivariate',c('Transform each margin to a uniform scale','Separate the margins from the copula','Calculate a joint exceedance probability'),
      'From measurements to uniform margins'='context',
      'The copula and the joint distribution'=c('model','formula'),
      'Independent and dependent extremes'=c('worked','example')),
    categorical=route('glm',c('Distinguish a categorical predictor from a categorical outcome','Decide whether order matters','Choose which probability to model'),
      'The response and the predictors'=c('Response categories and explanatory factors','Grouped binary observations'),
      'One outcome, several probabilities'=c('Begin with a probability vector','worked'),
      'Nominal and ordinal comparisons'=c('context','Four different probability targets','example'),
      'Choosing a family for the question'=c('Interpretation and limitations','Practical learning route')),
    factor_predictors=route(c('categorical','r_basics'),c('Find the reference group in a design matrix','Interpret a factor coefficient on the mean scale','Predict the effect of changing the reference'),
      'From a factor to indicator columns'=c('Factors are part of the design matrix','Reading the reference levels'),
      'Group differences and ratios'=c('Interpret effects on the appropriate scale','example'),
      'The same predictions with a new reference'=c('worked','context'),
      'Factor coding and numeric transformations'='Skewed covariates and zeros'),
    nominal=route(c('categorical','links'),c('Choose a reference category for a nominal response','Recover probabilities from baseline logits','Compare two nonreference categories'),
      'Multinomial regression and the reference category'=c('model','context'),
      'From probability ratios to logits'='formula',
      'From logits back to probabilities'='worked',
      'Changing the reference category'='example'),
    case_ordinal=route(c('categorical','nominal','constraints'),c('Define severity thresholds','Recover category probabilities by subtraction','Interpret grouped disease counts'),
      'From unordered categories to ordered severity'='2 · Translate order into cumulative probabilities',
      'Cumulative logits and their direction'=c('context','example'),
      'The grouped likelihood for disease severity'='worked'),
    ordinal_families=route('case_ordinal',c('Identify the denominator in each comparison','Distinguish cumulative and adjacent logits','Compare stopping and continuation probabilities'),
      'One ordered outcome, three comparisons'='worked',
      'Cumulative logits and proportional odds'='Cumulative logits and proportional odds',
      'Adjacent-category logits'='Adjacent-category comparisons',
      'Continuation and stopping ratios'=c('Continuation and stopping probabilities','example','context')),
    partial_po=route(c('ordinal_families','constraints'),c('Identify shared slopes in a proportional-odds model','Allow selected slopes to differ','Check the order of cumulative probabilities'),
      'Proportional odds and a common slope'='Parallelism is a coefficient constraint',
      'Partial proportional odds with selected shared terms'=c('Specify the shared terms explicitly','example'),
      'Crossing thresholds and invalid predictions'=c('context','worked','Check ordered cumulative probabilities')),
    smooth_ordinal=route(c('partial_po','smooth'),c('Replace a shared linear slope with a smooth','Identify which effects vary by threshold','Interpret the middle category probability'),
      'From a shared slope to a shared smooth'='A shared effect can be nonlinear',
      'Specifying an ordinal VGAM'='Fit the paper-style ordinal VGAM',
      'Cumulative logits and category curves'=c('Read curves on the correct scale','context','example'),
      'The slope of the middle probability'='worked'),
    quantiles=route('glm',c('Choose a percentile for a prediction problem','Calculate the cost of underprediction','Check conditional coverage'),
      'From a conditional mean to a quantile'='model',
      'Quantile regression and asymmetric loss'=c('worked','formula'),
      'Interpreting a fitted percentile'=c('example','context')),
    expectiles=route('quantiles',c('Compare absolute and squared loss','Calculate an expectile by balancing distances','Distinguish the loss weight from percentile coverage'),
      'From a quantile to an expectile'=c('model','context'),
      'Balancing weighted distances'=c('worked','formula'),
      'The mean, median and expectile on one sample'='example'),
    extremes=route(c('continuous','inference'),c('Define the block whose maximum is recorded','Identify the support of the fitted distribution','Convert a return period to a multi-year risk'),
      'Block maxima and the generalized extreme-value model'='model',
      'Location, scale and tail shape'='formula',
      'Annual exceedance and return levels'=c('context','example'),
      'Risk over several years'='worked'),
    censored=route(c('continuous','likelihood'),c('Distinguish a bound from an absent observation','Write the likelihood for a left-censored measurement','Account for selection under truncation'),
      'Censoring and truncation at a measurement limit'='model',
      'Left censoring at a lower limit'=c('formula','example'),
      'Right censoring and right truncation'=c('worked','context')),
    survival=route('censored',c('Define survival and hazard','Account for incomplete follow-up','Interpret a time ratio in an accelerated failure time model'),
      'From follow-up times to survival probabilities'='model',
      'The hazard among those still at risk'='worked',
      'Right censoring and the event-time likelihood'='formula',
      'Accelerated failure time models and time ratios'=c('context','example')),
    capture=route(c('families','censored'),c('Explain why zero encounters are missing','Normalize a positive Poisson distribution','Estimate population size and assess its assumptions'),
      'Sampling only individuals seen at least once'='model',
      'The zero-truncated Poisson distribution'='formula',
      'From observed captures to population size'=c('worked','example'),
      'Heterogeneous capture probabilities'='context'),
    case_ecology=route(c('categorical','smooth'),c('Define the recorded presence event','Compare a linear and a smooth altitude effect','Distinguish occupancy from detection'),
      'Recorded presence in the Hunua survey'='example',
      'A binary GLM with a linear altitude effect'='2 · Start with a linear effect on the log-odds scale',
      'A binary GAM with a smooth altitude effect'=c('3 · Allow a smooth predictor','context'),
      'Occupancy and detection'='worked'),
    vfl=route(c('families','constraints'),c('Identify the reference variance','Convert negative binomial size to an excess variance factor','Compare constant size with constant relative dispersion'),
      'Poisson variation and extra variation'=c('Negative Binomial Mean and Variance','The Poisson–Gamma Mixture'),
      'Variance factorized loglinear models (VFL)'=c('Variance Factorization','context','Poisson, Quasi-Poisson and Negative Binomial Models'),
      'From negative binomial size to relative dispersion'=c('worked','example'),
      'Link functions and coefficient constraints'=c('Relative Dispersion Parameterization','Mathematical foundation'),
      'Comparing variance assumptions'=c('Constant Size and Constant Relative Dispersion','Mean–Variance Relationships','Model Scope'),
      'Hospital stays and the simulation study'='Hospital Length-of-Stay Analysis'),
    gaitd=route(c('families','zip','censored'),c('Recognize excesses and deficits at particular counts','Distinguish the four GAITD operations','Recover probabilities and moments after redistribution','Interpret the expanded sleep-duration model'),
      'Parent distributions and special values'='Parent Distributions and Special Values',
      'Heaping and seeping in recorded data'='Heaping and Seeping',
      'The four GAITD operations'='Alteration, Inflation, Truncation and Deflation',
      'Building a valid probability distribution'=c('Probability Normalization: A Numerical Example','Distribution Explorer'),
      'Allocating probability to special values'=c('Parametric and Nonparametric Components','The GAITD Combo Model'),
      'From parent parameters to the recorded mean'=c('worked','Regression Predictors and Distributional Moments'),
      'Generally truncated expansion for sleep duration'=c('The GT–Expansion Method','Interpretation of Distributional Parameters'),
      'Sampling restrictions and diagnostics'='Model Specification and Diagnostics'),
    flation=route(c('zip','gaitd'),c('Choose a reference zero probability','Interpret the sign of the flation parameter','Locate the null hypothesis within the model'),
      'Zero alteration and inflation'='Zero-Altered and Zero-Inflated Models',
      'A common reference for inflation and deflation'=c('context','Zero-Congruent Parameterization'),
      'A generally-flated Poisson model'=c('Generally-Flated Poisson Probabilities','example'),
      'The effect of the signed shift'=c('worked','Mathematical foundation'),
      'Testing the reference model'='Inference for No-Flation'),
    boundary=route(c('inference','links'),c('Relate the Wald statistic to its standard error','Recognize the Hauck–Donner effect','Compare information centres and derivative diagnostics')),
    software=route(c('vglm_framework','constraints'),c('Read a family specification alongside a formula','Extract coefficients, constraints and predictions','Reconstruct a prediction including its offset'),
      'The formula and the VGAM family'='The formula is only part of the model',
      'Inspecting a fitted object'=c('Use accessors rather than guessing slots','context'),
      'From coefficients to predictions'=c('worked','Mean prediction versus parameter recovery','example'),
      'Reproducing an analysis'=c('Keep the analysis reproducible','VGAM release notes')),
    validation=route(c('inference','families','software'),c('Separate training fit from prediction error','Choose a split that respects the sampling units','Compare count predictions using the mean log score'),
      'Model fit and predictive accuracy'='model',
      'Training and test samples'='context',
      'Likelihood criteria and held-out scores'='formula',
      'From binary log loss to count predictions'=c('worked','example')),
    companions=route('software',c('Choose the package for a dataset, time series or survey','Explain why survey weights affect uncertainty','Apply a published modelling decision to a new example'),
      'VGAMdata, VGAMextra and svyVGAM'='model',
      'Frequency weights and survey weights'=c('worked','example'),
      'Choosing the package and checking the design'=c('context','Application and interpretation','Diagnostics and limitations'),
      'VGAM in published studies'='Applied studies'),
    ts_start=route('glm',NULL,
      'From one measurement to a time series'='Random variables and observed paths',
      'Variation and dependence across time'='Mean, variance and covariance',
      'Trend and seasonality'='Trend and seasonality',
      'Stationarity, autocorrelation and differences'=c('Dependence and weak stationarity','example'),
      'Seasonality in the autocorrelation plot'='Interactive illustration',
      'A baseline regression on yesterday’s reading'='Estimation and model interpretation'),
    ts_ar=route(c('ts_start','likelihood'),NULL,
      'Autoregression (AR) with one lag'='From regression to dependence',
      'The stationary mean and variance of an AR model'='Stationary mean and variance',
      'Persistence after a shock'=c('example','Interactive illustration'),
      'Moving average (MA) models and invertibility'='Moving averages and invertibility',
      'Combining AR and MA terms with an external predictor'='Conditional mean and innovations',
      'Fitting ARX and ARMAX models in VGAMextra'='Estimation and model interpretation'),
    ts_integrated=route('ts_ar',NULL,
      'Random walks and unit roots'='Random walks and unit roots',
      'Removing a trend or taking differences'='Deterministic and stochastic trends',
      'From ARIMA to ARIMAX'='Integration and regression errors',
      'From predicted changes to future levels'='example',
      'Forecast uncertainty for a random walk'=c('Forecast uncertainty','Interactive illustration'),
      'Comparing VGAMextra and stats::arima'='Estimation and model interpretation'),
    ts_var=route(c('ts_ar','bivariate'),NULL,
      'Two responses in one vector'='Vectors and matrix multiplication',
      'Vector autoregression (VAR)'=c('Lag matrices and stability','example'),
      'Same-day dependence between innovations'='Contemporaneous covariance',
      'Feedback, eigenvalues and stability'=c('Feedback and eigenvalues','Interactive illustration'),
      'Reading the VAR coefficient matrix'='Estimation and model interpretation'),
    ts_vol=route(c('ts_ar','location_scale'),NULL,
      'Changing variance over time'='Conditional and unconditional variation',
      'ARCH and squared innovations'='Squared innovations and clustering',
      'From ARCH to GARCH and heavy-tailed errors'=c('Conditional variance and innovation tails','example'),
      'Long-run variance and the effect of a shock'=c('Long-run variance','Interactive illustration'),
      'Interpreting GARCH and Student t fits'='Estimation and model interpretation'),
    ts_ecm=route(c('ts_integrated','ts_var'),NULL,
      'Spurious regression in trending series'='Common trends and spurious regression',
      'Cointegration and the equilibrium gap'=c('Cancellation of a shared trend','Interactive illustration'),
      'From a gap to an error correction model (ECM)'='Derivation of the correction term',
      'Interpreting adjustment and normalization'=c('Equilibrium and adjustment','example'),
      'Engle–Granger estimation in VGAMextra'='Estimation and model interpretation'))
}

# These are reading suggestions, independent of the learner’s saved answers.
study_routes <- list(
  'Regression foundations'=c('r_basics','glm','gam_foundations','likelihood','vglm_framework','links','irls','constraints','design','inference','smooth','penalized','model_review'),
  'Counts and excess zeros'=c('families','case_counts','zip','case_zeros','vfl','gaitd','flation'),
  'Categorical responses'=c('categorical','factor_predictors','nominal','case_ordinal','ordinal_families','partial_po','smooth_ordinal','case_ecology'),
  'Reduced rank and ordination'=c('reducedrank','rr_fit','drr','rcim','cqo','cao'),
  'Continuous responses and dependence'=c('location_scale','continuous','bivariate','copula'),
  'Percentiles and extremes'=c('quantiles','expectiles','extremes'),
  'Censoring and incomplete observation'=c('censored','survival','capture'),
  'Time series'=c('ts_start','ts_ar','ts_integrated','ts_var','ts_vol','ts_ecm'),
  'Inference at boundaries and model checks'=c('boundary','software','validation','companions'))

course_overview <- function(registry) {
  tagList(p('Follow the foundations in order, or open a topic to find the lessons most relevant to your work.'),
    lapply(names(study_routes),function(route){
      ids <- study_routes[[route]]
      tags$details(class='ex-section',tags$summary(route),tags$ol(lapply(ids,function(id){
        n <- match(id,names(registry))
        tags$li(tags$button(type='button',class='math-link',`data-chapter`=n,
          paste(n,chapter_display_title(registry[[id]]),sep=' · ')))
      })))
    }))
}

# Short explanations immediately before notation that depends on an earlier idea.
explain_steps <- function(registry) {
  # Pose the problem before the terminology. Each question points to the chapter example.
  questions <- c(
    r_basics='How many discoveries would a straight line predict for 1900, and how close was it?',
    glm='Does each decade add a fixed number of discoveries or multiply the expected count by a fixed factor?',
    gam_foundations='Can the same count model describe both a rise and a fall in discoveries?',
    likelihood='Which Poisson rate makes the observed counts of 1, 3, 2 and 6 most plausible?',
    vglm_framework='How can a predictor change the spread of a response while leaving its mean unchanged?',
    links='How can the same predictor value represent a probability in one equation and a rate in another?',
    irls='When a rate depends on x, how does R find the intercept and slope, and when should it stop?',
    constraints='Should x change the mean, the size parameter, or both?',
    design='How can R use one slope in two equations while keeping separate intercepts?',
    inference='Does tension help explain yarn breaks after accounting for wool, and can we trust the test?',
    smooth='How can we estimate a curved effect when the response has several distribution parameters?',
    penalized='Which curves follow a real trend, and which are following noise in the training sample?',
    reducedrank='Could a few shared gradients explain how many species respond to their environment?',
    rr_fit='How much do we gain by allowing two habitat gradients for four spider species?',
    drr='How can we keep two groups of environmental variables on separate axes?',
    rcim='Which enrolment counts are surprising after accounting for row and column totals?',
    cqo='At what point along a habitat gradient is a species most abundant?',
    cao='Does abundance drop faster on one side of the peak than on the other?',
    location_scale='Does stopping distance become more variable as speed increases?',
    families='Why might a Poisson model miss both zeros and unusually high counts?',
    case_counts='Can a single accident rate explain both the zero counts and the high counts among machinists?',
    zip='Could some observations be certain zeros while others come from a Poisson process?',
    case_zeros='Can the positive possum counts help explain why so many sites recorded zero?',
    continuous='How can we predict tree volume from girth while keeping predictions positive?',
    bivariate='What does sepal length tell us about sepal width in the same flower?',
    copula='How can two measurements become more dependent while their individual distributions stay fixed?',
    categorical='Which question about severity calls for a single category probability, and which calls for a cumulative probability?',
    factor_predictors='If we change the reference wool in R, should the predicted number of breaks change?',
    nominal='How can sepal length help distinguish three iris species with no natural ordering?',
    case_ordinal='How does exposure shift the probability of more severe disease?',
    ordinal_families='Should exposure predict severity above a cutoff or progression among workers who reached that cutoff?',
    partial_po='Can age have a common effect across severity thresholds while another effect varies?',
    smooth_ordinal='Can the relationship between age and severity bend while remaining shared across thresholds?',
    quantiles='How far should we allow for stopping if we want to cover most cars at a given speed?',
    expectiles='What changes when a large prediction error costs much more than a small one?',
    extremes='How can annual temperature maxima help us estimate the risk of a rare hot year?',
    censored='If every measurement below zero is recorded as zero, what happens to the estimated slope?',
    survival='How can someone whose event has yet to occur contribute to an estimate of event time?',
    capture='How many individuals might we have missed if our records only include those seen at least once?',
    case_ecology='Does the probability of recording a plant rise steadily with altitude or peak partway up?',
    vfl='Can a factor change the average length of a hospital stay independently of relative dispersion?',
    gaitd='Why might reported sleep durations cluster at particular values?',
    flation='How can a count model accommodate both fewer and more zeros than expected?',
    boundary='Why can a larger coefficient produce a smaller Wald statistic?',
    ts_start='How much can yesterday’s reading tell us about today’s?',
    ts_ar='Can past pollution and temperature help predict today’s particulate concentration?',
    ts_integrated='When a series drifts, does an external predictor improve forecasts after differencing?',
    ts_var='Can yesterday’s readings of two pollutants help predict both concentrations today?',
    ts_vol='Are unusual observations clustered in time or simply more common than a normal model predicts?',
    ts_ecm='If two series drift together, what happens after they move unusually far apart?',
    software='Why can a fitted model return two predictor columns but only one predicted mean?',
    validation='Which count model assigns more probability to the yarn breaks we held out?',
    companions='Which R tools can reproduce a published analysis when data sources and sampling designs differ?')
  stopifnot(setequal(names(questions),setdiff(names(registry),'orientation')))
  for(id in names(questions)) registry[[id]]$subtitle <- questions[[id]]
  registry$validation$sections[['Application and interpretation']] <- prose('Return to the yarn breaks from the inference chapter. For counts, the probability of the observed count takes the place of the binary event probability. The script holds out three observations in each wool and tension combination. Both models fit the same 36 training rows. On each of the other 18 rows, dpois() and dnbinom() with log = TRUE give the log probability of the observed count. Compare Test_mean_log_score in the output. Which model has the higher score, and how much does it gain per observation?')
  registry$orientation$sections[['Continue learning']] <- rich(
    prose('Begin with data preparation if you are new to R formulas. If you already know how to fit a line in R, compare it with a Poisson model in Chapter 3.'),
    tags$button(type='button',class='btn btn-outline-primary',`data-chapter`=match('glm',names(registry)),'Open Chapter 3 · From LM to GLM'))
  registry$orientation$sections[c('Build understanding step by step','Learning path')] <- NULL
  registry$likelihood$sections[['The same rate on the link scale']] <- NULL
  registry$companions$sections[['Mathematical formulation']] <- NULL
  registry$software$sections[['VGAM release notes']] <- vgam_release_note()
  registry$companions$sections[['Applied studies']] <- study_readings(registry)
  registry$categorical$sections[['Grouped binary observations']] <- tags$details(
    tags$summary('Individual responses and grouped binomial counts'),grouped_binary_example())
  registry$factor_predictors$sections[['Reading the reference levels']] <- rich(
    prose('Each row of warpbreaks records breaks on one loom. Inspect the combinations of wool and tension, then find a row with zeros in every indicator column. Which levels form the reference group?'),
    tags$details(tags$summary('Inspect wool and tension in R'),r_example_block(registry$factor_predictors$intro_data_code)))
  registry$likelihood$code <- lab_lines(registry$likelihood$code,
    '# An intercept-only Poisson GLM estimates the same common rate on a log scale.',
    'constant <- glm(y ~ 1, family = poisson())',
    'print(c(rate = exp(coef(constant)[1]), fitted = as.numeric(logLik(constant)), manual = loglik(mean(y))))')
  registry$vglm_framework$introduction <- 'Suppose two groups average four events per person. In one group almost everyone reports three to five events. In the other, many report zero and a few report very large counts. A vector generalized linear model (VGLM) lets us ask whether group membership changes the spread as well as the mean.'
  registry$vglm_framework$sections[['Model and assumptions']] <- rich(
    prose('In Chapter 3 a Poisson generalized linear model (GLM) used one predictor for the log mean. Its variance was determined once we knew the mean. A VGLM allows a second equation when the distribution has another parameter to estimate.'),
    math_block(r"(\begin{aligned}\text{GLM:}\quad &g(\mu_i)=\eta_i\\\text{VGLM:}\quad &g_1(\boldsymbol\theta_i)=\eta_{i1},\quad g_2(\boldsymbol\theta_i)=\eta_{i2}\end{aligned})"),
    prose('The index i identifies an observation. The second index identifies a predictor. The vector θ collects the parameters of the distribution. One observed outcome can supply evidence about both predictors because the same distribution determines its location and spread.'))
  registry$vglm_framework$sections[['Application and interpretation']] <- prose('For a normal response we can predict the mean directly and use a second equation for the log standard deviation. Holding the first predictor fixed while changing the second widens or narrows the distribution.')
  registry$vglm_framework$sections[['Conditional spread']] <- spread_lesson_ui()
  registry$vglm_framework$sections[['Mathematical formulation']] <- rich(
    prose('For M predictors, collect the equations into a column. Each predictor has an intercept and a contribution from each covariate. With one covariate x and two unrestricted slopes, the matrix form is'),
    math_block(r"(\begin{pmatrix}\eta_{i1}\\\eta_{i2}\end{pmatrix}=\begin{pmatrix}a_1\\a_2\end{pmatrix}+x_i\begin{pmatrix}b_1\\b_2\end{pmatrix})"),
    prose('Where does the slope column come from? For each term k, the constraint matrix Hₖ maps the free coefficients γₖ to the coefficients βₖ used by the predictors. For the two slopes above this means'),
    math_block(r"(\boldsymbol\beta_x=\begin{pmatrix}b_1\\b_2\end{pmatrix}=\mathbf H_x\boldsymbol\gamma_x)"),
    prose('For separate slopes, H is the identity matrix. If only log mean depends on x, use a single column (1, 0)ᵀ. One free slope of 0.3 then gives slopes (0.3, 0)ᵀ. At x = 2 the contribution is (0.6, 0)ᵀ.'),
    prose('Now add the contributions of all terms. Term 0 supplies the intercepts because its value is always 1. The vector ωᵢ contains any known offsets.'),
    math_block(r"(\boldsymbol\eta_i=\boldsymbol\omega_i+\sum_{k=0}^q x_{ik}\boldsymbol\beta_k=\boldsymbol\omega_i+\sum_{k=0}^q x_{ik}\mathbf H_k\boldsymbol\gamma_k,\qquad x_{i0}=1)"),
    prose('Chapter 7 connects each predictor to a distribution parameter. Chapter 8 explains how the free coefficients are estimated. Chapter 9 returns to the two slopes above and shows which H the R family uses.'))
  registry$smooth$sections[['Replace a linear effect with a smooth']] <- rich(
    prose('Chapter 4 replaced a slope by a smooth in a single predictor. Apply that change to just the first equation of a two-predictor VGLM. For a normal response, let the mean bend with age while keeping a linear trend in log standard deviation.'),
    math_block(r"(\begin{aligned}\mathrm{VGLM}:\quad &\mu=a+bx,\qquad \log\sigma=c+dx\\\mathrm{VGAM}:\quad &\mu=a+f(x),\qquad \log\sigma=c+dx\end{aligned})"),
    prose('The two rows describe alternative models for the same observations. Only the mean equation changes. A separate smooth for the scale would answer a second question about how the spread changes with age.'))
  registry$vglm_framework$sections[['Mean and precision']] <- beta_fraction_ui()
  registry$irls$sections[['Extend weights from scalars to blocks']] <- rich(
    registry$irls$sections[['Extend weights from scalars to blocks']],normal_scoring_ui())
  registry$smooth$sections[['Vector smooths']] <- vector_smooth_ui()
  registry$case_counts$sections[[teaching_profiles()$case_counts$title]] <- prose('The machinists data record how many workers had each count of accidents. A worker is the sampling unit. For example, if 20 workers have zero accidents and five have two, the mean is (20 × 0 + 5 × 2) / 25 = 0.4. Taking the mean of just the two row labels gives 1 because it ignores the frequencies. Start by fitting one common rate to all workers. Then allow extra variation and examine which count groups the second model predicts more accurately.')
  registry$case_zeros$sections[[teaching_profiles()$case_zeros$title]] <- prose('A zero in a possum count is an observation. Several processes could produce it. A low Poisson rate, different rates across sites, or a separate state where a sighting is impossible all increase the chance of recording zero. The positive counts help distinguish their predictions.')
  registry$case_ordinal$introduction <- 'Pneumoconiosis severity has an order, but the distance between adjacent categories has no natural unit. We can use the order by asking two questions about a worker. Is the response in the lowest category? Is it in either of the two lowest categories?'
  registry$case_ecology$sections[['Numerical example']] <- prose('For each site write 1 if the species was recorded and 0 otherwise. A fitted probability of 0.8 means we expect a record at about eight out of ten comparable sites. It tells us nothing about how many plants grow at an occupied site.')
  registry$vfl$introduction <- 'In a Poisson model the variance equals the mean. If the mean is 5 and the variance is 20, the variance is four times that reference. A variance factorized loglinear (VFL) model lets the amount of extra variation depend on explanatory variables.'
  registry$vfl$sections[['Hospital Length-of-Stay Analysis']] <- prose('For hospital stays, a procedure could change the expected number of days, the variability among patients with the same expected stay, or both. Put procedure in the mean equation for the first question and in the dispersion equation for the second. The Application tab uses simulated data with known effects so you can check the fitted coefficients against their generating values.')
  registry$vfl$sections[['Relative Dispersion Parameterization']] <- prose('Use one predictor for log mean and another for log excess dispersion. Subtract the second from the first to recover log size. A mean term therefore contributes with the same sign to both native predictors. A dispersion term contributes with a minus sign to log size alone.')
  registry$boundary$introduction <- 'A Wald test compares the distance from a null value with the standard error. Near the edge of a model’s parameter space, the standard error can grow faster than that distance. The result is the Hauck–Donner effect. Begin with the information curve, then compare the tests as the estimate moves toward a boundary.'
  registry$ts_ar$sections[['From regression to dependence']] <- rich(
    prose('An autoregressive model uses earlier observations of the response as predictors. The part of today’s response that remains unpredictable given the past is the innovation. In a first-order model only yesterday’s observation enters directly.'),
    registry$ts_ar$sections[['From regression to dependence']])
  registry$ts_var$sections[['Lag matrices and stability']] <- rich(
    prose('Vector autoregression (VAR) fits a set of equations in time order. The first predicts today’s first measurement from yesterday’s pair. The second predicts today’s second measurement from that same pair. In a first-order VAR, the matrix A contains all four lag coefficients.'),
    math_block(r"(\mathbf Y_t=\mathbf c+A\mathbf Y_{t-1}+\boldsymbol\varepsilon_t)"),
    prose('The vector c contains the two intercepts. The two innovations collect what remains unpredictable from the past. To understand whether disturbances grow or fade, follow what happens as the matrix acts repeatedly.'))
  registry$ts_var$sections[['Feedback and eigenvalues']] <- rich(registry$ts_var$sections[['Feedback and eigenvalues']],
    math_block(r"(\max_j|\lambda_j(A)|<1)"),
    prose('The largest absolute eigenvalue is the spectral radius. For a stable first-order VAR it must be below one. Looking at the diagonal alone misses feedback between the two responses.'))
  registry$ts_vol$sections[['Conditional variance and innovation tails']] <- rich(
    prose('Generalized autoregressive conditional heteroskedasticity (GARCH) adds yesterday’s conditional variance to the ARCH equation. This lets uncertainty persist even after the most recent squared shock has become small.'),
    math_block(r"(h_t=\omega+\alpha\varepsilon_{t-1}^2+\beta h_{t-1})"),
    prose('Here ω is a positive baseline and α and β are nonnegative weights. A different explanation for unusually large observations is a heavy-tailed innovation distribution. A Student t model allows more extremes at a fixed scale. The two mechanisms have different implications for the timing of extreme observations.'))
  registry$ts_start$sections[['Numerical example']] <- prose('For three daily readings of 17, 20 and 19 degrees the differences are 3 and −1. A prediction of the next change must be added to 19 to recover a temperature forecast.')
  registry
}

arrange_course <- function(registry) {
  plans <- reading_plan()
  profiles <- teaching_profiles()
  stopifnot(setequal(names(plans),setdiff(names(registry),c('glm','gam_foundations'))))
  for(i in 20:27) registry[[i]]$part <- 'V.A · Counts and continuous responses'
  for(i in 28:34) registry[[i]]$part <- 'V.B · Categorical data analysis'
  for(i in 35:41) registry[[i]]$part <- 'V.C · Distributional targets and observation processes'
  registry <- formula_guides(explain_steps(registry))
  for(id in names(registry)){
    x <- registry[[id]]
    plan <- plans[[id]]
    if(!is.null(plan)){
      x$prerequisite_ids <- plan$prior
      if(length(plan$goals)) x$objectives <- plan$goals
    }
    if(id=='glm') x$prerequisite_ids <- 'r_basics'
    if(id=='gam_foundations') x$prerequisite_ids <- 'glm'
    if(length(x$prerequisite_ids))x$prerequisites <- paste(vapply(registry[x$prerequisite_ids],chapter_display_title,character(1)),collapse=', ')
    if(id!='boundary'){
      keys <- names(chapter_content(x)$theory)
      if(is.null(plan)){
        steps <- setdiff(keys,'Review question')
        x$stages <- setNames(as.list(steps),sub('^[0-9]+ · ','',steps))
      } else {
        aliases <- c(context=profiles[[id]]$title,worked=bridges[[id]]$title,
                     example='Numerical example',model='Model and assumptions',formula='Mathematical formulation')
        x$stages <- lapply(plan$stages,function(s){
          use <- s %in% names(aliases)
          s[use] <- aliases[s[use]]
          s
        })
      }
      ordered <- c(unlist(x$stages,use.names=FALSE),intersect('Review question',keys))
      if(anyDuplicated(ordered)||!setequal(ordered,keys))
        stop('Review the reading order for ',id,': ',paste(c(setdiff(keys,ordered),setdiff(ordered,keys)),collapse=', '))
      x$sections <- x$sections[c(ordered,setdiff(names(x$sections),ordered))]
    }
    registry[[id]] <- x
  }
  registry
}

prerequisite_ui <- function(x,registry) {
  tags$details(class='source-context',tags$summary('Prerequisites'),
    if(!length(x$prerequisite_ids))p(x$prerequisites) else
      div(class='math-links',span(class='sidebar-label','Earlier chapters'),
        lapply(x$prerequisite_ids,function(id){
          i <- match(id,names(registry))
          tags$button(type='button',class='math-link',`data-chapter`=i,paste(i,'·',chapter_display_title(registry[[i]])))
        })),
    math_links(x$id))
}

theory_steps_ui <- function(x,sections) {
  stages <- x$stages
  target <- function(i)paste0('lesson-',x$id,'-',i)
  tagList(
    tags$details(class='lesson-outline',tags$summary('In this lesson'),
      tags$ol(lapply(seq_along(stages),function(i)
        tags$li(tags$button(type='button',class='math-link',`data-lesson-target`=target(i),names(stages)[i]))))),
    lapply(seq_along(stages),function(i){
      tags$section(class='lesson-step',
        h2(id=target(i),tabindex='-1',paste(i,'·',names(stages)[i])),
        lapply(stages[[i]],function(key){
          content <- render_lesson_section(sections[[key]])
          if(x$id=='r_basics')first_regression_ui(key,content) else content
        }))
    }),
    if('Review question' %in% names(sections))render_lesson_section(sections[['Review question']]))
}

# Introduce the symbols where the learner first needs them.
formula_guides <- function(registry) {
  lead <- function(id,key,text) {
    pieces <- registry[[id]]$sections
    stopifnot(key %in% names(pieces))
    registry[[id]]$sections[[key]] <<- rich(prose(text),render_lesson_section(pieces[[key]]))
  }
  formula <- function(id,text)lead(id,'Mathematical formulation',text)
  lead('inference','Regular inference has conditions','In Chapter 9 a restricted slope was exactly zero by construction. For a free slope near zero, how much uncertainty surrounds the estimate?')
  lead('reducedrank','A common covariate score','In Chapter 9 we supplied H before fitting. What if several responses share a direction of change but we need the data to tell us what that direction is?')
  lead('rr_fit','Model and assumptions','Take the common score from Chapter 15 to 28 sites. Can one combination of six habitat measurements explain how four spider counts vary together?')
  lead('location_scale','Model and assumptions','Recall the widening band for stopping distances in Chapter 6. A second equation can describe how spread changes even where the fitted location hardly moves.')
  lead('ts_integrated','Random walks and unit roots','In the previous chapter we used recent levels to predict the next reading. If the effect of a shock never fades, what changes when we model successive differences?')
  lead('ts_var','Vectors and matrix multiplication','So far we forecast one response at a time. Return to air quality and let each pollutant enter both equations through its past values.')
  lead('ts_vol','Conditional and unconditional variation','After fitting a mean model, inspect the squared residuals in time order. Do large surprises tend to follow one another even when their signs alternate?')
  lead('ts_ecm','Common trends and spurious regression','Combine differencing from Chapter 49 with the two responses of Chapter 50. If we keep only changes, how will the model know whether the levels have drifted apart?')
  lead('validation','Model and assumptions','Return to the yarn breaks from Chapter 30. Hold back observations and ask how much probability each candidate model assigns to the counts it has never seen.')
  lead('nominal','Model and assumptions','In the wool example a factor appeared on the right of the formula. Put Species on the left and the prediction becomes a set of probabilities, one for each species. Move the sepal-length slider after fitting to see how they share a total of one.')
  lead('case_ordinal','2 · Translate order into cumulative probabilities','An iris species has no natural rank. Disease severity does. What fraction of workers have at most mild disease? Add the normal and mild probabilities before interpreting that threshold.')
  lead('ordinal_families','Cumulative logits and proportional odds','Keep the same eight exposure groups from Chapter 32. At one exposure duration, compare the unordered multinomial fit with the cumulative model. Then change the duration. How much does using the order change the predicted fraction with severe disease?')
  lead('likelihood','Work it out for one Poisson rate','In Chapter 3, glm() estimated a separate mean for each year through one intercept and slope. Remove the slope and every observation has the same rate. The Explore script compares logLik() for this simpler fit with the sum of the four log probabilities. Chapter 8 follows the updates when several coefficients must be estimated together.')
  lead('links','1 · Know what each symbol represents','In the stopping-distance VGLM, the first predictor was already in feet. Why did we exponentiate the second one to get the SD?')
  lead('irls','Turn likelihood into an iterative update','The stopping-distance model estimates mean and log SD together. Start with one Poisson equation to see how each update uses the current fit before tackling coupled predictors.')
  lead('likelihood','Score is slope; information is curvature','The score measures how quickly the log likelihood changes as a coefficient increases. A positive slope points uphill to the right. The second derivative measures how that slope changes. With several coefficients we collect slopes in a vector and second derivatives in a matrix.')
  lead('links','6 · ZIP: one logit link and one log link','Now change one of the parameters from a positive size to a probability. In a zero-inflated Poisson model, π is the chance of being in the structural-zero group. The remaining group has a Poisson count with rate λ. A log link alone cannot keep π below one.')
  lead('irls','Derive the Poisson log-link case','Begin with a provisional rate for every observation. Compare each observed count with its current mean. The design matrix X tells us which coefficients can explain those differences. The score U combines them, and the information matrix determines how large a step to take.')
  lead('design','The xij facility allows predictor-specific values','Until now each predictor used the same observed x. Suppose two equations instead need different exposure measurements from the same person. Place the values on the diagonal so each equation receives its own measurement before applying the coefficient constraints.')
  lead('smooth','Mathematical foundation','For several predictors, j identifies the distribution parameter and k identifies the covariate. The smooth for one covariate may have a different shape in each predictor. A centering constraint separates the level of the curve from the intercept.')
  formula('penalized','Read the expression as a choice between candidate curves. The log likelihood rewards agreement with the observations. The quadratic expression involving S measures roughness. Increasing λ makes the same amount of roughness more costly.')
  formula('rr_fit','For site i, collect the environmental variables in a vector x. The columns of C weight them to give site scores ν. The rows of A describe how each species responds to those scores. Other covariates can enter directly through the first term.')
  lead('rr_fit','Latent representation and identifiability','The products determine the fitted responses. Two fits can give the same predictions even if the axes appear to point in different directions. Compare the reconstructed predictions before comparing the individual loadings.')
  formula('drr','Read C as the weights on covariates and A as the response loadings. Each H matrix lists allowed directions for one column. The shorter coefficient vector supplies the amounts of those directions to use.')
  formula('rcim','For cell (i, j), start with a common log mean α. Add a row effect ρ and a column effect κ. The remaining sum contains R products of row and column scores. With R equal to zero only the main effects remain.')
  formula('cqo','First combine the measurements at site i into a score ν. Then use that score and its square to predict the log expected abundance of species j. A negative coefficient on the square bends the curve downward.')
  formula('cao','Keep the same site score ν as in quadratic ordination. Replace the linear and squared terms with a function estimated separately for each species. The shared score still orders the sites along one environmental gradient.')
  formula('location_scale','The first predictor gives the mean μ directly. The second gives log standard deviation. Exponentiate the second predictor before measuring how far an observation lies from its conditional mean.')
  registry$families$sections[['A family specifies more than a mean']] <- rich(
    prose('Count events over equal periods. Under a Poisson model the expected count μ also fixes the variance. If μ is 2, the probability of zero is about 0.135. A model with that same mean and more variation could assign much more probability to zero.'),
    math_block(r"(Y\mid x\sim\operatorname{Poisson}(\mu),\qquad E(Y\mid x)=\operatorname{Var}(Y\mid x)=\mu,\qquad P(Y=0\mid x)=e^{-\mu})"))
  lead('families','Write the Poisson and NB PMFs','For each possible count y, compare the probability mass assigned by the two models at the same mean μ. The negative binomial model also has a size parameter κ. The gamma function Γ extends the factorial to positive noninteger values.')
  lead('case_counts','3 · Specify and fit two complete distributions','Use a single intercept when all workers share the same fitted mean. Adding a second intercept gives the negative binomial model a separate size parameter κ. Both models use the frequency of each count as its weight.')
  registry$zip$sections[['Why an ordinary Poisson can struggle']] <- rich(prose('Start with a Poisson count with mean 2. It predicts about 14 zeros per 100 observations. Suppose 30 of the 100 observations are zero. Lowering the mean would increase the predicted number of zeros, but it would also change every positive count probability.'),
    math_block(r"(P(Y=0)=e^{-\mu},\qquad e^{-2}\approx0.135,\qquad -\log(0.30)\approx1.20)"),
    prose('A rate of 1.20 would fit the zero proportion while missing the observed mean of 2. A second parameter allows a separate source of zeros. We can then compare that explanation with ordinary variation in the rate.'))
  lead('case_zeros','3 · Fit competing explanations','Compare three models at the same observation unit. The Poisson model uses one common rate. The negative binomial model allows extra variation through size κ. The zero-inflated model separates a structural probability π from a Poisson rate λ.')
  formula('continuous','For a positive measurement, let μ denote its arithmetic mean and k the gamma shape. To change the shape without moving the mean, set the scale to μ divided by k.')
  formula('bivariate','The diagonal of Σ gives the variance of each response. Its two off-diagonal entries contain the same covariance. Multiplying correlation ρ by both standard deviations restores the original measurement units.')
  lead('categorical','Begin with a probability vector','If there are K possible categories, each observation falls into exactly one of them. Write p with subscript j for the chance of category j at a particular value of x.')
  formula('nominal','Number the categories from 1 to K and use the last as the baseline. Divide each of the other probabilities by the baseline probability and take the logarithm. A predictor of zero means the two categories are equally likely.')
  lead('case_ordinal','2 · Translate order into cumulative probabilities','Write the ordered categories as 1, 2 and 3. The first threshold separates category 1 from categories 2 and 3. The second separates categories 1 and 2 from category 3. Both comparisons use the same exposure duration t.')
  lead('ordinal_families','Cumulative logits and proportional odds','For threshold j add the probabilities up to and including that category. These cumulative probabilities must increase with j. Sharing a slope across the thresholds gives proportional odds on the chosen logit scale.')
  lead('ordinal_families','Adjacent-category comparisons','Now compare two neighboring categories directly. The first ratio compares category 2 with 1. Multiplying that ratio by the next one gives the ratio of 3 to 1. On the log scale these contributions add.')
  lead('partial_po','Parallelism is a coefficient constraint','In a proportional-odds model, both age and group have the same slopes at every threshold. Keep one age slope and let the group effect change by threshold. This intermediate model is called partial proportional odds.')
  lead('smooth_ordinal','A shared effect can be nonlinear','Replace the age term βa by a curve f(a). Use the same curve at every threshold. In the following equation a denotes age and z a second predictor with a linear effect.')
  registry$quantiles$sections[['Model and assumptions']] <- prose('A conditional mean describes an average at a given x. A conditional 90th percentile describes a threshold that at least 90% of similar observations fall at or below. For a waiting-time target, a high percentile can be more useful than the average. Let τ denote the target fraction, such as 0.90.')
  formula('quantiles','To estimate a line, compute the loss for every residual and choose the coefficients that minimize their sum. The indicator in the formula equals one for a negative residual and zero otherwise.')
  formula('expectiles','The same balance follows from minimizing this weighted squared error. The indicator switches the weight when the observation falls below the proposed value a.')
  formula('extremes','The location μ sets the position, the positive scale σ sets the spread and the shape ξ controls the tail. The expression below applies for nonzero ξ where the bracket is positive. At zero shape use the continuous Gumbel limit.')
  registry$extremes$sections[['Mathematical formulation']] <- rich(registry$extremes$sections[['Mathematical formulation']],math_block(r"(G_0(y)=\exp\{-\exp[-(y-\mu)/\sigma]\})"))
  registry$censored$sections[['Mathematical formulation']] <- rich(
    prose('Let c be a lower detection limit. A record marked “at or below c” contributes all the probability up to the limit. For a continuous measurement above the limit we observe its actual value and use the density there.'),
    math_block(r"(\mathcal L_i=\begin{cases}F(c\mid x_i)&\text{if left censored},\\f(y_i\mid x_i)&\text{if observed exactly}.\end{cases})"))
  formula('survival','At time t, set the event indicator d to one for an observed event and zero for right censoring. The exponents below select either density f or survival S. The final equation expresses the event time T on a logarithmic scale.')
  formula('capture','Sum the Poisson probabilities for positive counts to obtain the inclusion probability. Dividing each positive count probability by that total gives a distribution that sums to one over the counts we can see.')
  lead('case_ecology','3 · Allow a smooth predictor','Keep recorded presence as the binary response and keep the logit link. Change only the effect of altitude h. The smooth curve can rise and fall across the sampled altitude range.')
  formula('validation','In the first expression k counts estimated parameters and the likelihood uses training data. In the second, each score is calculated for an observation withheld from fitting. The score is the log probability assigned to the observed outcome. Negating it gives the loss. Higher scores and lower losses both favour the same model.')
  registry
}
