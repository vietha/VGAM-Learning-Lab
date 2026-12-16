# A source-led, progressive explanation of GAITD; source PDFs are not runtime dependencies.
gaitd_source_figure <- function(page,caption) {
  figures<-list(
    `7`=list(key='empirical',number=1,title='Smoking duration and hotel length of stay',note='The smoking-duration panel uses observed durations of at least one year. The hotel panel has a pronounced seven-day peak. These concentrations motivate special-value models; the plotted frequencies do not, by themselves, identify reporting behavior or a causal mechanism.'),
    `12`=list(key='operators',number=2,title='Modified negative-binomial distributions',note='The four laws are calculated from the same negative-binomial parent with mean 10 and size 10. The specifications isolate inflation, deflation, their combination and alteration; zero is truncated in every panel. Comparing complete normalized probability laws distinguishes local modifications from changes in the parent spread.'),
    `15`=list(key='mixtures',number=3,title='Parametric and separately weighted special values',note='The altered laws replace the parent contribution on the special set, whereas inflated laws retain it and add mass. Separate point masses permit arbitrary allocations over the selected values. Parametric components distribute their total mass through a normalized negative-binomial kernel. All curves are calculated with VGAM probability functions.'),
    `36`=list(key='sleep',number=4,title='Sleep-duration data and the fitted GT-expanded law',note='The response is loaded from VGAMdata::xs.nz and restricted to 3–12 hours. The right panel uses multiplier 5: eight hours maps to 40. The fitted probabilities are estimated from these observations; open circles identify excluded intervening lattice values.'),
    `38`=list(key='smoking',number=5,title='Smoking duration and analysis restrictions',note='The first panel retains the recorded zero group. The second uses positive rounded durations and complete smoking-duration, sex and ethnicity records. Each panel has its own denominator. Selection changes the analysis population and must be stated when interpreting its heaps and deficits.'))
  f<-figures[[as.character(page)]]
  shiny::tagList(reproduced_figure_ui(f$key),
    shiny::p(class='figure-caption',shiny::strong(paste0('Figure ',f$number,'. ',f$title,'. ')),
      paste0('Generated in R from the data or model specification. Methodological reference: Thomas W. Yee, GAITD Regression, Auckland workshop, 16 December 2026, slide ',page,'.')),
    shiny::div(class='figure-interpretation',shiny::strong('Interpretation. '),shiny::p(f$note)))
}

gaitd_budget_example <- function() {
  y<-0:100;f<-dpois(y,3);alpha<-.1;phi<-.05;psi<-.005
  delta<-(1-alpha-phi+psi)/(1-dpois(0,3)-dpois(1,3))
  g<-delta*f;g[y==0]<-0;g[y==1]<-alpha;g[y==5]<-g[y==5]+phi;g[y==6]<-g[y==6]-psi
  selected<-c(0,1,2,5,6)
  data.frame(Count=selected,Parent=dpois(selected,3),Scaled_parent=delta*dpois(selected,3),
    Operation=c('Truncate','Replace by 0.100','Retain scaled parent','Add 0.050','Subtract 0.005'),
    Final_probability=g[match(selected,y)])
}

deepen_gaitd <- function(x) {
  full_combo<-x$sections[['The GAITD Combo PMF']]
  x$subtitle<-'Parent distributions, special-value modifications, regression structure and GT-expansion, with a sleep-duration application.'
  x$introduction<-'Generally altered, inflated, truncated and deflated (GAITD) regression models count distributions with excesses, deficits or excluded values at selected points. Reported smoking duration and sleep duration often contain preferred values that a conventional count model cannot represent through its mean and dispersion alone. This chapter develops the probability modifications, connects them to regression, and uses recorded sleep data to show how the model is fitted and interpreted.'
  x$time<-'60–90 min'
  x$objectives<-c('Explain why broad dispersion changes do not explain all reporting spikes',
    'Distinguish alteration, inflation, truncation and deflation through their probability budgets',
    'Interpret parametric components, regression predictors and GT-expansion',
    'Reproduce the workshop sleep example and distinguish parent parameters from response summaries')
  x$slide_pages<-'4–28; 29–38'
  x$sections<-list(
    'Parent Distributions and Special Values'=rich(
      prose('Suppose the response is the reported number of years a person has smoked. A Poisson or negative-binomial parent assigns probability to every nonnegative integer. Changing its mean shifts the distribution; changing NB size changes its broad spread and tail. These parameters do not independently control unusual peaks at 5, 10, 20 or 30 years.'),
      prose('The parent is a reference law inside a statistical model. It is not automatically the true unrounded behavior of a person. If a reporting process or an observation rule concentrates or removes probability at particular values, the recorded distribution can have a shape that a smooth parent cannot represent.'),
      prose('Zero inflation is a special case of a broader distributional problem. Local excesses or deficits can occur at positive values, at several values simultaneously, and in conjunction with support restrictions. GAITD regression combines these modifications within a single probability model.')),
    'Heaping and Seeping'=rich(
      prose('Heaping means unusually frequent reports at preferred values, often multiples of five or ten. Nearby values can become less frequent when people round toward those preferred answers; such deficits are called seeping. This is a measurement and reporting question as well as a distributional one.'),
      gaitd_source_figure(7,'The workshop smoking-duration and hotel length-of-stay spikeplots show special-value patterns in real recorded data.'),
      teaching_figure('gaitd-heaping','A smooth negative-binomial count law compared with the distribution after partial rounding to multiples of five.',
        'Illustration based on an NB parent with mean 10 and size 10. A partial-rounding mechanism maps 45% of counts of at least 3 to the nearest multiple of five. The displayed probabilities are calculated from that mechanism; they are not empirical frequencies.'),
      prose('The parent and reported distributions have the same total probability, but the reporting mechanism creates local excesses and deficits. Increasing NB variance changes the broad distributional shape and does not independently control these preferred values. A flexible covariate effect on the mean addresses a separate part of the model.'),
      prose('A spike is evidence to investigate, not proof of rounding. A real behavioral preference, an instrument limit, selection or an omitted covariate can also create special values. GAITD models the observed law; recovering an individual’s unreported true answer requires additional measurement assumptions.')),
    'Alteration, Inflation, Truncation and Deflation'=rich(
      shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Operation'),shiny::tags$th('Probability Modification'),shiny::tags$th('Modelling Interpretation'))),shiny::tags$tbody(
        shiny::tags$tr(shiny::tags$td('Alteration'),shiny::tags$td('Replacement of parent contributions by assigned masses.'),shiny::tags$td('A separate probability specification at selected values.')),
        shiny::tags$tr(shiny::tags$td('Inflation'),shiny::tags$td('Addition to a retained, scaled parent contribution.'),shiny::tags$td('Overrepresentation relative to the parent reference.')),
        shiny::tags$tr(shiny::tags$td('Truncation'),shiny::tags$td('Restriction and conditioning of the observable support.'),shiny::tags$td('Exclusion from the observable support.')),
        shiny::tags$tr(shiny::tags$td('Deflation'),shiny::tags$td('Feasible subtraction from the scaled parent contribution.'),shiny::tags$td('Underrepresentation relative to the parent reference.'))))),
      gaitd_source_figure(12,'Inflation, deflation and alteration of the same negative-binomial parent, including truncated zero.'),
      prose('Alteration can generate either a heap or a deficit: its assigned probability may exceed or fall below the reference probability. Inflation and deflation explicitly retain an additive or subtractive relationship to the scaled parent. Truncation assigns probability zero because a value is excluded, rather than because it happened not to occur.'),
      prose('The combined model applies truncation first, alteration second, and inflation/deflation last. The special-value sets are disjoint. Truncation represents exclusion from the observable support; a missing row in a printed frequency table does not establish such exclusion.')),
    'Probability Normalization: A Numerical Example'=rich(
      prose('Consider a Poisson parent with rate 3 and disjoint sets A={1}, I={5}, D={6}, T={0}. The model assigns altered mass 0.100 at 1, adds 0.050 at 5, subtracts 0.005 at 6 and excludes zero. The retained parent contribution must therefore supply total mass 1−0.100−0.050+0.005=0.855.'),
      math_block(r'(\Delta=\frac{1-\alpha-\phi+\psi}{1-f(1)-f(0)}=\frac{0.855}{1-0.14936-0.04979}\approx1.0676)'),
      prose('The retained parent contribution is multiplied by Delta. At the altered value 1, the replacement mass supplies the entire final probability. At 5 and 6, the added and subtracted components modify the scaled parent contribution. At ordinary values such as 2, the scaled parent contribution is unchanged by an additional component.'),
      gaitd_budget_table(),
      prose('The subtracted mass enters the numerator with a positive sign because the parent contribution must contain that mass before subtraction. A positive normalizer is necessary but not sufficient for validity: the final probability at every deflated value must also be nonnegative.'),
      shiny::tags$details(shiny::tags$summary('Review question: feasibility of deflation'),
        prose('No. At 6 the available contribution is Delta f(6). Subtracting more would create a negative probability. In a combined model, Delta itself depends on the proposed subtraction, so feasibility must be checked for the joint specification.'))),
    'Distribution Explorer'=gaitd_teaching_ui('gaitd_teach'),
    'Parametric and Nonparametric Components'=rich(
      prose('For the inflated set I={5,10,15,20}, a parametric component assigns its total added mass according to a shape evaluated on those values, such as an NB kernel restricted and renormalized to I. A nonparametric component estimates a separate mass for each listed value. The first borrows a shape restriction; the second uses more independent probabilities.'),
      math_block(r'(q_I(y)=\frac{h(y;\vartheta_I)}{\sum_{u\in I}h(u;\vartheta_I)},\quad y\in I,\qquad g(y)=\Delta f(y)+\phi q_I(y))'),
      prose('Nonparametric here does not mean a smooth curve or the absence of regression. It means that the selected point masses are separately parameterized rather than tied to a component distribution. In VGAM, .mix arguments name parametric sets and .mlm arguments name separately modelled masses. Check eq.ip/eq.ap/eq.dp to see whether component parameters share the parent’s parameters.'),
      gaitd_source_figure(15,'The workshop mixture diagrams distinguish altered versus inflated laws and parametric versus independently weighted special values.'),
      prose('A component with only one support point cannot identify a distinct shape parameter: after normalization its only possible probability is one. Component identification therefore depends on the number of special values, parameter restrictions and the retained parent reserve.')),
    'Regression Predictors and Distributional Moments'=rich(
      prose('GAITD regression permits parent parameters and special-value masses to vary with covariates. For a Poisson parent, a log-rate predictor controls the parent scale. In a simple inflation-only model, a logit predictor controls the added component mass. Separate covariate sets allow effects on the parent distribution and on special-value probabilities to be modelled independently.'),
      math_block(r'(\log\lambda_i=\boldsymbol x_i^{\mathsf T}\boldsymbol\beta,\qquad \operatorname{logit}(\phi_i)=\boldsymbol z_i^{\mathsf T}\boldsymbol\gamma\quad\text{(simple inflation-only case)})'),
      prose('The full combined model has jointly constrained masses and more elaborate predictor structure. Inspect coef(fit, matrix=TRUE), constraints(fit), and the family help rather than treating every column as a separate ordinary logit. Link inverses enforce individual domains but do not remove all joint deflation and support restrictions.'),
      math_block(r'(E(Y^*)=\sum_y y g(y),\qquad\operatorname{Var}(Y^*)=\sum_y (y-E(Y^*))^2g(y))'),
      math_block(r'(E(Y^*)=(1-\phi)E(Y_{\rm parent})+\phi E(Y_I)\quad\text{(inflation-only mixture)})'),
      prose('The response mean combines the parent distribution and its modifications. For zero inflation alone, the mean is (1−phi)lambda, so a parent-rate coefficient does not generally describe the overall mean effect. The family argument type.fitted selects among response moments, parent/component parameters and special-value masses.')),
    'The GAITD Combo Model'=shiny::tags$details(
      shiny::tags$summary('General Probability Mass Function'),
      prose('The full specification distinguishes parametric and nonparametric altered, inflated and deflated sets, together with a truncated set. These seven classes determine the branches of the probability mass function. Each branch extends the single-point normalization example to a set of special values.'),full_combo),
    'The GT–Expansion Method'=rich(
      prose('The sleep-duration application illustrates underdispersion relative to an ordinary Poisson model. Within the selected 3–12 hour range, the sample mean is approximately 7.297 and the variance 1.286. GT-expansion defines a model on an expanded lattice, with intervening values excluded from its support.'),
      math_block(r'(Z=mY,\qquad E(Z)=mE(Y),\qquad\operatorname{Var}(Z)=m^2\operatorname{Var}(Y),\qquad\frac{\operatorname{Var}(Z)}{E(Z)}=m\frac{\operatorname{Var}(Y)}{E(Y)})'),
      prose('For m=5, possible sleep reports 3,4,…,12 map to 15,20,…,60. The integers between these multiples must be excluded; otherwise the proposed likelihood would assign probability to impossible expanded reports. Bounds are part of the model as well. The offset records the scale change in the predictor.'),
      prose('The ratio of sample mean to variance gives an initial multiplier estimate of approximately 5.67. Likelihood comparison over integer multipliers selects m=5 for this dataset. The transformation adds no observations or information; it defines a different family on the original outcome lattice through the accompanying support restrictions.'),
      gaitd_source_figure(36,'The workshop compares original reported sleep frequencies with the fitted law on the expanded lattice.')),
    'Interpretation of Distributional Parameters'=rich(
      prose('The frequency table contains 10,264 reports in ten hourly categories after restriction to 3–12 hours. At m=5, the fitted log likelihood is approximately −15,711.94 and the added mass at eight hours is approximately 0.1568. The Application tab provides the fitted probabilities and the likelihood comparison across multipliers.'),
      prose('The observed eight-hour proportion is 3,766/10,264, approximately 0.367. This proportion includes both the added component and the scaled parent contribution; it is distinct from the added-mass parameter. The fitted response mean is approximately 7.297 hours, whereas the parent rate mapped to the original scale is approximately 7.166.'),
      prose('A confidence interval for a parent parameter is not an interval for the modified response mean or for a person’s sleep. The filtered sample also does not describe every original survey participant without qualification. The target of each estimate and interval must be specified.')),
    'Model Specification and Diagnostics'=rich(
      gaitd_source_figure(38,'The smoking-duration example shows pronounced heaps and neighboring deficits after defining the analysis subset.'),
      prose('Model specification begins with the recorded outcome, observable support and measurement process. Frequency plots and covariate-specific patterns inform the parent and mean structure. Substantive knowledge and recording rules support the selection of special values; unexplained empirical spikes remain hypotheses about the data-generating process.'),
      prose('Compare parent and modified fits through complete predicted probabilities, expected counts, rootograms and suitable predictive scores. Retain sparse and zero-frequency observable bins. Examine whether the parent reserve is large enough to estimate a baseline, whether several components can explain the same feature, and whether parameter estimates are near a feasibility limit.'),
      prose('Initialization is important because an inflated mass and a rescaled parent can partially explain the same observations. Remote special values can also produce numerical underflow when a component normalization is evaluated. A convergence message is one check, not a complete assessment of identification or adequacy.'),
      shiny::tags$details(shiny::tags$summary('Review question: scope of model interpretation'),
        prose('It would establish that the specified observed-data law can represent the selected data patterns with the reported estimates and diagnostics. It would not, on its own, identify why an individual rounded an answer, recover their latent exact answer, or establish causality.'))),
    'Application and interpretation'=prose('The sleep-duration analysis models underdispersion, finite reporting bounds and an eight-hour concentration. Frequency weights represent the ten reported-hour categories. Candidate multipliers 1–8 are compared using the same original observation probabilities, and the fitted PMF is displayed on the original hours scale.'),
    'Diagnostics and limitations'=prose('The likelihood assumes independent reports and a specified eight-hour inflated value. The 3–12 hour restriction defines the analysis population. Selecting a multiplier or heap location from the same observations introduces model-selection uncertainty beyond the displayed point estimates. The intercept-only model describes the selected reported distribution; survey-design and causal questions require additional modelling.'))
  x$experiment<-'gaitd_sleep';x$code<-study_script('gaitd_sleep')
  x$extra_examples<-c('Combined alteration/inflation/truncation/deflation: simulated example'='examples/course/gaitd_fit.R')
  x$reading_links<-c('GAITD Poisson family'='https://search.r-project.org/CRAN/refmans/VGAM/html/gaitdpoisson.html',
    'GT–expansion helper'='https://search.r-project.org/CRAN/refmans/VGAM/html/Trunc.html',
    'Original dataset: xs.nz'='https://search.r-project.org/CRAN/refmans/VGAMdata/html/xs.nz.html',
    'Thomas Yee’s GAITD distribution companion'='https://frigau-gaitd.share.connect.posit.cloud/')
  x
}


gaitd_budget_table <- function() {
  d<-gaitd_budget_example()
  shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',
    shiny::tags$thead(shiny::tags$tr(lapply(c('Count y','Parent f(y)','Scaled parent Δ f(y)','Operation','Final g(y)'),shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(d)),function(i)shiny::tags$tr(lapply(names(d),function(nm){
      value<-d[[nm]][i]
      shiny::tags$td(if(nm=='Count')as.character(value) else if(is.numeric(value))formatC(value,digits=5,format='f') else value)
    }))))))
}
