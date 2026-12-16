# Categorical response learning pathway, grounded in Yee (2010) and current VGAM help.
categorical_lessons <- function() {
  make <- function(id,title,subtitle,sections,question,choices,explanation,help,experiment=NULL,objectives) {
    code<-if(is.null(experiment))paste(readLines('www/examples/course/categorical_probabilities.R',warn=FALSE),collapse='\n') else study_script(experiment)
    x<-lesson(title,subtitle,'30–45 min',objectives,sections,code,question,choices,1L,explanation,help=help)
    x$id<-id;x$part<-'V · Categorical data analysis';x$lab<-'none'
    x$experiment<-experiment;x$coverage<-if(is.null(experiment))'Theory and reference' else 'Interactive analysis'
    if(id=='categorical')x$coverage<-'Interactive lesson'
    x$source<-NA_integer_;x$slide_pages<-NULL
    x$book_ref<-'Yee (2015), ch. 14; Yee (2010), The VGAM Package for Categorical Data Analysis, JSS 32(10).'
    x$reading_links<-c('Yee (2010): paper and example code'='https://www.jstatsoft.org/article/view/v032i10',
      'Current categorical family documentation'=paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',help,'.html'))
    x
  }
  list(
    categorical=make('categorical','Categorical Responses and Model Choice',
      'Choose a probability model for binary, nominal or ordered outcomes.',list(
      'Response categories and explanatory factors'=prose('A categorical response records one of a finite set of outcomes. Binary outcomes have two categories; nominal categories have no intrinsic ordering; ordinal categories have a meaningful order but not necessarily equal spacing. A categorical predictor such as treatment or sex is a separate issue: it can appear in models with count, continuous or categorical responses. Decide which role each variable plays before selecting a family.'),
      'Begin with a probability vector'=rich(math_block('p_j(x)=P(Y=j\\mid x),\\qquad p_j(x)\\ge0,\\quad\\sum_{j=1}^{K}p_j(x)=1'),prose('Model the category probabilities together. Coding mild, moderate and severe as 1, 2 and 3 does not establish equal severity increments. Use an ordered factor or a deliberately ordered count matrix. For grouped outcomes, each row contains category counts for a group of individuals with common covariates; the row sum is the number of trials.')),
      'Four different probability targets'=rich(prose('For j=1,…,K−1, with reverse=FALSE and the usual logit/log links:'),
        shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Family'),shiny::tags$th('Linked quantity'),shiny::tags$th('Interpretation'))),shiny::tags$tbody(
          shiny::tags$tr(shiny::tags$td('multinomial()'),shiny::tags$td('log(p_j / p_reference)'),shiny::tags$td('A category relative to a chosen reference')),
          shiny::tags$tr(shiny::tags$td('cumulative(), propodds()'),shiny::tags$td('logit P(Y ≤ j)'),shiny::tags$td('At or below an ordered threshold')),
          shiny::tags$tr(shiny::tags$td('acat()'),shiny::tags$td('log(p_{j+1} / p_j)'),shiny::tags$td('A category relative to its neighbor')),
          shiny::tags$tr(shiny::tags$td('cratio()'),shiny::tags$td('logit P(Y > j | Y ≥ j)'),shiny::tags$td('Continue past j among those reaching j')),
          shiny::tags$tr(shiny::tags$td('sratio()'),shiny::tags$td('logit P(Y = j | Y ≥ j)'),shiny::tags$td('Stop at j among those reaching j'))))),
        prose('The same coefficient sign does not mean the same change across these constructions. An ordinal scale alone does not prove a sequential progression mechanism. Choose a target that matches the scientific question and observation process.')),
      'Practical learning route'=prose('First distinguish categorical predictors from responses. Fit multinomial regression for nominal outcomes, then study the pneumoconiosis cumulative-logit analysis. Compare ordinal families on the same data before changing parallelism assumptions. Finally fit smooth ordinal effects. Each application exposes category probabilities, linked predictors and coefficient constraints.'),
      'Interpretation and limitations'=prose('Report category order, reference category, link and reverse direction. Probability curves are easier to compare across model families than raw coefficients. Sparse categories, separation and extrapolation can invalidate simple coefficient-based conclusions. Neither a low AIC nor a plausible-looking curve establishes a causal mechanism.')),
      'Which feature distinguishes an ordinal response from a nominal response?',c('Its categories have a meaningful order','Its labels must be equally spaced numbers','It must have exactly two categories'),
      'Ordering provides information about comparisons, but it does not imply equal spacing or a particular ordinal probability construction.','multinomial',
      objectives=c('Distinguish nominal and ordinal responses from categorical predictors','Identify the probability target of each family','Choose a suitable learning pathway')),
    factor_predictors=make('factor_predictors','Categorical Predictors and Reference Coding',
      'Use factors correctly without confusing predictor coding with response distributions.',list(
      'Factors are part of the design matrix'=rich(prose('A factor predictor is represented by contrast columns. With an intercept and treatment contrasts, an L-level factor contributes L−1 columns. The reference level determines how coefficients are printed. It does not change the fitted model when an equivalent full-rank design is used.'),math_block('\\log\\mu_i=\\beta_0+\\beta_B\\mathbf1(\\mathrm{wool}_i=B)+\\beta_M\\mathbf1(\\mathrm{tension}_i=M)+\\beta_H\\mathbf1(\\mathrm{tension}_i=H)')),
      'Interpret effects on the appropriate scale'=prose('In the displayed Poisson regression, exp(beta_B) is the expected-count ratio for wool B versus A at the same tension. Changing the reference wool level reverses that comparison and changes the intercept. A factor in an ordinal model can likewise have a common effect across thresholds or threshold-specific effects; those constraints are separate from its contrast coding.'),
      'Skewed covariates and zeros'=rich(prose('Predictors need not be normally distributed. A strongly skewed covariate can be transformed if that improves the scientific or functional-form specification. log1p(x) means log(1+x), so zero remains defined. It changes the predictor effect being modelled; it does not remove zero inflation in a response or prove that a linear effect is now appropriate.'),math_block('\\eta_i=\\alpha+\\beta\\log(1+x_i),\\qquad \\eta(x+1)-\\eta(x)=\\beta\\log\\frac{x+2}{x+1}')),
      'Application and interpretation'=prose('Use 54 warpbreaks observations, with count response breaks and factors wool and tension. Change the wool reference between A and B. Compare coefficient matrices and verify that fitted counts remain unchanged. This is an example of categorical predictors in a count model, not a categorical response analysis.'),
      'Diagnostics and limitations'=prose('Inspect the model.matrix() output in the downloaded script. Treating category labels as numeric scores imposes a different model. The Pearson dispersion statistic in this example indicates that Poisson variance assumptions need further work; reference recoding does not address dispersion. Interaction terms would change the model and require their own interpretation.')),
      'What changes after equivalent reference-level recoding?',c('The coefficient representation, while fitted means remain the same','The observed outcomes','The sampling units'),
      'Equivalent contrast coding represents the same fitted predictor. Coefficients must be interpreted relative to the specified reference.','vglm','factor_predictors',
      c('Inspect factor contrast columns','Interpret reference-category comparisons','Separate transformation and dispersion questions')),
    ordinal_families=make('ordinal_families','Ordinal Regression Families',
      'Compare cumulative, adjacent-category, continuation-ratio and stopping-ratio models.',list(
      'Cumulative logits and proportional odds'=rich(math_block('\\eta_j=\\operatorname{logit}(F_j)=\\alpha_j+\\beta x,\\quad F_j=P(Y\\le j\\mid x),\\quad p_j=F_j-F_{j-1}'),prose('Take F_0=0 and F_K=1. A shared slope gives the same cumulative-odds multiplier exp(beta) at each threshold, while intercepts remain different. Under reverse=FALSE, a positive slope increases the probability of lower categories. propodds() is the proportional cumulative-logit model, but its default reverse=TRUE differs from cumulative(). The lab explicitly uses reverse=FALSE for both so their fitted probabilities agree.')),
      'Adjacent-category comparisons'=rich(math_block('\\eta_j=\\log(p_{j+1}/p_j),\\qquad p_j=\\frac{\\exp(\\sum_{h<j}\\eta_h)}{\\sum_{k=1}^{K}\\exp(\\sum_{h<k}\\eta_h)}'),prose('For the first category, the empty sum is zero. acat() models each category relative to its immediate neighbor. Its default log link acts on a positive probability ratio, rather than applying a logit to a cumulative probability. A parallel adjacent-category slope is not the proportional-odds assumption of a cumulative model.')),
      'Continuation and stopping probabilities'=rich(math_block('q_j=P(Y>j\\mid Y\\ge j),\\quad r_j=P(Y=j\\mid Y\\ge j)=1-q_j'),math_block('p_j=(1-q_j)\\prod_{h<j}q_h=r_j\\prod_{h<j}(1-r_h),\\quad p_K=\\prod_{h<K}q_h'),prose('cratio() models continuation, while sratio() models stopping. Under logit links, logit(q_j)=−logit(r_j). With matching parallel structures these are equivalent parameterizations and can have identical likelihoods and category probabilities. Other links or different structural restrictions require a new comparison.')),
      'Application and interpretation'=prose('Fit all five family specifications to the eight pneumoconiosis groups representing 371 workers, using log exposure duration. Select a family, then compare category probabilities, cumulative probabilities, linked predictors and coefficients. AIC compares the same grouped responses; identical fits for equivalent parameterizations are expected, not an implementation error.'),
      'Diagnostics and limitations'=prose('Sparse cells require care: the first group contains no mild or severe cases. Compare fitted probabilities with observed group proportions and retain warnings. Different ordinal families answer different questions even when training fit is similar. Predictions are restricted to observed exposure durations; extrapolation can be unreliable.')),
      'Which two specifications are equivalent in the lab?',c('propodds(reverse=FALSE) and cumulative(parallel=TRUE, reverse=FALSE)','Every adjacent-category model and every cumulative model','Every nominal model and every ordinal model'),
      'The link, direction and shared-slope structure must match. Defaults alone do not guarantee equivalent parameterizations.','cumulative','ordinal_families',
      c('Interpret each ordinal probability target','Reconstruct category probabilities','Recognize equivalent parameterizations')),
    partial_po=make('partial_po','Partial Proportional-Odds Models',
      'Share selected effects across thresholds while allowing others to differ.',list(
      'Parallelism is a coefficient constraint'=rich(math_block('\\operatorname{logit}P(Y\\le j\\mid a,z)=\\alpha_j+\\beta a+\\gamma_j z'),prose('Here age a has one common slope beta, while a binary factor z has a separate gamma_j at each threshold. A fully proportional model also shares gamma. A fully nonparallel model allows the age slope to vary too. In every case the threshold intercepts remain distinct. Parallelism does not mean category probability curves are parallel on the response scale.')),
      'Specify the shared terms explicitly'=rich(prose('In cumulative(), parallel=TRUE ~ -1 + age_std shares only the age_std term. The equivalent complement parallel=FALSE ~ 1 + sex keeps intercepts and sex nonparallel. The -1 matters because the intercepts must not be collapsed into a common threshold. Check constraints(fit) and coef(fit, matrix=TRUE), rather than inferring the structure from a model label.'),math_block(r"(H_{\mathrm{age}}=\begin{pmatrix}1\\1\\1\end{pmatrix},\qquad H_{\mathrm{sex}}=I_3,\qquad H_{\mathrm{intercept}}=I_3)")),
      'Application and interpretation'=prose('The simulation has four ordered severity categories, ages 20–70, two factor levels F/M, and 80 independent simulated observations in each of 34 covariate groups. Age has a genuinely shared effect; the sex effect differs by threshold. Compare proportional, partial and nonparallel fits on exactly the same data. Switch factor profiles and inspect probabilities and linked predictors. No clinical or sex-effect claim is implied by these chosen simulation coefficients.'),
      'Check ordered cumulative probabilities'=rich(math_block('0<F_1(x)<F_2(x)<\\cdots<F_{K-1}(x)<1'),prose('Nonparallel linear predictors can cross, producing negative differences between successive cumulative probabilities. The lab checks every displayed prediction across both profiles. Validity at these points is not a guarantee outside the observed covariate range. Do not silently clip negative probabilities or renormalize an invalid cumulative model.')),
      'Diagnostics and limitations'=prose('The three fits are nested and their training likelihoods and coefficient counts can be compared. AIC is a model-comparison aid, not proof that parallelism is scientifically correct. Examine threshold-specific effects, sampling uncertainty and probability ordering. Sparse groups or separation may make apparently flexible models unstable.')),
      'In parallel=TRUE ~ -1 + age_std, which effect is shared?',c('age_std only; intercepts and sex remain nonparallel','Every coefficient, including intercepts','Only the intercepts'),
      'The formula names the shared term and excludes the intercept. Inspecting the constraint matrices confirms this interpretation.','cumulative','partial_po',
      c('Specify partial proportional odds in two equivalent ways','Read constraints and coefficient matrices','Detect invalid cumulative ordering')),
    smooth_ordinal=make('smooth_ordinal','Ordinal Vector Generalized Additive Models',
      'Model nonlinear effects without losing the interpretation of ordered probabilities.',list(
      'A shared effect can be nonlinear'=rich(math_block('\\operatorname{logit}P(Y\\le j\\mid a,z)=\\alpha_j+f(a)+\\gamma z'),prose('Proportional odds requires a common effect function across thresholds; it does not require that function to be a straight line. A shared smooth f(age) can bend while preserving the same cumulative-logit difference for a given change in age at each threshold. The resulting category probabilities need not be monotone.')),
      'Fit the paper-style ordinal VGAM'=prose('An ordinal VGAM specification is vgam(cbind(none,mild,moderate,severe) ~ s(age_std, df=3) + sex, cumulative(parallel=TRUE, reverse=FALSE), data=d). The application compares a linear effect with 3- and 5-df smooths. A partial variant shares the smooth while allowing sex effects to differ: parallel=TRUE ~ -1 + s(age_std, df=3). Keep the smooth call identical in the predictor and constraint formula.'),
      'Read curves on the correct scale'=prose('The Linked predictors view displays the full cumulative-logit predictors, including thresholds and the selected factor profile. It is not a centered smooth-effect plot with confidence bands. In a local R session, plot(fit, se=TRUE) displays smooth components and their available standard-error bands; those bands should not be relabelled as category-probability intervals.'),
      'Application and interpretation'=prose('The four-category simulation uses a known nonlinear shared age effect, a shared factor effect and 34 age–factor groups with 80 observations each. Compare a straight predictor and smooth alternatives on the same data. View category probabilities and cumulative probabilities separately. The partial model deliberately adds factor flexibility that the generating model does not require.'),
      'Diagnostics and limitations'=prose('This chapter follows the s() vector-backfitting approach used in older VGAM examples and the paper-style workflow. Degrees of freedom are chosen controls, not automatic smoothing selection. The modern penalized VGAM chapter separately teaches sm.os() and sm.ps(). Training likelihood alone favors flexibility; predictive assessment needs a suitable held-out or resampling design. Check probability ordering, warnings and extrapolation for every chosen model.')),
      'Can proportional odds include a smooth age effect?',c('Yes, if the same smooth effect is shared across thresholds','No, proportional odds requires every covariate effect to be linear','Only if category probabilities are straight lines'),
      'Parallelism refers to shared effects on the cumulative-link scale. A nonlinear common function can satisfy it.','cumulative','smooth_ordinal',
      c('Fit shared and partially shared ordinal smooths','Distinguish linked predictors from smooth components','Compare flexibility without confusing training fit and validation'))
  )
}

categorical_probability_values <- function(weights) {
  stopifnot(length(weights)==4,all(is.finite(weights)),all(weights>0))
  p<-weights/sum(weights);tail_mass<-rev(cumsum(rev(p)))
  data.frame(Category=c('none','mild','moderate','severe'),Probability=p,
    Cumulative=cumsum(p),Adjacent_ratio=c(p[2:4]/p[1:3],NA),
    Continue=c(tail_mass[2:4]/tail_mass[1:3],NA),
    Stop=c(p[1:3]/tail_mass[1:3],NA))
}
categorical_probability_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::div(class='lab-card',shiny::h2('One distribution, several probability targets'),
    shiny::p('Change positive category weights. The app normalizes them into probabilities, then calculates the cumulative, adjacent-category and sequential targets for that same distribution.'),
    shiny::div(class='lab-controls',lapply(1:4,function(j)shiny::sliderInput(ns(paste0('weight_',j)),c('None','Mild','Moderate','Severe')[j],min=.1,max=10,value=c(2,3,3.5,1.5)[j],step=.1))),
    shiny::plotOutput(ns('plot'),height='320px'),shiny::div(class='table-wrap',shiny::tableOutput(ns('values'))),
    shiny::p(class='figure-caption','Adjacent ratio is next-category probability divided by the current category probability. Continue and Stop condition on reaching the current category. They are complementary. The last category has no next-stage comparison.'))
}
categorical_probability_server <- function(id) shiny::moduleServer(id,function(input,output,session){
  values<-shiny::reactive({w<-vapply(1:4,function(j){v<-input[[paste0('weight_',j)]];shiny::req(length(v)==1);v},numeric(1));categorical_probability_values(w)})
  output$values<-shiny::renderTable(values(),digits=4,na='—')
  output$plot<-shiny::renderPlot({d<-values();par(mar=c(4.5,4.5,1,1),bty='l',cex=1.1);barplot(d$Probability,names.arg=d$Category,ylim=c(0,1),col=c('#17634b','#b06c19','#386b91','#8460ac'),ylab='Category probability')},res=110)
})
