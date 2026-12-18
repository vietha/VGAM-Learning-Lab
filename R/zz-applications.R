# Four applied chapters use datasets distributed in VGAM itself.
application_lessons <- list(
 case_counts=course_lesson('Case study: accident counts and overdispersion','machinists · From a frequency table to Poisson and NB models.',list(
  '1 · The modelling question'=prose('How well do a Poisson model and a negative binomial model describe the distribution of accident counts over a shared three-month observation period? This historical dataset records 414 machinists in eight frequency-table rows. Each row is a possible accident count, not one individual. It contains no predictors for a regression slope.'),
  '2 · Understand the frequency table'=rich(math_block(r'(\ell(\boldsymbol\theta)=\sum_y n_y\log f(y;\boldsymbol\theta),\qquad n=\sum_y n_y=414)'),prose('accidents is the outcome value and ofreq is the number of machinists with that outcome. Use ofreq as a frequency weight, or expand the table to one observation per machinist. Do not regress ofreq as if it were the accident count. The absent row for seven accidents has observed frequency zero; seven remains in the model support.')),
  '3 · Specify and fit two complete distributions'=rich(math_block(r'(\text{Poisson: }\log\mu=\beta_0,\qquad\text{NB: }\log\mu=\beta_{10},\quad\log\kappa=\beta_{20},\quad\operatorname{Var}(Y)=\mu+\mu^2/\kappa)'),prose('Both intercept-only models estimate one common expected count; NB also estimates size. Thus a one-column response can still require two predictors. The common observation period makes this a simple count-distribution example. Different exposure durations would require a corresponding model adjustment.')),
  '4 · Read the fitted results'=prose('Read the log-link coefficient columns, then exponentiate to recover mean and NB size. Compare the sample variance with the mean, the predicted zero frequency and the right tail. The live table reports full weighted log likelihood, number of fitted parameters and AIC. Both models use the same individual outcomes and frequency weights, so their likelihoods are comparable.'),
  '5 · Assess model fit'=rich(prose('Compare observed and expected counts across the full displayed support, including the tail beyond the largest observed count. The square-root difference view makes smaller bins easier to inspect. It is a graphical diagnostic, not a calibrated hypothesis test; sparse tail bins should not be fed blindly into a Pearson chi-square approximation.'),prose('Explain which model better describes these observations, where it still misses, and why heterogeneous rates are one possible NB interpretation. The data alone do not identify the mechanism or establish differences between specific machinists.')),
  '6 · Practice the reasoning'=prose('Download the original frequency table. Refit using an expanded outcome vector and check that the log likelihoods and estimated parameters agree. Then explain why ordinary NB approaches Poisson when its estimated size is large, and why that is not the pattern expected when there is substantial residual overdispersion.')),
 r'(library(VGAM)
data("machinists", package = "VGAM")
N <- sum(machinists$ofreq)
# ~ 1 fits a common rate. weights counts the people represented by each row.
pois <- vglm(accidents ~ 1, poissonff(),
             weights = ofreq, data = machinists)
nb <- vglm(accidents ~ 1, negbinomial(),
           weights = ofreq, data = machinists)
coef(pois, matrix = TRUE)
coef(nb, matrix = TRUE)
c(Poisson = AIC(pois), NB = AIC(nb))
y <- with(machinists, rep(accidents, times = ofreq))
c(n = length(y), mean = mean(y), variance = var(y))
# The frequency-weighted and expanded fits should agree.
nb_expanded <- vglm(y ~ 1, negbinomial())
c(weighted = as.numeric(logLik(nb)), expanded = as.numeric(logLik(nb_expanded)))
)', 'What is the sampling unit in the machinists data?',c('A machinist; ofreq gives the number with each accident count','One frequency-table row is one machinist','ofreq is the accident response for each person'),'The eight rows summarize 414 individual outcomes; frequency weights retain their multiplicity.',help='negbinomial'),
 case_zeros=course_lesson('Case study: are possum zeros unusual?','lpossums · Compare a Poisson parent, NB and a ZIP mixture.',list(
  '1 · Separate the question from the histogram'=prose('Leadbeater’s possum abundance is recorded at 151 three-hectare sites in Victoria, Australia. There are many zero counts. Ask whether a Poisson distribution misses the variability and zeros, whether NB heterogeneity can explain them, and what a separate structural-zero mixture adds.'),
  '2 · Read the frequency table correctly'=prose('number is the site count and ofreq is the number of sites with that count. Zero is a recorded outcome. The missing row for count six means its frequency is zero in this table; it does not mean six was truncated from the sampling process. All models below are intercept-only because the table does not supply habitat predictors.'),
  '3 · Fit competing explanations'=rich(math_block(r'(\text{NB: }P(Y=0)=\left(\frac{\kappa}{\kappa+\mu}\right)^\kappa,\qquad\text{ZIP: }P(Y=0)=\pi+(1-\pi)e^{-\lambda})'),math_block(r'(\operatorname E_{\mathrm{ZIP}}(Y)=(1-\pi)\lambda,\qquad\pi=\operatorname{logit}^{-1}(\alpha_0),\quad\lambda=e^{\beta_0})'),prose('NB can itself generate more zeros than a Poisson model at the same mean. ZIP separates structural-zero probability from the rate in the Poisson component. A fitted pi is not the fraction of zeros observed, and lambda is not the overall response mean.')),
  '4 · Compare the entire fitted distribution'=prose('Use the live table to compare AIC and fitted zero frequencies, then inspect nonzero counts and the tail. A model can match the zero frequency while getting positive counts wrong. These fits use identical frequency-weighted outcomes and a complete probability model, so AIC is appropriate as a relative fit–complexity comparison.'),
  '5 · Interpret the ecological evidence'=prose('A better ZIP fit does not prove that some sites are structurally unsuitable, nor does a zero count prove true absence under imperfect detection. Habitat covariates, repeated sampling and detection information would be needed for richer ecological explanations. A usual chi-square likelihood-ratio test for pi = 0 is not automatically valid because the null is on a mixture boundary.'),
  '6 · Practice the reasoning'=prose('Before reading the table, predict which model will put the most mass on zero at its own fitted parameters. Inspect all three fits, then write a conclusion that separates descriptive evidence from the claimed biological mechanism. Download the data and reproduce the zero predictions by inverting the fitted link predictors.')),
 r'(library(VGAM)
data("lpossums", package = "VGAM")
# Use the same frequencies for all three fits so their AIC values are comparable.
pois <- vglm(number ~ 1, poissonff(), data = lpossums, weights = ofreq)
nb <- vglm(number ~ 1, negbinomial(), data = lpossums, weights = ofreq)
zip <- vglm(number ~ 1, zipoisson(), data = lpossums, weights = ofreq)
c(Poisson = AIC(pois), NB = AIC(nb), ZIP = AIC(zip))
coef(zip, matrix = TRUE)
# With only intercepts, every row has the same two predictors. Extract one.
eta <- predict(zip, type = "link")[1, ]
pi <- plogis(eta[1]); lambda <- exp(eta[2])
c(mean = (1-pi)*lambda, pzero = pi + (1-pi)*exp(-lambda))
N <- sum(lpossums$ofreq)
c(observed_zeros = sum(subset(lpossums, number == 0)$ofreq),
  ZIP_expected_zeros = N*(pi + (1-pi)*exp(-lambda)))
)', 'Does finding more zeros than Poisson predicts prove a structural-zero mechanism?',c('No; compare alternatives such as NB and investigate the sampling process','Yes; any extra zero is structural','Yes; fitted pi equals the observed zero fraction'),'NB can generate excess zeros relative to Poisson, and ecological detection and sampling also matter.',help='zipoisson'),
 case_ordinal=course_lesson('Case study: ordered disease categories','pneumo · Two cumulative links, one shared slope.',list(
  '1 · Understand the grouped response'=prose('The pneumo data contain eight exposure-duration groups of coalface workers. For each group, normal, mild and severe are counts in ordered disease categories. Exposure time is in years. Eight table rows do not mean eight workers, and the three count columns are categories of one response, not three independent diseases.'),
  '2 · Translate order into cumulative probabilities'=rich(math_block(r'(\log\frac{P(Y\le j\mid t)}{1-P(Y\le j\mid t)}=\alpha_j+\beta\log t,\qquad j=1,2)'),prose('Use the category order normal, mild, severe and reverse = FALSE. The first predictor models the cumulative probability of normal; the second models normal or mild. parallel = TRUE shares the exposure slope while retaining distinct intercepts. This is the proportional-odds assumption.'),math_block(r'(F_1=\operatorname{logit}^{-1}(\eta_1),\quad F_2=\operatorname{logit}^{-1}(\eta_2),\qquad(p_1,p_2,p_3)=(F_1,F_2-F_1,1-F_2))')),
  '3 · Fit a comparator without using the ordering'=prose('A multinomial logit model with normal as reference uses separate log odds for mild versus normal and severe versus normal. It has separate exposure slopes. Both models predict the same three category probabilities, but their predictor meanings and constraints differ. The live plot compares them over the observed exposure range.'),
  '4 · Interpret slopes on the stated scale'=prose('A common cumulative slope describes a change per unit of log exposure, not per extra year. Doubling exposure changes the log predictor by beta times log(2), so the cumulative-odds multiplier is exp(beta*log(2)). With this lower-tail convention, a negative slope shifts cumulative probabilities toward more severe categories as exposure rises. Always state the tail convention before interpreting the sign.'),
  '5 · Check coherence and grouped predictions'=prose('Each predicted category probability must be nonnegative and the three must sum to one. Inspect observed proportions at each group alongside curves, remembering that group totals differ. Compare predicted and observed counts using those totals. The two links are cumulative quantities, so separately applying plogis() does not directly give the three category probabilities.'),
  '6 · Model comparison and interpretation'=prose('AIC offers a same-outcome likelihood comparison. The linear multinomial-logit model and proportional cumulative-logit model are different specifications; do not automatically treat them as a standard nested pair for a likelihood-ratio test. The dataset is historical and aggregated; the analysis describes associations and does not identify a causal effect for an individual worker.'),
  '7 · Practice the reasoning'=prose('At an exposure within the observed range, recover cumulative probabilities from the ordinal link predictions and reconstruct the three category probabilities. Verify them against type = "response". Then inspect constraints() and identify exactly which coefficients are shared.')),
 r'(library(VGAM)
data("pneumo", package = "VGAM")
d <- transform(pneumo, let = log(exposure.time))
# cbind orders the counts by severity. parallel shares the slope across cutoffs.
ord <- vglm(cbind(normal, mild, severe) ~ let,
  cumulative(parallel = TRUE, reverse = FALSE), data = d)
mlm <- vglm(cbind(normal, mild, severe) ~ let,
  multinomial(refLevel = "normal"), data = d)
coef(ord, matrix = TRUE)
constraints(ord)
c(Ordinal = AIC(ord), Multinomial = AIC(mlm))
new <- data.frame(let = log(30))
eta <- predict(ord, newdata = new, type = "link")
# Convert cumulative logits to probabilities, then subtract adjacent totals.
F <- plogis(eta[1, ])
p <- c(normal = F[1], mild = F[2]-F[1], severe = 1-F[2])
p
predict(ord, newdata = new, type = "response")
sum(p)
)', 'In the lower-tail ordinal model, what does plogis(eta2) return?',c('P(normal or mild), the second cumulative probability','P(mild) alone','P(severe) alone'),'To obtain the mild category probability, subtract the first cumulative probability from the second.',help='cumulative'),
 case_ecology=course_lesson('Case study: plant presence along altitude','hunua · From a linear logit effect to a fitted VGAM smooth.',list(
  '1 · Begin with a binary response'=prose('The hunua dataset records presence or absence of 17 plant species and altitude at 392 forest sites in the Hunua Ranges, southern Auckland. Each site covers 200 square metres. Choose Kauri (agaaus) or Rewarewa (kniexc) and ask how its probability of recorded presence changes with altitude.'),
  '2 · Start with a linear effect on the log-odds scale'=rich(math_block(r'(Y_i\mid h_i\sim\operatorname{Bernoulli}(p_i),\qquad\operatorname{logit}(p_i)=\beta_0+\beta_1h_i)'),prose('The outcome is 0 or 1, but the predictor is unrestricted. Apply the inverse logit to obtain a probability. A straight predictor need not give a straight probability curve; the logistic inverse itself bends. A nonlinear curve on the probability scale alone is not evidence that a smooth is needed.')),
  '3 · Allow a smooth predictor'=rich(math_block(r'(\operatorname{logit}(p_i)=\beta_0+f(h_i),\qquad p_i=\frac1{1+\exp[-\beta_0-f(h_i)]})'),prose('Fit vgam() using the same binomial family and logit link but replace the straight altitude term with s(altitude). Change degrees of freedom in the lab to see which features depend on smoothing flexibility. The example concerns one species at a time; the package also supports multiple-response models with additional assumptions.')),
  '4 · Relate the fit to actual observations'=prose('The live plot overlays both fitted probability curves with presence proportions in altitude bins. Marker sizes reflect bin sample counts. These proportions summarize the data for visualization; the models are fitted to individual site records, not to the binned points. The prediction grid stays inside the observed altitude range.'),
  '5 · Inspect training fit without calling it validation'=prose('The lab reports average negative log probability of the observed binary outcomes for the fitted training data. Smaller training log loss describes better fit on those data, but extra flexibility can fit noise. A proper predictive comparison should use held-out data or cross-validation; spatially nearby sites may need a spatially structured validation strategy.'),
  '6 · Ecological interpretation'=prose('Altitude can stand in for other environmental variables, and forest sites may be spatially dependent. Recorded absence can also differ from true absence under imperfect detection. The fitted curve describes an association under the chosen model. Keep predictions within the observed altitude range and distinguish an ecological association from a causal explanation.'),
  '7 · Practice the reasoning'=prose('Compare both species with two and five degrees of freedom. Describe which parts of the fitted relationship change and where altitude bins contain few sites. Then reproduce the fitted probabilities from the link predictions with plogis(), and design a held-out comparison before choosing a smoother for prediction.')),
 r'(library(VGAM)
data("hunua", package = "VGAM")
d <- data.frame(altitude = hunua$altitude, y = hunua$agaaus)
# Compare a straight line and a smooth on the logit scale.
linear <- vglm(y ~ altitude, binomialff(), data = d)
smooth <- vgam(y ~ s(altitude, df = 3), binomialff(), data = d)
grid <- data.frame(altitude = seq(min(d$altitude), max(d$altitude), length.out = 160))
# Predict both probabilities at the same altitudes for a direct comparison.
p1 <- as.numeric(predict(linear, grid, type = "response"))
p2 <- as.numeric(predict(smooth, grid, type = "response"))
matplot(grid$altitude, cbind(p1, p2), type = "l", lty = c(2, 1),
  xlab = "Altitude (m)", ylab = "Probability of recorded presence", ylim = c(0, 1))
eta <- predict(smooth, grid, type = "link")
max(abs(plogis(as.numeric(eta)) - p2))
)', 'Does a lower training log loss establish better prediction at new sites?',c('No; assess held-out performance and consider spatial dependence','Yes; training fit is the same as validation','Yes; a smooth always predicts better'),'Training performance is optimistic; model choice for prediction needs a suitable validation design.',help='vgam')
)
case_configuration <- list(
 case_counts=list(dataset='machinists',kind='counts',book='Book ch. 11 · Discrete families; machinists dataset help',source=2L,pages='5:6',prereq='GLM basics → likelihood → discrete families',dictionary=c(accidents='Accident count during three months',ofreq='Number of machinists with that count (frequency weight)')),
 case_zeros=list(dataset='lpossums',kind='zeros',book='Book ch. 17 · Special-zero count models; lpossums dataset help',source=1L,pages='17:20',prereq='Count-frequency case study → ZIP model and links',dictionary=c(number='Possum count at a three-hectare site',ofreq='Number of sites with that count (frequency weight)')),
 case_ordinal=list(dataset='pneumo',kind='ordinal',book='Book ch. 14 · Categorical data; cumulative and pneumo help',source=1L,pages='6:9',prereq='VGLM links → constraints → inference',dictionary=c(exposure.time='Exposure duration in years',normal='Workers in the normal category',mild='Workers in the mild category',severe='Workers in the severe category',let='Analysis variable added as log(exposure.time)')),
 case_ecology=list(dataset='hunua',kind='ecology',book='Book ch. 4 · VGAMs; binomialff and hunua help',source=1L,pages='7:9',prereq='Logit link → VGAM smoothing → diagnostics',dictionary=c(altitude='Metres above sea level',agaaus='Kauri recorded presence: 1; recorded absence: 0',kniexc='Rewarewa recorded presence: 1; recorded absence: 0',other_species='The original dataset contains 15 additional presence/absence columns'))
)
for(id in names(application_lessons)) {
  x<-application_lessons[[id]];cfg<-case_configuration[[id]]
  x$objectives<-switch(id,
    case_counts=c('Fit frequency-weighted Poisson and NB models','Interpret size and diagnose fitted count frequencies'),
    case_zeros=c('Compare Poisson, NB and ZIP on the same real outcomes','Separate observed zeros, structural probability and response mean'),
    case_ordinal=c('Recover category probabilities from cumulative links','Interpret shared slopes and inspect grouped predictions'),
    case_ecology=c('Compare linear and smooth effects on the logit scale','Distinguish training fit from predictive validation'))
  x$id<-id;x$part<-'V · Distribution applications';x$book_ref<-cfg$book;x$source<-cfg$source;x$slide_pages<-cfg$pages
  x$prerequisites<-cfg$prereq;x$lab<-'none';x$application<-cfg
  application_lessons[[id]]<-x
}
existing_chapters<-setNames(chapters,vapply(chapters,`[[`,character(1),'id'))
course_order<-c('orientation','glm','likelihood','links','irls','constraints','design','inference','smooth','reducedrank','software','families','case_counts','zip','case_zeros','case_ordinal','case_ecology','vfl','gaitd','flation','boundary')
chapters<-unname(c(existing_chapters,application_lessons)[course_order])
resources_id<-length(chapters)+1L
# Refresh the overview after inserting the case studies.
chapters[[1]]$sections[['Explore the course']]<-rich(shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Part'),shiny::tags$th('Lessons'))),shiny::tags$tbody(lapply(unique(vapply(chapters,`[[`,character(1),'part')),function(part)shiny::tags$tr(shiny::tags$td(part),shiny::tags$td(paste(vapply(Filter(function(z)z$part==part,chapters),`[[`,character(1),'title'),collapse=' · '))))))))

case_study_ui <- function(x) {
  cfg<-x$application
  shiny::div(id='experiment',class='lab-card',shiny::span(class='eyebrow','WORKED APPLICATION · REAL PACKAGE DATA'),shiny::h2('Inspect the data and fit the model'),
    shiny::p(shiny::strong(cfg$dataset),' is distributed with VGAM. ',switch(cfg$kind,
      counts='Compare Poisson with NB. Switch to square-root frequency differences and look for runs of bars above zero, where the model predicts too few observations.',
      zeros='Compare the observed and expected zero frequencies under Poisson, NB and ZIP. Check positive counts too. Which model captures both the spike and the tail?',
      ordinal='Hold exposure at 30 years and switch models. Compare the category probabilities, then increase exposure to 40 years. Which categories gain probability?',
      ecology='Keep the species fixed and compare 2 and 5 degrees of freedom. Look for changes in curve shape near the edges, where observations may be sparse.')),
    shiny::p(shiny::a('Dataset documentation ↗',href=paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',cfg$dataset,'.html'),target='_blank',rel='noopener')),
    shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Variable'),shiny::tags$th('Meaning'))),shiny::tags$tbody(lapply(names(cfg$dictionary),function(nm)shiny::tags$tr(shiny::tags$td(shiny::tags$code(nm)),shiny::tags$td(cfg$dictionary[[nm]])))))),
    shiny::tags$details(shiny::tags$summary('Preview the original dataset'),shiny::div(class='table-wrap',shiny::tableOutput('case_preview'))),
    if(cfg$kind %in% c('counts','zeros'))shiny::div(class='lab-controls',shiny::selectInput('case_count_model','Inspect model',choices=if(cfg$kind=='counts')c('Poisson','NB') else c('Poisson','NB','ZIP'),selected=if(cfg$kind=='counts')'NB' else 'ZIP'),shiny::selectInput('case_count_view','Plot',choices=c('Observed and expected frequencies'='frequency','Square-root frequency differences'='rootogram'))),
    if(cfg$kind=='ordinal')shiny::div(class='lab-controls',shiny::selectInput('case_ordinal_model','Inspect model',choices=c('Proportional cumulative logit'='Ordinal','Multinomial logit'='Multinomial')),shiny::sliderInput('case_exposure','Inspect exposure duration (years)',5.8,51.5,30,step=.1)),
    if(cfg$kind=='ecology')shiny::div(class='lab-controls',shiny::selectInput('case_species','Species',choices=c('Kauri · agaaus'='agaaus','Rewarewa · kniexc'='kniexc')),shiny::sliderInput('case_df','Smooth degrees of freedom',2,5,3,step=1)),
    shiny::plotOutput('case_plot',height='380px'),shiny::uiOutput('case_interpretation'),
    shiny::h3('Compare fitted results'),shiny::div(class='table-wrap',shiny::tableOutput('case_comparison')),
    if(cfg$kind=='ordinal')shiny::div(class='table-wrap',shiny::tableOutput('case_probabilities')),
    shiny::tags$details(shiny::tags$summary('Inspect coefficients and constraints'),shiny::verbatimTextOutput('case_coefficients')),
    shiny::tags$details(shiny::tags$summary('Inspect observed and fitted values'),shiny::div(class='table-wrap',shiny::tableOutput('case_diagnostics'))),
    shiny::div(class='download-row',shiny::downloadButton('download_case_data','Original dataset · CSV'))
  )
}

application_server <- function(input,output,session,current) {
  cfg<-shiny::reactive({x<-current();shiny::req(!is.null(x$application));x$application})
  result<-shiny::reactive({
    c<-cfg()
    if(c$kind %in% c('counts','zeros'))fit_count_case(c$dataset)
    else if(c$kind=='ordinal')fit_ordinal_case()
    else {shiny::req(input$case_species,input$case_df);fit_ecology_case(input$case_species,input$case_df)}
  })
  selected_count<-shiny::reactive({shiny::req(input$case_count_model);shiny::validate(shiny::need(input$case_count_model %in% names(result()$fits),'Choose a model listed for this dataset.'));input$case_count_model})
  selected_ordinal<-shiny::reactive({shiny::req(input$case_ordinal_model);shiny::validate(shiny::need(input$case_ordinal_model %in% c('Ordinal','Multinomial'),'Choose one of the listed ordinal comparators.'));input$case_ordinal_model})
  point_probabilities<-shiny::reactive({
    shiny::req(cfg()$kind=='ordinal',input$case_exposure)
    as.numeric(predict(result()$fits[[selected_ordinal()]],newdata=data.frame(let=log(input$case_exposure)),type='response'))
  })
  output$case_preview<-shiny::renderTable({head(result()$raw,8)},digits=2,rownames=FALSE)
  output$case_comparison<-shiny::renderTable({result()$comparison},digits=4,rownames=FALSE)
  output$case_plot<-shiny::renderPlot({
    r<-result();c<-cfg();par(mar=c(5,4.7,1.2,1),bty='l',cex=1.1,col.axis='#303b48',col.lab='#303b48')
    green<-'#175c48';gold<-'#a56518'
    if(c$kind %in% c('counts','zeros')) {
      expected<-r$N*r$pmfs[[selected_count()]]
      if(identical(input$case_count_view,'rootogram')) {
        difference<-sqrt(r$observed)-sqrt(expected)
        barplot(difference,names.arg=r$labels,col=green,xlab='Outcome count (last bin is the remaining tail)',ylab='√observed − √expected',cex.names=.85);abline(h=0,col='#607084')
      } else {
        barplot(rbind(r$observed,expected),beside=TRUE,names.arg=r$labels,col=c('#b9c5cf',green),xlab='Outcome count (last bin is the remaining tail)',ylab='Number of observations',cex.names=.85,ylim=c(0,max(c(r$observed,expected))*1.22))
        legend('topright',c('Observed',paste(selected_count(),'expected')),fill=c('#b9c5cf',green),bty='n',cex=.85)
      }
    } else if(c$kind=='ordinal') {
      p<-r$probabilities[[selected_ordinal()]];cols<-c(green,gold,'#6579a0')
      matplot(r$grid$exposure.time,p,type='l',lty=1:3,col=cols,lwd=2.5,ylim=c(0,1),xlab='Exposure duration (years)',ylab='Category probability')
      obs<-as.matrix(r$data[,c('normal','mild','severe')])/r$totals
      for(j in 1:3)points(r$data$exposure.time,obs[,j],col=cols[j],pch=c(16,17,15)[j],cex=.65+sqrt(r$totals/max(r$totals))*.65)
      abline(v=input$case_exposure,lty=3,col='#8995a3');legend('topright',c('Normal','Mild','Severe'),col=cols,lty=1:3,lwd=2,bty='n',cex=.85)
    } else {
      plot(r$grid$altitude,r$p_linear,type='l',lty=2,lwd=2.5,col=gold,ylim=c(0,1),xlab='Altitude (metres)',ylab='Probability of recorded presence')
      lines(r$grid$altitude,r$p_smooth,lwd=2.5,col=green)
      points(r$empirical$altitude,r$empirical$proportion,pch=21,bg='#c7d3cd',col=green,cex=.6+sqrt(r$empirical$n/max(r$empirical$n))*1.5)
      legend('topright',c('Linear logit','VGAM smooth','Binned observations'),col=c(gold,green,green),lty=c(2,1,NA),pch=c(NA,NA,21),bty='n',cex=.85)
    }
  },bg='white',res=110)
  output$case_interpretation<-shiny::renderUI({
    r<-result();c<-cfg()
    if(c$kind %in% c('counts','zeros')) {
      row<-r$comparison[r$comparison$Model==selected_count(),]
      shiny::div(class='callout',sprintf('%d table rows represent %d %s. Sample mean %.3f; sample variance %.3f. %s predicts %.1f zeros, versus %d observed. Expected frequencies include the unobserved upper tail and sum to %d.',nrow(r$raw),r$N,if(c$kind=='counts')'machinists' else 'sites',r$empirical_mean,r$empirical_variance,selected_count(),row$Expected_zeros,r$observed[1],r$N))
    } else if(c$kind=='ordinal') {
      p<-point_probabilities();shiny::div(class='callout',sprintf('%d exposure groups represent %d workers. At %.1f years, the %s probabilities are normal %.3f, mild %.3f and severe %.3f (sum %.6f). Curves are fitted; markers show observed group proportions.',nrow(r$raw),sum(r$totals),input$case_exposure,selected_ordinal(),p[1],p[2],p[3],sum(p)))
    } else shiny::div(class='callout',sprintf('%d sites; observed presence %.1f%%. Both fits use a logit link. The smoother has %d selected degrees of freedom. Losses below are computed on the training observations; no held-out validation or causal effect is estimated.',nrow(r$data),100*mean(r$data$y),input$case_df))
  })
  output$case_probabilities<-shiny::renderTable({
    p<-point_probabilities();data.frame(Category=c('Normal','Mild','Severe'),Probability=p)
  },digits=5,rownames=FALSE)
  output$case_coefficients<-shiny::renderPrint({
    r<-result();c<-cfg()
    if(c$kind %in% c('counts','zeros')) {f<-r$fits[[selected_count()]];print(coef(f,matrix=TRUE));cat('\nConstraints\n');print(VGAM::constraints(f))}
    else if(c$kind=='ordinal') {f<-r$fits[[selected_ordinal()]];print(coef(f,matrix=TRUE));cat('\nConstraints\n');print(VGAM::constraints(f))}
    else {cat('Linear logit coefficients\n');print(coef(r$linear,matrix=TRUE));cat('\nSmooth-model coefficients (interpret the fitted smooth as a function)\n');print(coef(r$smooth))}
  })
  output$case_diagnostics<-shiny::renderTable({
    r<-result();c<-cfg()
    if(c$kind %in% c('counts','zeros')) {
      expected<-r$N*r$pmfs[[selected_count()]]
      data.frame(Count=r$labels,Observed=r$observed,Expected=expected,Sqrt_difference=sqrt(r$observed)-sqrt(expected))
    } else if(c$kind=='ordinal') {
      p<-as.matrix(predict(r$fits[[selected_ordinal()]],type='response'));observed<-r$data[,c('normal','mild','severe')]
      data.frame(Exposure=r$data$exposure.time,Total=r$totals,Normal_observed=observed$normal,Normal_expected=r$totals*p[,1],Mild_observed=observed$mild,Mild_expected=r$totals*p[,2],Severe_observed=observed$severe,Severe_expected=r$totals*p[,3])
    } else data.frame(r$empirical,Linear=as.numeric(predict(r$linear,newdata=r$empirical,type='response')),Smooth=as.numeric(predict(r$smooth,newdata=r$empirical,type='response')))
  },digits=3,rownames=FALSE)
  script<-shiny::reactive({
    x<-current();c<-cfg();code<-x$code
    if(c$kind=='ecology') {
      shiny::req(input$case_species,input$case_df)
      code<-gsub('y = hunua$agaaus',paste0('y = hunua$',input$case_species),code,fixed=TRUE)
      code<-gsub('df = 3',paste0('df = ',as.integer(input$case_df)),code,fixed=TRUE)
    } else if(c$kind=='ordinal') {
      code<-gsub('data.frame(let = log(30))',sprintf('data.frame(let = log(%.1f))',input$case_exposure),code,fixed=TRUE)
      code<-paste(code,sprintf('\n# Current model: %s\nselected <- %s',selected_ordinal(),if(selected_ordinal()=='Ordinal')'ord' else 'mlm'),
        'predict(selected, newdata = new, type = "response")',
        'grid <- data.frame(exposure.time = seq(min(d$exposure.time), max(d$exposure.time), length.out = 160))',
        'grid$let <- log(grid$exposure.time)',
        'p <- predict(selected, grid, type = "response")',
        'matplot(grid$exposure.time, p, type = "l", lty = 1:3, ylim = c(0,1), xlab = "Exposure (years)", ylab = "Category probability")',sep='\n')
    }
    else {
      selected<-selected_count();variable<-switch(selected,Poisson='pois',NB='nb',ZIP='zip')
      code<-paste(code,sprintf('\n# Current comparison view: %s\nselected <- %s',selected,variable),
        sprintf('support <- 0:%d',max(result()$support)),
        'eta <- as.numeric(predict(selected, type = "link")[1, ])',
        switch(selected,Poisson='prob <- dpois(support, exp(eta[1]))',NB='prob <- dnbinom(support, mu = exp(eta[1]), size = exp(eta[2]))',ZIP='prob <- dzipois(support, lambda = exp(eta[2]), pstr0 = plogis(eta[1]))'),
        sprintf('N <- sum(%s$ofreq)',c$dataset),
        'expected <- N*c(prob, 1-sum(prob))',
        sprintf('observed <- vapply(support, function(k) sum(%s$ofreq[%s$%s == k]), numeric(1))',c$dataset,c$dataset,if(c$kind=='counts')'accidents' else 'number'),
        'observed <- c(observed, 0)',
        'labels <- c(as.character(support), "remaining tail")',
        'data.frame(bin = labels, observed = observed, expected = expected)',
        if(identical(input$case_count_view,'rootogram'))'barplot(sqrt(observed)-sqrt(expected), names.arg = labels, ylab = "Square-root frequency difference")' else 'barplot(rbind(observed, expected), beside = TRUE, names.arg = labels, col = c("grey70", "seagreen"))',sep='\n')
    }
    code
  })
  output$case_script_code<-shiny::renderText(script())
  output$download_case_data<-shiny::downloadHandler(filename=function()paste0(cfg()$dataset,'.csv'),content=function(file)write.csv(result()$raw,file,row.names=FALSE))
  output$download_case_script<-shiny::downloadHandler(filename=function()paste0(cfg()$dataset,'-analysis.R'),content=function(file)writeLines(script(),file))
}
