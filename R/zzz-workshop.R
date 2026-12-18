# Formal terminology and a visual treatment of workshop session 5.
formal_titles<-c(orientation='Introduction',glm='Linear and Generalized Linear Models',likelihood='Likelihood, Score and Information',links='Parameter Link Functions for VGLMs',irls='VGLM Estimation: Fisher Scoring and IRLS',constraints='Constraint Matrices',design='Predictor-Specific Covariates and Design Matrices',inference='VGLM Inference and Diagnostics',smooth='Vector Generalized Additive Models',reducedrank='Reduced-Rank VGLMs and Ordination',software='The VGAM Package',families='Univariate Discrete Distributions',zip='Zero-Inflated Poisson Regression',vfl='Variance Factorized Loglinear Models',gaitd='GAITD Regression',flation='Generally-Flated Regression',boundary='Parameter Space Inference',case_counts='Poisson and Negative Binomial Models: Machinists',case_zeros='Zero-Inflated Models: Leadbeater’s Possums',case_ordinal='Ordinal Regression: Pneumoconiosis',case_ecology='Binary VGAMs: Hunua Plant Presence')
for(i in seq_along(chapters))chapters[[i]]$title<-unname(formal_titles[chapters[[i]]$id])
# Synchronize references in the introduction after formalizing chapter names.
chapters[[1]]$sections[['Explore the course']]<-rich(shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Part'),shiny::tags$th('Chapters'))),shiny::tags$tbody(lapply(unique(vapply(chapters,`[[`,character(1),'part')),function(part)shiny::tags$tr(shiny::tags$td(part),shiny::tags$td(paste(vapply(Filter(function(z)z$part==part,chapters),`[[`,character(1),'title'),collapse=' · '))))))))
bi<-chapter_index('boundary')
chapters[[bi]]$subtitle<-'Regularity, the Hauck–Donner effect, COPS/COPSD and the Wald statistic derivative measure.'
chapters[[bi]]$objectives<-c('Compare Wald, likelihood-ratio and score inference','Connect parameter-space geometry to HDE, COPS and WSDM','Inspect separation through the workshop’s diagnostic trajectories')
chapters[[bi]]$time<-'50–70 min';chapters[[bi]]$slide_pages<-'4:58';chapters[[bi]]$lab<-'none'
chapters[[bi]]$code<-r'(library(VGAM)
# Hauck–Donner's two-group example (workshop slides 14–16).
N <- 100; R0 <- 25; R <- 92
d <- data.frame(group = c(0, 1), yes = c(R0, R), no = c(N-R0, N-R))
fit <- vglm(cbind(yes, no) ~ group, binomialff(), data = d)
null <- vglm(cbind(yes, no) ~ 1, binomialff(), data = d)
coef(fit)
coef(fit)/sqrt(diag(vcov(fit)))
2*(logLik(fit)-logLik(null))
hdeff(fit)
cops(fit); copsd(fit); wsdm(fit)
# The workshop's complete-separation example.
Nmax <- 25
d <- data.frame(y = c(rep(0, Nmax), 1, rep(1, Nmax-1)),
                x = c(seq(0, .5, length.out=Nmax), seq(.5, 1, length.out=Nmax)))
d$y[Nmax] <- 1
# Nonconvergence and extreme estimates are the subject of this experiment.
for (it in c(3, 6, 12)) {
  g <- glm(y ~ x, binomial(), data=d, etastart=rep(0,nrow(d)),
           control=glm.control(maxit=it))
  print(cbind(estimate=coef(g), SE=sqrt(diag(vcov(g))),
              COPS=cops3(g), COPSD=copsd3(g), WSDM=wsdm3(g)))
}
)'
chapters[[bi]]$question<-'What is the HDE detection criterion for the positive branch of a signed Wald curve?'
chapters[[bi]]$choices<-c('The signed Wald statistic has a negative derivative as the estimate moves farther from the null','Any large coefficient automatically proves HDE','A converged model cannot exhibit HDE')
chapters[[bi]]$explanation<-'On the positive branch, a negative derivative means that moving farther from the null reduces the signed Wald statistic. HDE concerns the geometry of inference and can occur even when fitting converges.'

psi_reference<-function(pages)shiny::p(class='figure-caption','Reference: Thomas W. Yee (2026), Parameter Space Inference, Auckland workshop, source pages ',pages,'. ',shiny::a('Related VGAM documentation ↗',href='https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html',target='_blank',rel='noopener'))
cops_map_ui <- function() {
  # The ellipses are schematic. Their radii do not encode COPSD.
  regions <- c('Extreme','Strong','Moderate','Weak','Faint')
  colours <- c('#b32628','#a74706','#146342','#2355a1','#66359b')
  outlines <- vapply(seq_along(regions),function(i){
    guide <- i %in% c(2,4)
    sprintf('<g class="%s"><ellipse cx="180" cy="%d" rx="%d" ry="%d" fill="none" stroke="%s" stroke-width="%s" %s/><text x="180" y="%d" fill="%s">%s HDE</text></g>',
      if(guide)'cops-guide' else 'cops-landmark',158+16*(i-1),165-33*(i-1),120-24*(i-1),
      colours[i],if(guide)'1.2' else if(i==5)'1.4' else '2.7',
      if(guide)'stroke-dasharray="3 3"' else '',26+40*(i-1),colours[i],regions[i])
  },character(1))
  tags$figure(class='cops-map',
    tags$figcaption(strong('The centre and the Hauck–Donner effect (HDE)'),
      prose('The plus sign marks the centre of the parameter space (COPS) when a unique finite centre exists. Read upward from the plus sign to follow the regions of increasing severity.')),
    tags$input(type='checkbox',id='cops_guides',checked='checked'),
    tags$label(`for`='cops_guides','Show intermediate guides'),
    HTML(paste0('<svg viewBox="0 0 360 298" role="img" aria-labelledby="cops-title cops-desc" xmlns="http://www.w3.org/2000/svg">
      <title id="cops-title">Centre of the parameter space</title>
      <desc id="cops-desc">A plus marks COPS inside the no-effect region. Moving outward, the regions are faint, weak, moderate, strong and extreme. The centre lies below the geometric midpoint.</desc>
      <g text-anchor="middle" font-size="13" font-weight="600" font-family="system-ui,sans-serif">',
      paste(outlines,collapse=''),
      '<text x="180" y="218" fill="#66359b">No HDE</text>
      <path d="M180 224v14 M173 231h14" stroke="#66359b" stroke-width="3"/>
      </g></svg>')),
    tags$figcaption(class='figure-caption',
      prose('Thick solid contours mark the objective landmarks in the workshop diagram. Dashed contours are intermediate guides. The thin inner contour encloses the region labelled “No HDE”.'),
      prose('The centre need not sit halfway between the boundaries. It is defined by the peak of information. The spacing of these ellipses is illustrative and cannot be used to calculate COPS distance (COPSD).'),
      tags$cite('Adapted from Thomas W. Yee, Parameter Space Inference, slide 11, Auckland workshop, 16 December 2026.')))
}

psi_ui<-function(x,practice) {
  bslib::navset_tab(id='psi_tabs',selected='background',
    bslib::nav_panel('Background',value='background',
      shiny::h2('1 · A coefficient and its standard error'),
      prose('A test starts with a proposed value for a coefficient. Subtract that value from the estimate and divide by its estimated standard error. This signed Wald statistic measures the estimated distance in standard errors. Squaring it gives the usual one-parameter Wald statistic.'),
      math_block(r'(H_{0s}:\beta_s=\beta_{s0},\qquad\widetilde W_s=\frac{\widehat\beta_s-\beta_{s0}}{\widehat{\mathrm{SE}}(\widehat\beta_s)},\qquad W_s=\widetilde W_s^2)'),
      shiny::h2('2 · Information near a boundary'),
      prose('The parameter space contains all allowed parameter values. For a probability the interior lies between zero and one. Near either endpoint, a small change in probability can correspond to a large change in log odds.'),
      x$sections[[bridges$boundary$title]],
      shiny::tagList(shiny::plotOutput('psi_geometry_plot',height='350px'),prose('Calculated intercept-only logit example with 100 trials. Expected information is maximal at log-odds zero; vertical lines mark the first signed-Wald turning points. These are model-specific calculations, not a universal partition of parameter space.')),
      shiny::h2('3 · The Hauck–Donner effect'),
      prose('If the standard error grows faster than the distance from the null, the absolute Wald statistic can decrease. This can happen while the estimate is still inside the parameter space. Compare the two log odds below, then use Test Statistics to compare alternative tests.'),
      x$sections[['Numerical example']],
      shiny::tags$details(shiny::tags$summary('Regularity and regions of the parameter space'),
      prose('The closure of the parameter space includes its interior and its boundary. Within the interior, the second equation separates the region with the Hauck–Donner effect from the remaining region.'),
      math_block(r'(\overline\Theta=\Theta^{\circ}\cup\partial\Theta,\qquad\Theta^{\circ}=\Theta^{\circ\circ}\cup\Theta_{\mathrm{HDE}})'),
      shiny::h3('Regularity conditions'),
      shiny::tags$ul(lapply(c('A fixed parameter dimension and identifiable parameters.','A common support and an open parameter domain.','A true parameter in the interior.','Sufficient differentiability and integrability to interchange differentiation and integration.'),shiny::tags$li)),
      prose('These conditions support the familiar likelihood approximations. Parameter-dependent support, non-identifiability, separation and boundary estimates require specific examination rather than a blanket large-sample rule.')),
      x$sections[['Review question']],
      psi_reference('4–13')),
    bslib::nav_panel('Test Statistics',value='statistics',
      shiny::h2('Wald, Likelihood-Ratio and Score Statistics'),
      math_block(r'(W=(\widehat\theta-\theta_0)^2\,I(\widehat\theta),\quad L=2[\ell(\widehat\theta)-\ell(\theta_0)],\quad S=U(\theta_0)^2/I(\theta_0))'),
      prose('These are one-parameter formulas. Nuisance parameters require the corresponding profile or efficient-information treatment. Wald inference depends on parameterization; likelihood-ratio inference compares the same fitted distributions across equivalent coordinates.'),
      bslib::navset_pill(id='psi_statistics_view',
        bslib::nav_panel('Links and test curves',value='links',
          shiny::div(class='lab-controls',shiny::selectInput('psi_link','Model and link',choices=c('Binomial · logit'='logit','Binomial · probit'='probit','Binomial · complementary log-log'='cloglog','Binomial · Cauchit'='cauchit','Poisson · log'='poisson')),shiny::sliderInput('psi_n','Sample size n',20,500,100,step=20),shiny::selectInput('psi_stat_scale','Display',choices=c('Signed square roots'='signed','Squared statistics'='squared'))),
          shiny::plotOutput('psi_tests_plot',height='390px'),shiny::uiOutput('psi_tests_note'),
          math_block(r'(I_\eta=n\frac{[p'(\eta)]^2}{p(\eta)[1-p(\eta)]},\qquad\widetilde W(\eta;\eta_0)=(\eta-\eta_0)\sqrt{I_\eta})'),
          NULL),
        bslib::nav_panel('NB reparameterization',value='nb',
          prose('The workshop uses the machinists data to compare inference for NB size and log size. Here the mean is held at the sample mean; both coordinates describe the same size parameter and the same likelihood. Change the common null size and compare the two Wald statistics.'),
          shiny::sliderInput('psi_null_size','Null size κ₀',.2,2,.8,step=.05),shiny::plotOutput('psi_nb_plot',height='390px'),shiny::div(class='table-wrap',shiny::tableOutput('psi_nb_table')),NULL)),
      psi_reference('7–13')),
    bslib::nav_panel('Hauck–Donner Effect',value='hde',
      shiny::h2('The Hauck–Donner Effect'),
      prose('Recreate the workshop’s two-group binomial example. Each group has N = 100 observations. Hold the first group fixed and move the success count in the second group toward an endpoint.'),
      shiny::div(class='lab-controls',shiny::selectInput('psi_R0','Baseline successes R₀',choices=c(25,50),selected=25),shiny::sliderInput('psi_R','Second-group successes R',1,99,92,step=1),shiny::selectInput('psi_hd_view','Diagnostic view',choices=c('Squared test statistics'='statistics','Signed Wald and its derivative'='derivative','Test p-values'='pvalues'))),
      shiny::div(class='table-wrap',shiny::tableOutput('psi_hd_data')),math_block(r'(\widehat\beta_2=\operatorname{logit}(R/N)-\operatorname{logit}(R_0/N),\quad\widehat{\mathrm{SE}}(\widehat\beta_2)^2=\frac1{Np_0(1-p_0)}+\frac1{Np_1(1-p_1)})'),
      shiny::plotOutput('psi_hd_plot',height='390px'),shiny::uiOutput('psi_hd_note'),shiny::div(class='table-wrap',shiny::tableOutput('psi_hd_table')),
      prose('With R₀ = 25, the positive-branch Wald curve begins to decrease beyond approximately R = 91. Likelihood-ratio evidence continues to strengthen. The comparison illustrates why a large Wald p-value should be interpreted alongside the parameter-space geometry.'),
      NULL,NULL,psi_reference('14–19')),
    bslib::nav_panel('HDE Detection',value='detection',
      shiny::h2('HDE Detection through Wald Derivatives'),
      math_block(r'(\widetilde W(\eta;0)=\frac{\sqrt n\,\eta}{2\cosh(\eta/2)},\qquad\widetilde W'(\eta;0)=\frac{\sqrt n}{2\cosh(\eta/2)}\left[1-\frac\eta2\tanh(\eta/2)\right])'),
      prose('For the intercept-only logistic model, the first derivative locates the turning points. Higher derivatives provide successive landmarks used in the WSDM construction. The horizontal line is zero; the dashed vertical lines mark roots of the selected derivative.'),
      shiny::div(class='lab-controls',shiny::sliderInput('psi_derivative','Derivative order ν',0,5,1,step=1),shiny::sliderInput('psi_eta','Inspect log-odds η',-8,8,2.5,step=.1)),
      shiny::plotOutput('psi_derivatives_plot',height='390px'),shiny::div(class='table-wrap',shiny::tableOutput('psi_roots_table')),
      math_block(r'(w_\nu[0]=\{\eta:\widetilde W^{(\nu)}(\eta;0)=0\},\quad w_1^{\pm}[0]\approx\pm2.39936,\quad w_2^{\pm}[0]\approx\pm4.33845)'),
      prose('A positive-branch first derivative below zero indicates HDE. These numerical landmarks depend on the model, parameter link and null; they are not universal coefficient cutoffs.'),NULL,psi_reference('20–23')),
    bslib::nav_panel('COPS / COPSD',value='cops',
      shiny::h2('The Centre of the Parameter Space and COPS Distance'),
      cops_map_ui(),
      shiny::h3('Locating the centre from information'),
      prose('For a single predictor, observed information j measures the curvature of the log likelihood for the observed data. Expected information i averages that curvature under the model. Each centre is the predictor value where the corresponding information reaches its unique maximum.'),
      math_block(r'(\eta_{\mathrm{O\text{-}COPS}}=\arg\max_\eta j(\eta),\qquad\eta_{\mathrm{E\text{-}COPS}}=\arg\max_\eta i(\eta))'),
      prose('A finite, unique centre requires suitable information geometry. Observed and expected information can define different centres. Under an intercept-only logit model the expected information is maximized at η = 0, corresponding to p = 0.5.'),
      shiny::sliderInput('psi_info_eta','Inspect log-odds η',-8,8,0,step=.1),shiny::plotOutput('psi_information_plot',height='340px'),
      math_block(r'(I(\eta)=np(1-p),\qquad p=\operatorname{logit}^{-1}(\eta))'),
      shiny::h3('Coefficient-wise diagnostics for the two-group fit'),
      prose('The table uses the R and R₀ selected in the Hauck–Donner tab. COPS is a coefficient-wise centre, COPSD is the package’s scaled diagnostic, and WSDM measures signed-Wald derivative behaviour. Read them as different quantities; a centre need not equal the hypothesized null.'),
      shiny::tags$button(type='button',class='btn btn-outline-primary',`data-study-tab`='hde','Change the two-group data →'),shiny::div(class='table-wrap',shiny::tableOutput('psi_diagnostics_table')),shiny::uiOutput('psi_diagnostic_messages'),
      prose('The workshop and package documentation use COPSD around 5 as a practical warning in logistic regression. This is diagnostic guidance, not a hypothesis-test critical value. A finite centre is not available for every VGLM family.'),
      psi_reference('11, 26–33')),
    bslib::nav_panel('WSDM',value='wsdm',
      shiny::h2('The Wald Statistic Derivative Measure'),
      prose('WSDM maps successive derivative-root landmarks to an ordered, sample-size-independent scale. The first turning point maps to 1; successive outer roots map to 2, 3 and so on. For the symmetric intercept-only logit example, the curve below evaluates the piecewise derivative-ratio construction analytically.'),
      math_block(r'(\Sigma(\eta;0)=d+\frac{\widetilde W^{(d)}(|\eta|;0)}{\widetilde W^{(d)}(|\eta|;0)+\lambda_d\widetilde W^{(d+1)}(|\eta|;0)},\quad w_d^+\le |\eta|<w_{d+1}^+)'),
      math_block(r'(\lambda_0=w_1^+,\qquad\lambda_d=-\frac{\widetilde W^{(d-1)}(w_d^+;0)}{\lambda_{d-1}\widetilde W^{(d+1)}(w_d^+;0)})'),
      shiny::sliderInput('psi_wsdm_eta','Inspect log-odds η',-8,8,2.5,step=.1),shiny::plotOutput('psi_wsdm_plot',height='390px'),shiny::uiOutput('psi_wsdm_note'),
      shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('WSDM range'),shiny::tags$th('Workshop severity label'))),shiny::tags$tbody(lapply(list(c('0–0.5','None'),c('0.5–0.7','Faint'),c('0.7–1.0','Weak'),c('1.0–1.3','Moderate'),c('1.3–2.0','Strong'),c('2.0 and above','Extreme')),function(z)shiny::tags$tr(shiny::tags$td(z[1]),shiny::tags$td(z[2])))))),
      prose('The intermediate severity bands are practical guidelines described as subjective in the workshop, with qualifications for different links. The derivative-root landmarks have a mathematical definition. This analytic curve is specific to the intercept-only logit model; the fitted-model table uses VGAM::wsdm() for the selected two-group model.'),
      NULL,NULL,psi_reference('34–38')),
    bslib::nav_panel('Examples',value='examples',
      shiny::h2('Separation and Diagnostic Trajectories'),
      prose('Follow the workshop examples across successive fitting iterations. A small or apparently stable Wald statistic can accompany growing coefficients and standard errors. Compare it with COPSD and WSDM rather than treating convergence or a single p-value as sufficient.'),
      shiny::div(class='lab-controls',shiny::selectInput('psi_example','Example',choices=c('Completely separable binary data'='separation','Iris · multinomial logit'='iris')),shiny::selectInput('psi_iterations','Iteration limits',choices=c(12,18,22),selected=12)),
      shiny::selectInput('psi_coefficient','Coefficient',choices=c('(Intercept)','x'),selected='x'),
      shiny::selectInput('psi_sequence_measure','Trajectory',choices=c('Estimate and standard error'='estimate','Signed Wald statistic'='Wald','COPS distance (log scale)'='COPSD','WSDM'='WSDM')),
      shiny::uiOutput('psi_sequence_context'),shiny::plotOutput('psi_sequence_plot',height='380px'),shiny::div(class='table-wrap',shiny::tableOutput('psi_sequence_table')),shiny::uiOutput('psi_sequence_messages'),
      psi_reference('39–58'),
      tags$button(type='button',class='btn btn-primary',`data-study-tab`='practice','Open R code and exercises →')),
    bslib::nav_panel('R & Exercises',value='practice',
      shiny::h2('Parameter-Space Inference in R'),
      shiny::p('Reproduce the two-group analysis, inspect its diagnostics, then compare it with the separation sequence.'),
      r_example_block(x$code),
      shiny::div(class='download-row',shiny::downloadButton('download_code','Chapter R script'),shiny::a(class='btn btn-outline-primary',href='examples/parameter-space-inference.R',download='parameter-space-inference.R','Visual experiments · R script')),
      practice,shiny::tags$details(shiny::tags$summary('Additional inference challenges · ungraded'),shiny::tags$ol(lapply(c('Compare R = 80, 91, 95 and 99 with R₀ = 25. Explain the Wald/LR difference using the derivative.','Compare inference for κ and log κ at the same null size. Which statistics change under reparameterization?','Change sample size in the link experiment. Explain why the Wald height changes while the logistic derivative-root and WSDM landmarks stay fixed.','Compare the Iris coefficient trajectories. Identify where Wald, COPSD and WSDM give different impressions and examine the fitting messages.'),shiny::tags$li))))
  )
}

psi_server<-function(input,output,session,current) {
  active<-shiny::reactive({shiny::req(current()$id=='boundary');TRUE})
  curve<-shiny::reactive({active();shiny::req(input$psi_link,input$psi_n);psi_link_curve(input$psi_link,input$psi_n)})
  hd<-shiny::reactive({active();shiny::req(input$psi_R0);psi_hd_curve(R0=as.integer(input$psi_R0))})
  diag<-shiny::reactive({active();shiny::req(input$psi_R,input$psi_R0);psi_diagnostics(input$psi_R,as.integer(input$psi_R0))})
  style<-function(){par(mar=c(4.5,4.8,1.5,1),bty='l',cex=1.1,col.axis='#303b48',col.lab='#303b48')}
  output$psi_tests_plot<-shiny::renderPlot({
    d<-curve();style();shiny::req(input$psi_stat_scale)
    if(input$psi_stat_scale=='signed') {
      vals<-cbind(d$Wald,d$Signed_LR,sign(d$eta)*sqrt(d$Score));ylab<-'Signed square-root test statistic'
    } else {vals<-cbind(d$Wald_squared,d$LR,d$Score);ylab<-'Squared test statistic'}
    # Limit only the view so the Wald turning region stays visible.
    limit<-if(input$psi_stat_scale=='signed')c(-1,1)*sqrt(input$psi_n)*3 else c(0,input$psi_n*4)
    matplot(d$eta,vals,type='l',lwd=2.5,lty=c(1,2,3),col=c('#17634b','#8460ac','#b06c19'),xlab='Linked parameter η',ylab=ylab,ylim=limit)
    abline(v=0,h=0,col='#c8d0d8',lty=3);legend('topleft',c('Wald','Likelihood ratio','Score'),col=c('#17634b','#8460ac','#b06c19'),lty=c(1,2,3),lwd=2,bty='n',cex=.85)
  },bg='white',res=110)
  output$psi_tests_note<-shiny::renderUI({d<-curve();shiny::div(class='callout',sprintf('Null predictor η₀ = 0; corresponding null %s = %.4f. n = %d. The plot window is restricted to keep the turning region readable; LR/score curves can extend beyond it.',if(input$psi_link=='poisson')'rate λ₀' else 'probability p₀',d$null_parameter[1],input$psi_n))})
  output$psi_nb_plot<-shiny::renderPlot({active();shiny::req(input$psi_null_size);r<-psi_nb_profile(input$psi_null_size);par(mfrow=c(2,1),mar=c(3.5,4.5,1,1),cex=.9,bty='l');plot(r$k,r$loglik,type='l',lwd=2.5,col='#386b91',xlab='Size κ',ylab='Log likelihood');abline(v=c(r$khat,r$null),lty=c(2,3),col=c('#17634b','#b06c19'));plot(log(r$k),r$loglik,type='l',lwd=2.5,col='#386b91',xlab='Log size',ylab='Log likelihood');abline(v=log(c(r$khat,r$null)),lty=c(2,3),col=c('#17634b','#b06c19'))},bg='white',res=110)
  output$psi_nb_table<-shiny::renderTable({active();shiny::req(input$psi_null_size);psi_nb_profile(input$psi_null_size)$table},digits=4,rownames=FALSE)
  output$psi_hd_data<-shiny::renderTable({active();shiny::req(input$psi_R,input$psi_R0);data.frame(Group=c('x = 0','x = 1'),Failures=c(100-as.integer(input$psi_R0),100-input$psi_R),Successes=c(as.integer(input$psi_R0),input$psi_R))},rownames=FALSE)
  output$psi_hd_plot<-shiny::renderPlot({
    d<-hd();shiny::req(input$psi_R,input$psi_hd_view);r<-d[d$R==input$psi_R,];style()
    if(input$psi_hd_view=='statistics') {
      matplot(d$p1,cbind(d$Wald,d$LR,d$Score),type='l',lty=c(1,2,3),lwd=2.5,col=c('#17634b','#8460ac','#b06c19'),xlab='Second-group success proportion R/N',ylab='Squared test statistic');abline(v=as.integer(input$psi_R0)/100,col='#8995a3',lty=3);points(r$p1,r$Wald,pch=19,col='#17634b',cex=1.3);legend('topleft',c('Wald','LR','Score'),lty=c(1,2,3),col=c('#17634b','#8460ac','#b06c19'),bty='n',cex=.85)
    } else if(input$psi_hd_view=='pvalues') {
      matplot(d$beta,cbind(d$Wald_p,d$LR_p,d$Score_p),type='l',log='y',lty=c(1,2,3),lwd=2.5,col=c('#17634b','#8460ac','#b06c19'),xlab='Estimated group log odds ratio',ylab='p-value (log scale)');abline(v=r$beta,col='#8995a3',lty=3);legend('bottomleft',c('Wald','LR','Score'),lty=c(1,2,3),col=c('#17634b','#8460ac','#b06c19'),bty='n',cex=.85)
    } else {
      matplot(d$beta,cbind(d$z,d$derivative),type='l',lty=c(1,2),lwd=2.5,col=c('#17634b','#b06c19'),xlab='Estimated group log odds ratio',ylab='Signed Wald / its derivative');abline(h=0,v=r$beta,col='#8995a3',lty=3);legend('topleft',c('Signed Wald','First derivative'),lty=c(1,2),col=c('#17634b','#b06c19'),bty='n',cex=.85)
    }
  },bg='white',res=110)
  output$psi_hd_note<-shiny::renderUI({d<-hd();shiny::req(input$psi_R);r<-d[d$R==input$psi_R,];shiny::div(class='callout',sprintf('R = %d: estimated log odds ratio %.3f, SE %.3f, signed Wald %.3f; derivative %.4f. %s',r$R,r$beta,r$se,r$z,r$derivative,if(r$beta>0&&r$derivative<0)'The selected point is past the positive-branch Wald turning point.' else 'The selected point is not past the positive-branch turning point.'))})
  output$psi_hd_table<-shiny::renderTable({d<-hd();shiny::req(input$psi_R);r<-d[d$R==input$psi_R,];data.frame(Test=c('Wald','Likelihood ratio','Score'),Statistic=c(r$Wald,r$LR,r$Score),P_value=c(r$Wald_p,r$LR_p,r$Score_p))},digits=6,rownames=FALSE)
  output$psi_derivatives_plot<-shiny::renderPlot({active();shiny::req(input$psi_derivative,input$psi_eta);style();order<-as.integer(input$psi_derivative);eta<-seq(-10,10,length.out=500);plot(eta,psi_derivatives(eta,order=order),type='l',lwd=2.5,col='#17634b',xlab='Log-odds η',ylab=paste('Derivative order',order));abline(h=0,col='#a7b0ba');if(order>0){roots<-psi_derivative_roots(order);abline(v=c(-roots,roots),lty=3,col='#8460ac')};abline(v=input$psi_eta,col='#b06c19',lty=2);points(input$psi_eta,psi_derivatives(input$psi_eta,order=order),pch=19,col='#b06c19')},bg='white',res=110)
  output$psi_roots_table<-shiny::renderTable({active();data.frame(Derivative=1:5,Outermost_positive_root=vapply(1:5,function(k)max(psi_derivative_roots(k)),numeric(1)))},digits=5,rownames=FALSE)
  output$psi_geometry_plot<-shiny::renderPlot({active();style();eta<-seq(-6,6,length.out=400);p<-plogis(eta);plot(eta,100*p*(1-p),type='l',lwd=3,col='#17634b',xlab='Log-odds',ylab='Expected information');abline(v=c(-2.399357,2.399357),col='#b06c19',lty=2);points(0,25,pch=19);legend('topright',c('Expected information','Wald turning points'),col=c('#17634b','#b06c19'),lty=c(1,2),bty='n')},res=110)
  output$psi_information_plot<-shiny::renderPlot({active();style();eta<-seq(-8,8,length.out=400);plot(eta,100*plogis(eta)*(1-plogis(eta)),type='l',lwd=3,col='#386b91',xlab='Log-odds η',ylab='Expected information (n = 100)');abline(v=0,col='#17634b',lty=2);points(0,25,pch=19,col='#17634b');if(!is.null(input$psi_info_eta)){q<-input$psi_info_eta;points(q,100*plogis(q)*(1-plogis(q)),pch=19,col='#b06c19',cex=1.4)};legend('topright','COPS: η = 0',bty='n',col='#17634b',pch=19)},bg='white',res=110)
  output$psi_diagnostics_table<-shiny::renderTable({diag()$table},digits=4,rownames=FALSE)
  output$psi_diagnostic_messages<-shiny::renderUI({r<-diag();if(length(r$messages))shiny::tags$details(shiny::tags$summary('Diagnostic messages'),shiny::tags$ul(lapply(r$messages,shiny::tags$li)))})
  output$psi_wsdm_plot<-shiny::renderPlot({active();style();d<-psi_wsdm_curve();plot(d$eta,d$wsdm,type='n',xlab='Log-odds η',ylab='WSDM · symmetric logit example',ylim=c(0,4));breaks<-c(0,.5,.7,1,1.3,2,4);cols<-c('#f2f6f2','#e8efdb','#fbefd0','#f6dec3','#f2c6bd','#e5b5bf');for(i in 1:6)rect(-9,breaks[i],9,breaks[i+1],col=cols[i],border=NA);lines(d$eta,d$wsdm,col='#17634b',lwd=3);abline(v=c(-2.399357,0,2.399357),lty=c(2,3,2),col='#697787');if(!is.null(input$psi_wsdm_eta)){points(input$psi_wsdm_eta,psi_logit_wsdm(input$psi_wsdm_eta),pch=19,col='#b06c19',cex=1.4)}},bg='white',res=110)
  output$psi_wsdm_note<-shiny::renderUI({active();eta<-if(is.null(input$psi_wsdm_eta))2.5 else input$psi_wsdm_eta;shiny::div(class='callout',sprintf('At η = %.2f, WSDM = %.4f and p = %.4f. Colored bands show workshop severity guidelines; the WSDM curve is independent of sample size.',eta,psi_logit_wsdm(eta),plogis(eta)))})
  sequence<-shiny::reactive({active();shiny::req(input$psi_example,input$psi_iterations);psi_separation_sequence(input$psi_example,as.integer(input$psi_iterations))})
  shiny::observeEvent(sequence(),{r<-sequence();choices<-unique(r$trace$coefficient);shiny::updateSelectInput(session,'psi_coefficient',choices=choices,selected=if(r$type=='separation')'x' else 'Petal.Width:1')})
  trace<-shiny::reactive({r<-sequence();shiny::req(input$psi_coefficient);r$trace[r$trace$coefficient==input$psi_coefficient,]})
  output$psi_sequence_context<-shiny::renderUI({r<-sequence();shiny::div(class='callout',if(r$type=='separation')'Constructed complete-separation data: 50 binary observations. The sequence uses glm() at successive iteration limits. A finite maximum-likelihood coefficient vector does not exist for this separated design.' else 'Iris: 150 flowers and four predictors, fitted with vglm() multinomial logit. Versicolor is the reference category. Suffix :1 denotes setosa versus versicolor; :2 denotes virginica versus versicolor.')})
  output$psi_sequence_plot<-shiny::renderPlot({r<-trace();shiny::req(nrow(r)>0,input$psi_sequence_measure);style();m<-input$psi_sequence_measure
    if(m=='estimate'){matplot(r$iteration,cbind(r$estimate,r$SE),type='b',pch=c(16,1),lty=c(1,2),lwd=2,col=c('#17634b','#b06c19'),xlab='Maximum IRLS iterations',ylab='Estimate / standard error');legend('topleft',c('Estimate','Standard error'),lty=c(1,2),col=c('#17634b','#b06c19'),bty='n',cex=.85)}
    else {v<-r[[m]];ok<-is.finite(v)&if(m=='COPSD')v>0 else TRUE;shiny::validate(shiny::need(any(ok),'No finite diagnostic values for this selection. Inspect the table and fitting messages.'));plot(r$iteration[ok],v[ok],type='b',pch=16,lwd=2,col='#17634b',log=if(m=='COPSD')'y' else '',xlab='Maximum IRLS iterations',ylab=m);if(m=='COPSD')abline(h=5,lty=2,col='#b06c19');if(m=='WSDM')abline(h=1,lty=2,col='#b06c19')}
  },bg='white',res=110)
  output$psi_sequence_table<-shiny::renderTable({trace()},digits=4,rownames=FALSE)
  output$psi_sequence_messages<-shiny::renderUI({r<-sequence();if(length(r$messages))shiny::tags$details(class='fit-messages',shiny::tags$summary('Fitting and diagnostic messages'),prose('Iteration limits deliberately include incomplete fits. Nonfinite diagnostics are retained in the table and omitted from plotted finite trajectories.'),shiny::tags$ul(lapply(r$messages,shiny::tags$li)))})
}

core_explore_ui<-function(id) {
  shiny::div(class='lab-card',
    if(id=='glm')rich(shiny::h2('GLM Response Mean'),shiny::div(class='lab-controls',shiny::selectInput('core_glm_family','Distribution and link',c('Poisson · log'='poisson','Bernoulli · logit'='binomial')),shiny::sliderInput('core_b0','Intercept',-2,2,.3,step=.1),shiny::sliderInput('core_b1','Slope',-2,2,.6,step=.1))),
    if(id=='constraints')rich(shiny::h2('Constraint Matrices and Linear Predictors'),shiny::div(class='lab-controls',shiny::selectInput('core_constraint','Slope structure',slope_choices),shiny::sliderInput('core_gamma1','First free coefficient',-2,2,1,step=.1),shiny::conditionalPanel("input.core_constraint == 'free'",shiny::sliderInput('core_gamma2','Second free coefficient',-2,2,-.5,step=.1)))),
    if(id=='design')rich(shiny::h2('The Expanded Design Matrix'),shiny::selectInput('core_design','Model structure',slope_choices),prose('Three observations have x = 0, 1, 2. Rows stack the two predictors within each observation. Sharing a slope removes a free column.')),
    if(id=='inference')rich(shiny::h2('Pearson Residuals and Dispersion'),shiny::selectInput('core_residual_model','Poisson model for warpbreaks',c('Wool only'='small','Wool and tension'='full')),selectInput('residual_kind','Diagnostic',c('Pearson'='pearson','Response'='response','Working'='working','Deviance'='deviance','Leverage'='hat','Cook’s distance'='cook')),
      prose('Response residuals are count errors. Pearson divides by the fitted SD, working uses the link scale and deviance measures signed lack of fit. Leverage describes the predictor pattern. Cook’s distance checks how strongly a row influences the fit.')),
    if(id=='reducedrank')rich(shiny::h2('Reduced-Rank Coefficient Structure'),shiny::selectInput('core_rank','Latent rank',c(1,2)),prose('This matrix calculation illustrates B = CAᵀ. It is a coefficient factorization, not a fitted ordination analysis.')),
    if(id=='software')rich(shiny::h2('Linked Predictors and Distribution Parameters'),shiny::selectInput('core_parameter_scale','Inspect NB quantities',c('Distribution parameters'='parameters','Link predictors'='link')),prose('The intercept-only NB fit uses the machinists frequency data. Compare its two linked predictors with the parameter values obtained through inverse links.')),
    if(id=='families')rich(shiny::h2('Count Distributions with Equal Means'),shiny::div(class='lab-controls',shiny::sliderInput('core_family_mean','Overall mean μ',.5,8,3,step=.5),shiny::sliderInput('core_family_size','NB size κ',.3,10,2,step=.1),shiny::sliderInput('core_family_pi','ZIP structural probability π',0,.7,.3,step=.05)),prose('The ZIP rate is adjusted to λ = μ/(1 − π), so all three distributions have the same response mean.')),
    if(id=='constraints')uiOutput('constraint_math'),
    if(id %in% c('glm','constraints','design','inference','reducedrank','software','families'))rich(shiny::plotOutput('core_plot',height='370px'),shiny::uiOutput('core_note'),shiny::div(class='table-wrap',shiny::tableOutput('core_table')),if(id=='inference')uiOutput('contrast_demo'))
    else rich(shiny::h2('Work through the R example'),prose('Use the chapter’s R example to reproduce its mathematical calculation, inspect the output and answer the exercises.'),shiny::tags$button(type='button',class='btn btn-primary',`data-study-tab`='examples','Open R example →'))
  )
}
core_explore_server<-function(input,output,session,current) {
  id<-shiny::reactive(current()$id)
  data<-shiny::reactive({
    k<-id()
    if(k=='glm'){shiny::req(input$core_glm_family,input$core_b0,input$core_b1);x<-seq(-2,2,length.out=121);eta<-input$core_b0+input$core_b1*x;list(x=x,eta=eta,mu=if(input$core_glm_family=='poisson')exp(eta) else plogis(eta))}
    else if(k=='constraints'){shiny::req(input$core_constraint,input$core_gamma1,input$core_gamma2);x<-seq(-1,1,length.out=120);H<-slope_matrix(input$core_constraint);b<-drop(H%*%c(input$core_gamma1,if(ncol(H)==2)input$core_gamma2));list(x=x,b=b,eta=outer(x,b))}
    else if(k=='design'){shiny::req(input$core_design);D<-do.call(rbind,lapply(0:2,function(x)cbind(diag(2),x*slope_matrix(input$core_design))));list(D=D)}
    else if(k=='inference'){shiny::req(input$core_residual_model);d<-datasets::warpbreaks;fit<-glm(if(input$core_residual_model=='small')breaks~wool else breaks~wool+tension,poisson(),data=d);kind<-if(is.null(input$residual_kind))'pearson' else input$residual_kind
      res<-switch(kind,hat=hatvalues(fit),cook=cooks.distance(fit),residuals(fit,type=kind))
      list(fit=fit,res=res,kind=kind,disp=sum(residuals(fit,type='pearson')^2)/df.residual(fit))}
    else if(k=='reducedrank'){shiny::req(input$core_rank);rank<-as.integer(input$core_rank);C<-matrix(c(1,-.5,.5,1),2);A<-matrix(c(.8,-1.2,.2,.9),2);B<-C[,seq_len(rank),drop=FALSE]%*%t(A[,seq_len(rank),drop=FALSE]);list(D=B,singular=svd(B)$d)}
    else if(k=='software')fit_count_case('machinists')
    else if(k=='families'){shiny::req(input$core_family_mean,input$core_family_size,input$core_family_pi);mu<-input$core_family_mean;size<-input$core_family_size;pi<-input$core_family_pi;lambda<-mu/(1-pi);y<-0:min(80,max(12,ceiling(qnbinom(.995,mu=mu,size=size)),ceiling(qpois(.995,lambda))));p<-cbind(Poisson=dpois(y,mu),NB=dnbinom(y,mu=mu,size=size),ZIP=VGAM::dzipois(y,lambda=lambda,pstr0=pi));list(y=y,p=p,table=data.frame(Model=c('Poisson','NB','ZIP'),Mean=mu,Variance=c(mu,mu+mu^2/size,mu*(1+pi*lambda)),P_zero=p[1,],Remaining_tail=1-colSums(p)))}
  })
  output$contrast_demo <- renderUI({req(id()=='inference');contrast_demo(data()$fit)})
  output$core_plot<-shiny::renderPlot({r<-data();shiny::req(!is.null(r));k<-id();par(mar=c(4.5,4.5,1.2,1),bty='l',cex=1.1,col.axis='#303b48',col.lab='#303b48')
    if(k=='glm')plot(r$x,r$mu,type='l',lwd=3,col='#17634b',xlab='Predictor x',ylab='Conditional response mean')
    else if(k=='constraints'){matplot(r$x,r$eta,type='l',lwd=3,lty=c(1,2),col=c('#17634b','#8460ac'),xlab='Covariate x',ylab='Linear predictor η');legend('topleft',c('Predictor 1','Predictor 2'),lty=c(1,2),col=c('#17634b','#8460ac'),bty='n')}
    else if(k %in% c('design','reducedrank')){D<-r$D;plot(NA,xlim=c(.5,ncol(D)+.5),ylim=c(.5,nrow(D)+.5),axes=FALSE,xlab='Coefficient column',ylab='Row');m<-max(abs(D));for(i in seq_len(nrow(D)))for(j in seq_len(ncol(D))){y<-nrow(D)-i+1;rect(j-.45,y-.45,j+.45,y+.45,col=if(D[i,j]==0)'#edf1f5' else if(D[i,j]>0)'#b9d8c9' else '#dfc0bd',border='white');text(j,y,format(round(D[i,j],2)),cex=1)};axis(1,at=1:ncol(D));axis(2,at=1:nrow(D),labels=rev(1:nrow(D)),las=1)}
    else if(k=='inference'){plot(fitted(r$fit),r$res,pch=19,col='#17634b',xlab='Fitted mean',ylab=r$kind);abline(h=0,lty=2,col='#8995a3')}
    else if(k=='software'){shiny::req(input$core_parameter_scale);eta<-as.numeric(predict(r$fits$NB,type='link')[1,]);vals<-if(input$core_parameter_scale=='link')eta else exp(eta);barplot(vals,names.arg=if(input$core_parameter_scale=='link')c('log μ','log κ') else c('μ','κ'),col=c('#17634b','#8460ac'),ylab=if(input$core_parameter_scale=='link')'Link scale' else 'Parameter scale')}
    else if(k=='families'){matplot(r$y,r$p,type='l',lwd=2.5,lty=1:3,col=c('#607084','#17634b','#b06c19'),xlab='Count y',ylab='Probability');legend('topright',colnames(r$p),col=c('#607084','#17634b','#b06c19'),lty=1:3,bty='n')}
  },bg='white',res=110)
  output$core_note<-shiny::renderUI({r<-data();shiny::req(!is.null(r));k<-id();shiny::div(class='callout',switch(k,glm=sprintf('From x = 0 to x = 1, the %s changes from %.3f to %.3f. The %s is multiplied by %.3f.',
    if(input$core_glm_family=='poisson')'mean' else 'probability',r$mu[61],r$mu[91],
    if(input$core_glm_family=='poisson')'mean' else 'odds value',exp(input$core_b1)),constraints=sprintf('The two slope contributions are %.2f and %.2f. Their relationship is imposed by the chosen H matrix.',r$b[1],r$b[2]),design=sprintf('The expanded design has %d rows, %d free columns and rank %d.',nrow(r$D),ncol(r$D),qr(r$D)$rank),inference=sprintf('Pearson dispersion estimate: %.3f. The table identifies the five largest absolute values of the selected diagnostic.',r$disp),reducedrank=sprintf('Coefficient-matrix rank: %d. Singular values: %s.',qr(r$D)$rank,paste(round(r$singular,4),collapse=', ')),software='Both NB parameters are positive after exponentiation. Their log-scale predictors can be negative.',families='Equal means do not imply equal zero probabilities, variances or tails. The table reports any probability beyond the displayed counts.'))})
  output$core_table<-shiny::renderTable({r<-data();shiny::req(!is.null(r));switch(id(),glm=data.frame(x=r$x,eta=r$eta,mean=r$mu)[seq(1,121,15),],constraints=data.frame(Predictor=1:2,Slope=r$b),design=as.data.frame(r$D),inference=data.frame(Row=head(order(abs(r$res),decreasing=TRUE),5),Diagnostic=r$res[head(order(abs(r$res),decreasing=TRUE),5)]),reducedrank=as.data.frame(r$D),software={eta<-as.numeric(predict(r$fits$NB,type='link')[1,]);data.frame(Parameter=c('Mean μ','Size κ'),Linked_predictor=eta,Inverse_link=exp(eta))},families=r$table)},digits=4,rownames=FALSE)
}

for(i in seq_along(chapters))if(i>1L && is.null(chapters[[i]]$application))chapters[[i]]$prerequisites<-paste(vapply(chapters[max(1,i-2):(i-1)],`[[`,character(1),'title'),collapse=' → ')

# Section terminology follows the statistical topics used in the workshop.
section_terms<-c('Why the variance deserves a model'='Variance Factorization','Connect to familiar models'='Poisson, Quasi-Poisson and Negative Binomial Models','Read the hospital example'='Hospital Length-of-Stay Analysis','From a variance relationship to a fitted model'='VFL Model Specification','Begin with a concrete comparison'='Negative Binomial Mean and Variance','Why NB appears: a Poisson–Gamma mixture'='The Poisson–Gamma Mixture','From size to relative dispersion'='Relative Dispersion Parameterization','Hold the right quantity constant'='Constant Size and Constant Relative Dispersion','What NB does not solve'='Model Scope','Try both views below'='Mean–Variance Relationships','Four changes to a parent distribution'='Alteration, Inflation, Truncation and Deflation','Heaping is a measurement story'='Heaped Data','The GT-expansion workshop example'='The GT–Expansion Method','A simpler experiment'='Zero-Truncated and Zero-Inflated Poisson Models','Parametric versus nonparametric special values'='Parametric and Nonparametric Components','Keep the probability budget valid'='Probability Constraints','The full combo PMF, built from the slide notation'='The GAITD Combo PMF','A mixture cannot do everything'='Zero-Altered and Zero-Inflated Models','A shared reference point'='Zero-Congruent Parameterization','What the test means'='Inference for No-Flation','Read the generated probabilities'='Generally-Flated Poisson Probabilities')
for(i in seq_along(chapters)) {
  nm<-names(chapters[[i]]$sections);known<-nm %in% names(section_terms);nm[known]<-unname(section_terms[nm[known]]);names(chapters[[i]]$sections)<-nm
}
