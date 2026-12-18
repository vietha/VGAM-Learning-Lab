# Independent numbering keeps saved course positions stable.
math_lesson <- function(title, opening, formula, reasoning, example, control, limits, script, observation, question, answer) {
  list(title=title,opening=opening,formula=formula,reasoning=reasoning,example=example,
       control=control,limits=limits,script=script,observation=observation,question=question,answer=answer)
}
math_library <- list(
  math_lesson('Probability and Random Variables',
    'A sample space lists possible outcomes. An event collects some outcomes. A random variable assigns each outcome a number. For two inspections, the ordered outcomes are pass–pass, pass–fail, fail–pass and fail–fail. Counting failures turns four outcomes into three possible counts.',
    r"(\begin{aligned}P(A\mid B)&=\frac{P(A\cap B)}{P(B)},\quad P(B)>0\\P(A\cap B)&=P(A\mid B)P(B)\end{aligned})",
    'Conditioning restricts the denominator to observations in B. If knowing B leaves the probability of A unchanged, the events are independent and the joint probability is the product of their probabilities. Mutually exclusive events with positive probabilities cannot be independent because observing one rules out the other.',
    'If each inspection fails independently with probability 0.2, the two possible orders for one failure each have probability 0.16. Their sum is 0.32. Among pairs with at least one failure, the proportion with two failures is 0.04 divided by 0.36, about 11%.',
    'Failure probability',c(.05,.95,.2,.05),
    r"(k <- 0:2
p <- dbinom(k, 2, a)
barplot(p, names.arg=k, ylim=c(0,1), xlab="Failures", ylab="Probability", col="#17634b")
# Index 1 represents zero failures. Condition on one or two failures.
p[3] / sum(p[2:3]))",
    'At either end of the slider the middle bar shrinks. Exactly one failure is most likely at a failure probability of one half. The calculation returns the conditional probability of two failures.',
    'If both inspections always fail together, can we multiply their marginal failure probabilities?',
    'With identical outcomes the joint probability equals the single failure probability. At 0.2 this is five times the independent value of 0.04.'),
  math_lesson('Probability Distributions',
    'A distribution assigns probability to possible outcomes. A probability mass function gives the probability at each discrete value. For continuous data a probability density gives probability per unit of measurement. The area over an interval gives its probability. A single exact value has probability zero under a continuous density.',
    r"(\begin{aligned}F(y)&=P(Y\le y)\\P(a<Y\le b)&=F(b)-F(a)\\Q(p)&=\inf\{y:F(y)\ge p\}\end{aligned})",
    'The cumulative distribution function adds up mass or integrates density up to a threshold. Subtracting two cumulative probabilities removes the shared lower tail. A quantile reverses the question by finding the first threshold that reaches the required probability.',
    'For a Poisson count with rate 2 the probability of zero is exp(−2) ≈ 0.135. Adding the probability of one gives 3 exp(−2) ≈ 0.406. The median is 2 because the cumulative probability first exceeds one half at 2.',
    'Poisson rate',c(.5,8,2,.5),
    r"(k <- 0:20
plot(k, ppois(k,a), type="s", xlab="Count", ylab="Cumulative probability", ylim=c(0,1))
# qpois finds the first count where cumulative probability reaches 0.5.
abline(h=.5, v=qpois(.5,a), col="#17634b", lty=2)
qpois(.5,a))",
    'The median moves in integer jumps as the rate changes continuously. In R the prefixes d, p, q and r select mass or density, cumulative probability, quantiles and random sampling.',
    'How would you compute the chance of more than three events?',
    'Use ppois(3, a, lower.tail = FALSE). The complement of at most three begins at four.'),
  math_lesson('Expectation and Variance',
    'Expectation is a probability-weighted average. Variance averages squared distances from that center. The square root of variance returns to the measurement units. For continuous responses replace the weighted sum by an integral against the density.',
    r"(\begin{aligned}\mu&=\sum_y yP(Y=y)\\E[(Y-\mu)^2]&=E[Y^2]-2\mu E[Y]+\mu^2\\&=E[Y^2]-\mu^2\end{aligned})",
    'For a binary outcome, squaring leaves the value unchanged. The first and second moments therefore both equal the success probability p. Variance is p minus p squared. In regression we repeat this reasoning at fixed covariates, so p can differ across people.',
    'Suppose equally common groups have Poisson means 2 and 6. Their average conditional variance is 4. Their means vary around 4 with variance 4. Total variance is 8. Pooling can create a variance larger than the mean even with perfect conditional Poisson models.',
    'Second group mean',c(2,12,6,.5),
    r"(m <- c(2,a)
# For each Poisson group the conditional variance equals its mean.
within_group <- mean(m)
between <- mean((m-mean(m))^2)
barplot(c(within_group,between,within_group+between), names.arg=c("Within","Between","Total"), col="#17634b",ylab="Variance")
within_group + between)",
    'The total is the sum of average within-group variance and variance of group means. Moving the groups apart increases the second term quadratically.',
    'Why does var(m) give twice the between-group value here?',
    'R uses a sample denominator of n − 1. Here the two means are the entire equally weighted population of group means, so the denominator is two.'),
  math_lesson('Covariance and Correlation',
    'Covariance measures whether two variables depart from their means in the same direction. Center each variable, multiply the paired deviations and average. Correlation divides by the two standard deviations so that changing units by a positive factor leaves it unchanged.',
    r"(\begin{aligned}\sigma_{XY}&=E[(X-\mu_X)(Y-\mu_Y)]\\\rho&=\frac{\sigma_{XY}}{\sigma_X\sigma_Y}\\\operatorname{Var}(X+Y)&=\sigma_X^2+2\sigma_{XY}+\sigma_Y^2\end{aligned})",
    'The last identity follows by squaring the sum of centered measurements. The cross-product appears twice. A covariance matrix stores variances on its diagonal and the shared covariance in the two off-diagonal positions. Correlation requires nonzero standard deviations.',
    'With standard deviations 2 and 3 and correlation 0.5 the covariance is 3. The sum has variance 4 + 6 + 9 = 19. The difference has variance 4 − 6 + 9 = 7.',
    'Population correlation',c(-.95,.95,.5,.05),
    r"(set.seed(41)
x <- rnorm(300)
# Combine a shared component with independent noise.
y <- a*x + sqrt(1-a^2)*rnorm(300)
plot(x,y,pch=16,col="#17634b77",xlim=c(-4,4),ylim=c(-4,4))
cor(x,y))",
    'The independent noise term keeps the population variance of y at one. Sample correlation fluctuates around the chosen target. A common group effect can create an association that disappears after conditioning on group.',
    'Can two variables have zero correlation and still be dependent?',
    'Yes. If X is standard normal and Y is its square, symmetry gives zero covariance while X determines Y exactly.'),
  math_lesson('Functions, Transformations and Links',
    'A linear predictor can take any real value. A probability must stay between zero and one. A link expresses the probability on the predictor scale. The inverse link converts a fitted predictor back to a probability.',
    r"(\begin{aligned}\eta&=\log\frac{p}{1-p}\\e^\eta(1-p)&=p\\p&=\frac{e^\eta}{1+e^\eta}\end{aligned})",
    'Exponentiation reverses the natural logarithm. Adding a coefficient on the log scale multiplies the original quantity by its exponential. For a logit the original quantity inside the logarithm is odds. For a log mean link it is the mean itself.',
    'Starting at probability 0.2 gives odds 0.25. Adding log(2) doubles the odds to 0.5 and gives probability 1/3. Starting at 0.5 instead gives probability 2/3.',
    'Change in log odds',c(-2,2,.7,.1),
    r"(p <- seq(.001,.999,length.out=300)
# Add the shift on the logit scale, then transform back to probability.
q <- plogis(qlogis(p)+a)
plot(p,q,type="l",lwd=2,col="#17634b",xlab="Initial probability",ylab="New probability")
abline(0,1,lty=2)
plogis(qlogis(.2)+a))",
    'The vertical distance from the diagonal is the probability change. A fixed shift on the logit scale has different effects at different starting probabilities.',
    'What is the inverse of a log link and which values can it return?',
    'Exponentiation maps any finite real predictor to a strictly positive value. This suits positive means and scales.'),
  math_lesson('Differential Calculus',
    'A derivative is the limiting slope of a secant line as its two points approach one another. For a response obtained by transforming a predictor, the chain rule multiplies the slope of the transformation by the slope of the predictor.',
    r"(\begin{aligned}\eta&=b_0+b_1x,\quad p=(1+e^{-\eta})^{-1}\\\frac{dp}{d\eta}&=\frac{e^{-\eta}}{(1+e^{-\eta})^2}=p(1-p)\\\frac{dp}{dx}&=b_1p(1-p)\end{aligned})",
    'A partial derivative varies one parameter while holding the others fixed. Stack first derivatives of a scalar function into its gradient. Differentiate each component again to obtain the Hessian matrix. Its diagonal measures curvature along each coordinate. Off-diagonal entries describe how one slope changes with another coordinate.',
    'With slope 2 and probability 0.5, the local rate is 0.5 per unit of x. Near probability 0.9 the rate falls to 0.18. For small changes multiply this local rate by the change in x.',
    'Point of tangency',c(-3,3,0,.1),
    r"(x <- seq(-4,4,length.out=301)
p <- plogis(a)
plot(x,plogis(x),type="l",ylab="Probability")
# abline takes the intercept first and the tangent slope second.
abline(p-a*p*(1-p),p*(1-p),col="#17634b",lwd=2)
points(a,p,pch=19)
p*(1-p))",
    'The tangent is a local approximation. Far from the contact point it can leave the probability range. This plot uses predictor slope one.',
    'How could you check the derivative numerically?',
    'For h = 0.0001 compare (plogis(a+h) − plogis(a−h))/(2h) with p(1−p).'),
  math_lesson('Matrix Algebra',
    'A vector is an ordered collection of numbers. A design matrix stores one row per observation and one column per coefficient. Multiplying a row by a coefficient vector pairs the entries, multiplies them and adds the products. A transpose exchanges rows and columns.',
    r"(\begin{pmatrix}1&0\\1&2\end{pmatrix}\begin{pmatrix}3\\4\end{pmatrix}=\begin{pmatrix}3\\11\end{pmatrix})",
    'Rank counts independent column directions. If one column duplicates another, only the sum of the two coefficients is identifiable. For a square matrix A, an eigenvector v is a nonzero direction that the matrix scales by its eigenvalue λ, so Av = λv. A zero eigenvalue reveals a direction the matrix sends to zero.',
    'Suppose every observed x equals 2. Then the intercept and slope pairs (3, 4) and (5, 3) both give 11 for every observation. Including x = 0 distinguishes them immediately. This is why the available covariate values matter for rank.',
    'Off-diagonal entry',c(-1,1,.5,.1),
    r"(A <- matrix(c(1,a,a,1),2)
# Inspect the eigenvalues to see when a direction collapses.
v <- eigen(A,symmetric=TRUE)$values
barplot(v,names.arg=c("Larger","Smaller"),ylim=c(0,2),ylab="Eigenvalue",col="#17634b")
qr(A)$rank)",
    'The two eigenvalues are 1 + a and 1 − a. At either endpoint one direction collapses. The rank falls from two to one.',
    'Why does a full set of group indicators conflict with an intercept?',
    'Each row belongs to one group. The indicators therefore add to the constant column. Remove one indicator or omit the intercept.'),
  math_lesson('Likelihood and Estimation',
    'A probability model fixes parameters and varies the data. Likelihood holds the observed data fixed and varies the parameters. For independent observations, joint probabilities multiply. Taking logarithms converts the product to a sum and preserves the maximizing parameter.',
    r"(\begin{aligned}\ell(p)&=s\log p+(n-s)\log(1-p)+C\\U(p)&=\frac{s}{p}-\frac{n-s}{1-p}\\U(p)=0&\Rightarrow s(1-p)=(n-s)p\Rightarrow\hat p=s/n\end{aligned})",
    'The score U is the derivative of log likelihood. At a smooth interior maximum the score is zero and the curve bends down. Observed information is the negative second derivative. Its expectation under the model is Fisher information, here n divided by p(1−p) for interior p.',
    'Seven successes in ten trials give an estimate of 0.7. Repeating the same proportions with 70 successes in 100 trials leaves the estimate unchanged and multiplies information by ten.',
    'Number of trials at 70% success',c(10,100,20,10),
    r"(p <- seq(.01,.99,.001)
# Hold the observed number of successes fixed while varying p.
ll <- dbinom(round(.7*a),a,p,log=TRUE)
plot(p,ll-max(ll),type="l",ylim=c(-10,0),ylab="Relative log likelihood",col="#17634b")
abline(v=.7,lty=2)
a/(.7*.3))",
    'A narrower peak means that the same displacement from the estimate costs more log likelihood. The peak height is set to zero for comparison.',
    'Where is the maximum if every trial succeeds?',
    'The likelihood increases to the endpoint p = 1. There is no finite maximizer on the logit scale. A zero-score calculation alone would miss it.'),
  math_lesson('Numerical Optimization',
    'When solving the score equation by hand is difficult, approximate the score near a current guess by a straight line. The point where that line crosses zero supplies the next guess. Repeat until both the change in estimates and the score are small.',
    r"(\begin{aligned}0&\approx U(b)+U^\prime(b)\Delta\\b_{\rm new}&=b+\frac{U(b)}{-\ell^{\prime\prime}(b)}\\(X^\mathsf TWX)\Delta&=X^\mathsf T(y-\mu)\end{aligned})",
    'Newton–Raphson uses observed curvature. Fisher scoring substitutes expected information. The last equation is the scoring step for a Poisson log link, with diagonal weights equal to fitted means. Weighted least squares on the working response η + (y − μ)/μ gives the same update. Each iteration recalculates the weights.',
    'For a single Poisson mean with observed average 4 and current mean 2, the log-scale step is (4 − 2)/2 = 1. The new mean is 2 exp(1) ≈ 5.44. Overshooting is possible even with a correct derivative.',
    'Initial mean',c(1,8,2,.5),
    r"(b <- log(a)
# Each update uses the previous log mean. exp() returns it to the count scale.
for(i in 1:7) b[i+1] <- b[i]+4/exp(b[i])-1
plot(0:7,exp(b),type="b",ylim=range(c(3,5,exp(b))),xlab="Iteration",ylab="Mean")
abline(h=4,col="#17634b",lty=2)
exp(tail(b,1)))",
    'A small starting mean can produce a large first step. A fitting routine can shorten an unsuccessful step and try again. Check the likelihood, warnings and final estimates.',
    'What happens if the design columns are identical?',
    'The weighted normal equations cannot identify separate coefficients. More iterations cannot repair the missing information.'),
  math_lesson('Statistical Inference',
    'An estimate varies from sample to sample. Its standard error estimates the spread of that sampling distribution. Under regular large-sample conditions the inverse information matrix approximates coefficient covariance. Take the square root of a diagonal entry for the corresponding standard error.',
    r"(\begin{aligned}Z_W&=(\hat b-b_0)/\mathrm{SE}(\hat b)\\S&=U(b_0)^2/I(b_0)\\D&=2\{\ell(\hat b)-\ell(b_0)\}\end{aligned})",
    'For one parameter the Wald test measures standardized distance at the estimate. The score test measures slope at the null. The likelihood-ratio test compares heights. Under a regular interior null, the squared Wald statistic, score statistic and likelihood ratio above approach a chi-squared distribution with one degree of freedom.',
    'An estimated log rate ratio of 0.4 with standard error 0.15 gives a 95% Wald interval from 0.106 to 0.694. Exponentiating both endpoints yields a rate ratio interval of about 1.11 to 2.00.',
    'Standard error',c(.05,.5,.15,.01),
    r"(b <- .4
# Build the interval on the log scale before exponentiating both endpoints.
ci <- b+c(-1,1)*1.96*a
plot(b,1,xlim=c(-.7,1.5),ylim=c(.8,1.2),yaxt="n",ylab="",xlab="Log rate ratio",pch=19)
segments(ci[1],1,ci[2],1,lwd=3,col="#17634b")
abline(v=0,lty=2)
exp(ci))",
    'The null is zero on the log scale and one on the ratio scale. The interval widens as precision decreases. A 95% procedure aims to cover the true parameter in 95% of repeated samples under its assumptions.',
    'Why might the three tests disagree?',
    'They use different parts of the likelihood. Asymmetry, small samples and boundaries can make the quadratic approximation poor.'),
  math_lesson('Model Assessment',
    'A residual compares an observation with its fitted value. A Pearson residual divides that difference by the modelled standard deviation. Plot residuals against fitted values and important covariates. A pattern can reveal missing mean structure or a poor variance assumption.',
    r"(\begin{aligned}D&=2(\ell_{\rm saturated}-\ell_{\rm fitted})\\\mathrm{AIC}&=-2\ell+2k\\\mathrm{BIC}&=-2\ell+k\log n\end{aligned})",
    'A smaller deviance indicates a closer fit to the training data. Compare information criteria only for models fitted to the same observations with compatible likelihoods and constants. A change in the response scale can invalidate the comparison.',
    'A model adding two coefficients and gaining three log-likelihood units changes AIC by −6 + 4 = −2. With 100 observations the BIC change is −6 + 2 log(100) ≈ 3.21. The two criteria favor different models.',
    'Log-likelihood gain for two extra parameters',c(0,8,3,.25),
    r"(# Subtract twice the likelihood gain from each penalty increase.
delta <- -2*a+c(4,2*log(100))
barplot(delta,names.arg=c("AIC","BIC"),ylim=c(-13,10),col="#17634b",ylab="New minus old")
abline(h=0)
delta)",
    'Negative differences favor the larger model. For prediction, also evaluate loss on untouched observations. Keep related subjects together and preserve time order for forecasting.',
    'What is wrong with choosing a model repeatedly on the same test set?',
    'Its errors influenced the choice. Reserve new observations for the final assessment or use nested resampling.'),
  math_lesson('Smoothing and Regularization',
    'A basis is a collection of functions of x. Adding their weighted values creates a curve. A spline joins polynomial pieces at knots with continuity conditions. More basis functions allow more shapes. A penalty controls which of these shapes the fit prefers.',
    r"(\begin{aligned}f(x)&=\sum_j b_jB_j(x)\\Q(b)&=\|y-Bb\|^2+\lambda b^\mathsf TSb\\(B^\mathsf TB+\lambda S)\hat b&=B^\mathsf Ty\end{aligned})",
    'Differentiating the squared error gives twice B transpose times the fitted error. Differentiating the penalty adds twice λSb. Set their sum to zero to obtain the last equation. A second-difference penalty discourages abrupt changes in adjacent coefficient slopes.',
    'For coefficients (1, 3, 5) the second difference is 5 − 6 + 1 = 0. For (1, 5, 5) it is −4 and contributes 16 before multiplying by λ. The same basis can therefore support very different fits.',
    'Log base 10 of penalty strength',c(-4,4,0,.25),
    r"(set.seed(23)
x <- seq(0,1,length.out=60)
y <- sin(6*x)+rnorm(60,sd=.35)
B <- splines::bs(x,df=14,intercept=TRUE)
D <- diff(diag(ncol(B)),differences=2)
# Here H is the smoother matrix. It maps observations to fitted values.
H <- B %*% solve(crossprod(B)+10^a*crossprod(D),t(B))
plot(x,y,pch=16,col="grey60")
lines(x,H%*%y,col="#17634b",lwd=2)
sum(diag(H)))",
    'The matrix H maps observations to fitted values. Its diagonal sum measures effective degrees of freedom for this linear smoother. Watch flexibility fall as the penalty increases.',
    'Does an enormous penalty force the whole curve to zero?',
    'No. Coefficient sequences with zero second differences incur no penalty. The fit retains those directions even under strong smoothing.'))

math_button <- function(i,label=NULL) {
  if(is.null(label))label <- paste0('M',i,' · ',math_library[[i]]$title)
  tags$button(type='button',class='math-link',`data-math`=i,`aria-haspopup`='dialog',label)
}
math_dialog <- function() {
  tags$dialog(id='math-library',`aria-labelledby`='math-heading',
    div(class='math-bar',strong(id='math-heading','Mathematical Foundations'),
        tags$button(type='button',class='btn-resource',`data-close-dialog`='true','Return to chapter')),
    div(class='math-reader',uiOutput('math_content')))
}
math_links <- function(id) {
  ids <- if(id %in% names(bridges)) bridges[[id]]$refs else
    switch(id,model_review=c(1,2,3),ts_start=c(3,4),ts_ar=c(3,8,9),ts_integrated=c(4,10,11),
           ts_var=c(4,7),ts_vol=c(2,3,8),ts_ecm=c(4,7,10))
  div(class='math-links',span(class='sidebar-label','Mathematical background'),lapply(ids,math_button))
}
math_calculate <- function(m,a) {
  seed <- get0('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  on.exit(if(!is.null(seed))assign('.Random.seed',seed,.GlobalEnv) else if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv))
  eval(parse(text=m$script),envir=list(a=a),enclos=globalenv())
}
math_server <- function(input,output) {
  output$math_content <- renderUI({
    i <- input$math_topic
    req(length(i)==1,i %in% 0:12)
    if(i==0)return(div(h2('Choose a lesson'),div(class='math-index',lapply(seq_along(math_library),math_button))))
    m <- math_library[[i]]
    g <- math_guides[[i]]
    tagList(math_button(0,'All 12 lessons'),h2(paste0('M',i,' · ',m$title)),p(class='chapter-intro',g$question),p(m$opening),
      p(g$notation),
      math_block(m$formula),p(m$reasoning),h3('Worked example'),p(m$example),
      h3(g$title),p(g$setup),math_block(g$equation),p(g$interpretation),
      h3('Explore in R'),p(g$experiment),
      div(class='lab-card',sliderInput(paste0('math_value_',i),m$control,min=m$limits[1],max=m$limits[2],
        value=m$limits[3],step=m$limits[4],width='100%'),
        plotOutput(paste0('math_plot_',i),height='290px'),textOutput(paste0('math_result_',i)),
        p(m$observation)),
      tags$details(tags$summary('View R code'),r_example_block(textOutput(paste0('math_script_',i),inline=TRUE))),
      uiOutput('math_exercise'),tags$details(tags$summary('Optional reflection · ungraded'),p(m$question),tags$details(tags$summary('Worked answer'),p(m$answer))),
      math_sources(g),
      div(class='math-links',if(i>1)math_button(i-1,'← Previous'),if(i<12)math_button(i+1,'Next lesson →')))
  })
  outputOptions(output,'math_content',suspendWhenHidden=FALSE)
  for(n in seq_along(math_library))local({
    i <- n
    m <- math_library[[i]]
    value <- reactive({a<-input[[paste0('math_value_',i)]];req(is.numeric(a),length(a)==1,a>=m$limits[1],a<=m$limits[2]);a})
    answer <- reactiveVal()
    output[[paste0('math_plot_',i)]] <- renderPlot({
      par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
      answer(math_calculate(m,value()))
      invisible(NULL)
    },res=110)
    output[[paste0('math_result_',i)]] <- renderText({
      labels<-c('Conditional probability','Median','Total variance','Sample correlation','New probability from 0.2',
        'Local slope','Matrix rank','Fisher information','Final mean','Rate ratio interval','Changes in AIC and BIC','Effective degrees of freedom')
      paste(labels[i], '·',paste(signif(req(answer()),5),collapse='  /  '))
    })
    output[[paste0('math_script_',i)]] <- renderText(paste0('# ',m$control,' (slider value)\na <- ',value(),'\n',m$script))
  })
}
