# The same innovations are used at every slider position.
series_noise <- function() {
  old <- get0('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  on.exit(if(is.null(old)) rm('.Random.seed',envir=.GlobalEnv) else assign('.Random.seed',old,.GlobalEnv))
  set.seed(49054)
  matrix(rnorm(480),120,4)
}

series_controls <- list(
  ts_start=list('Seasonal amplitude',0,4,2,.25,'Compare the same random fluctuations with and without a repeating 12-step cycle. Inspect lag 12 in the lower panel.'),
  ts_ar=list('Autoregressive coefficient',-.95,.95,.7,.05,'Move through zero. Compare the series with the response to one isolated unit shock.'),
  ts_integrated=list('Forecast horizon',1,30,10,1,'Extend the forecast from the final observation. The bands describe a Gaussian random walk with known innovation variance.'),
  ts_var=list('Cross-lag coefficient',0,.5,.2,.05,'Both own-lag effects equal 0.7. Start with a one-unit increase in the first series and watch the second respond.'),
  ts_vol=list('Weight on lagged variance',0,.79,.7,.01,'Keep the long-run variance at one. Compare the expected variance after a three-standard-deviation shock as persistence changes.'),
  ts_ecm=list('Gap persistence',0,1,.75,.05,'The two panels share the same innovations. At one, the gap becomes a second random walk.'))
series_demo <- function(id) {
  s <- series_controls[[id]]
  div(class='lab-card',prose(s[[6]]),
      sliderInput(paste0(id,'_parameter'),s[[1]],s[[2]],s[[3]],s[[4]],step=s[[5]],width='100%'),
      plotOutput(paste0(id,'_illustration'),height='400px'),
      div(class='figure-caption',textOutput(paste0(id,'_interpretation'))))
}
series_demo_server <- function(input,output) {
  z <- series_noise()
  for(key in names(series_controls)) local({
    id <- key
    value <- reactive({v <- input[[paste0(id,'_parameter')]];req(is.numeric(v),length(v)==1,is.finite(v));v})
    output[[paste0(id,'_interpretation')]] <- renderText({
      v <- value()
      switch(id,
        ts_start=sprintf('Simulated series. The seasonal component ranges from %.2f to %.2f. The noise has standard deviation one.',-v,v),
        ts_ar=sprintf('At lag two the remaining effect is %.3f. The stationary variance with unit innovation variance is %.2f.',v^2,1/(1-v^2)),
        ts_integrated=sprintf('At horizon %d the forecast standard error is %.2f. The pointwise 95%% interval extends %.2f units either side of the forecast.',as.integer(v),sqrt(v),1.96*sqrt(v)),
        ts_var=sprintf('The spectral radius is %.2f. %s',.7+v,if(abs(v-.3)<1e-8)'The common movement persists indefinitely.' else if(v<.3)'Both effects decay toward zero.' else 'Feedback amplifies the common movement.'),
        ts_vol=sprintf('Persistence is %.2f. The expected variance five periods after the shock is %.3f.',.2+v,1+1.6*(.2+v)^4),
        ts_ecm=if(v==1)'The gap has a unit root. The simulated series no longer share a stationary equilibrium error.' else sprintf('The expected fraction of a gap remaining after three periods is %.3f. The adjustment coefficient is %.2f.',v^3,v-1))
    })
    output[[paste0(id,'_illustration')]] <- renderPlot(series_plot(id,value(),z),res=110)
  })
}
series_plot <- function(id,v,z) {
  green <- '#14654c'; blue <- '#365b9a'
  par(mfrow=c(if(id %in% c('ts_start','ts_ar','ts_ecm'))2 else 1,1),
      mar=c(3.5,3.7,2,1),mgp=c(2,.65,0),bty='l',cex=.88)
  trace <- function(y,title) plot(y,type='l',col=green,xlab='Time',ylab='',main=title)
  if(id=='ts_start'){
    y <- z[,1]+v*sin(2*pi*(1:120)/12)
    trace(y,'Noise and a seasonal pattern')
    acf(y,lag.max=30,main='Sample autocorrelations',col=green)
  } else if(id=='ts_ar'){
    y <- as.numeric(stats::filter(z[,1],v,method='recursive'))
    trace(y,'Simulated series starting from zero')
    plot(0:15,v^(0:15),type='b',ylim=c(-1,1),col=blue,xlab='Lag',ylab='Effect',main='Unit shock response')
    abline(h=0,lty=2)
  } else if(id=='ts_integrated'){
    y <- cumsum(z[1:50,1]); h <- 0:v
    plot(y,type='l',xlim=c(1,80),ylim=range(y,y[50]+c(-11,11)),main='Random walk and forecast',xlab='Time',ylab='Level')
    polygon(50+c(h,rev(h)),y[50]+1.96*c(sqrt(h),-sqrt(rev(h))),col='#cee5dc',border=NA)
    lines(50+h,rep(y[50],length(h)),col=green,lwd=2)
    abline(v=50,lty=2)
  } else if(id=='ts_var'){
    h <- 0:20
    a <- (.7+v)^h; b <- (.7-v)^h
    matplot(h,cbind(a+b,a-b)/2,type='l',col=c(green,blue),lwd=2,xlab='Steps after shock',ylab='Effect')
    legend('topleft',c('First response','Second response'),lty=1:2,col=c(green,blue),lwd=2,bg='white')
  } else if(id=='ts_vol'){
    plot(1:30,1+1.6*(.2+v)^(0:29),type='b',ylim=c(.9,2.7),col=green,
         xlab='Periods after shock',ylab='Expected variance')
    abline(h=1,lty=2)
  } else {
    x <- cumsum(z[,1]); gap <- as.numeric(stats::filter(z[,2],v,method='recursive'))
    matplot(cbind(2*x+gap,2*x),type='l',col=c(green,blue),main='Simulated levels',xlab='Time',ylab='')
    legend('topleft',c('y','2x'),col=c(green,blue),lty=1:2,bg='white')
    trace(gap,'Gap between the curves')
    abline(h=0,lty=2)
  }
}

series_background <- function(id) switch(id,
  ts_start=list(
    'Random variables and observed paths'=rich(
      prose('Imagine measuring temperature at noon every day. Before taking a reading, several values are possible. We represent that uncertainty by a random variable. A stochastic process is a collection of such variables indexed by time. The measurements in our file form one realization, or path, of that process.'),
      math_block(r"(Y_1,Y_2,\ldots,Y_T \quad\longrightarrow\quad y_1,y_2,\ldots,y_T)"),
      prose('An expectation averages across hypothetical repetitions at the same time. A sample average uses different times along one path. To use the latter to estimate a common mean we need a stable mean and enough independent information as the record grows. A thousand near-identical readings can tell us much less than a thousand independent ones.'),
      prose('Check the spacing first. If Tuesday is missing, the row before Wednesday may be Monday. A one-row lag then spans two days. Sorting the dates alone cannot repair the gap.')),
    'Mean, variance and covariance'=rich(
      prose('Begin with independent measurements around a fixed level. Each error has mean zero and variance sigma squared. In this example the errors are independent and identically distributed.'),
      math_block(r"(Y_t=\mu+\varepsilon_t,\qquad E(Y_t)=\mu,\qquad \operatorname{Var}(Y_t)=E[(Y_t-\mu)^2]=\sigma^2)"),
      prose('Variance averages squared departures from the mean. Covariance replaces the square by a product at two times. When above-average days tend to follow above-average days, and below-average days follow below-average days, both kinds of pair make positive contributions.'),
      math_block(r"(\gamma_k=E[(Y_t-\mu)(Y_{t-k}-\mu)])"),
      prose('For a stable mean of 20, readings of 22 and 23 contribute 2 × 3 = 6. Readings of 22 and 17 contribute −6. Averaging many pairs estimates their tendency to move together. Weak white noise has zero mean, constant finite variance and zero covariance at every nonzero lag. Its squared values may still be dependent.')),
    'Trend and seasonality'=rich(
      prose('A trend is a sustained change in level. Seasonality repeats at a known interval, such as the annual cycle of daily temperatures. A series can have both. Adjacent days can resemble each other simply because they belong to the same season.'),
      math_block(r"(Y_t=m_t+s_t+\varepsilon_t,\qquad s_{t+12}=s_t)"),
      prose('For monthly observations, subtracting the previous month measures recent change. Subtracting the same month last year removes a fixed annual pattern. These transformations answer different questions.'))),
  ts_ar=list(
    'From regression to dependence'=rich(
      prose('An intercept-only regression predicts the same mean every day. Suppose the usual level is 50 and today’s reading is 60. If tomorrow tends to retain 70% of today’s departure, our prediction becomes 50 + 0.7 × 10 = 57.'),
      math_block(r"(Y_t-\mu=\phi(Y_{t-1}-\mu)+\varepsilon_t)"),
      prose('The innovation has conditional mean zero given the past. Expanding the brackets gives an intercept c equal to (1 − φ)μ. At a mean of 50 and persistence of 0.7 the intercept is 15. The fitted mean at yesterday’s value of 60 is therefore 15 + 0.7 × 60 = 57.')),
    'Stationary mean and variance'=rich(
      prose('Take expectations on both sides of the intercept form. Under stationarity the expected value is the same at both dates. With no other predictors we can solve for it.'),
      math_block(r"(\begin{aligned}\mu&=c+\phi\mu\\(1-\phi)\mu&=c\\\mu&=\frac{c}{1-\phi}\end{aligned})"),
      prose('Subtract this mean. Squaring and averaging gives a cross-product of the lagged departure and today’s innovation. Its expectation vanishes because the innovation is unpredictable from the past. With innovation variance σ² the remaining terms give'),
      math_block(r"(\begin{aligned}\gamma_0&=\phi^2\gamma_0+\sigma^2\\\gamma_0&=\frac{\sigma^2}{1-\phi^2}\end{aligned})"),
      prose('A positive finite variance for this causal process requires |φ| below one. Multiplying the centered equation by a past departure gives the recursion below. Each additional lag multiplies the correlation by φ.'),
      math_block(r"(\gamma_k=\phi\gamma_{k-1},\quad \rho_0=1,\quad \rho_k=\phi^k\quad(k\geq1))")),
    'Moving averages and invertibility'=rich(
      prose('An alternative is to let yesterday’s surprise affect today directly. With independent innovations, two observations one step apart share one innovation. At larger separations they share none.'),
      math_block(r"(Y_t-\mu=\varepsilon_t+\theta\varepsilon_{t-1},\qquad \rho_1=\frac{\theta}{1+\theta^2})"),
      prose('Solving for the current innovation and substituting repeatedly gives weights 1, −θ, θ² and so on on the centered observations. When |θ| is below one the influence of remote observations fades. This recovery of innovations from observations is called invertibility.'))),
  ts_integrated=list(
    'Random walks and unit roots'=rich(
      prose('In a stable autoregression, a shock gradually disappears. Set the lag coefficient to one and the intercept to zero. Each shock now remains in every later level. With a fixed starting value and independent zero-mean innovations of variance σ², repeated substitution gives'),
      math_block(r"(Y_t=Y_{t-1}+\varepsilon_t=Y_0+\sum_{j=1}^t\varepsilon_j,\qquad \operatorname{Var}(Y_t)=t\sigma^2)"),
      prose('The mean can stay constant while the variance grows. The polynomial 1 − B vanishes at B = 1, hence the term unit root. Subtracting the previous observation recovers the stationary innovations. A series that needs one such difference is called integrated of order one, written I(1).')),
    'Deterministic and stochastic trends'=rich(
      prose('A straight trend with independent noise returns to its trend line after a temporary shock. A random walk with drift starts its next step from the new level. Removing a fitted straight line handles the former but generally leaves persistent dependence in the latter.'),
      math_block(r"(\begin{aligned}Y_t&=a+bt+\varepsilon_t\\Z_t&=b+Z_{t-1}+\varepsilon_t\end{aligned})"),
      prose('Both series increase by b on average. In the first series differencing introduces a negative lag-one correlation in its noise. In the second it leaves independent changes. Examine the time plot and correlation of changes before choosing the order of differencing.')),
    'Forecast uncertainty'=rich(
      prose('For a driftless random walk the best squared-error prediction at every horizon is the last observed level. Each additional step adds an independent unknown innovation. Forecast errors therefore accumulate even when the point forecast stays fixed.'),
      math_block(r"(Y_{T+h}-\widehat Y_{T+h\mid T}=\sum_{j=1}^{h}\varepsilon_{T+j},\qquad \mathrm{SE}_h=\sigma\sqrt h)"),
      prose('With Gaussian innovations and known variance a pointwise 95% prediction interval uses the forecast plus or minus 1.96 standard errors. Four steps ahead it is twice as wide as at one step. The formula here applies to this random walk. Other models weight future shocks differently.'))),
  ts_var=list(
    'Vectors and matrix multiplication'=rich(
      prose('For two measurements at the same time, put their values in a column. A matrix collects the coefficients of two regressions. Multiply each row by the column, pairing corresponding entries and adding the products.'),
      math_block(r"(\begin{pmatrix}0.6&0.1\\0.2&0.5\end{pmatrix}\begin{pmatrix}50\\80\end{pmatrix}=\begin{pmatrix}0.6(50)+0.1(80)\\0.2(50)+0.5(80)\end{pmatrix}=\begin{pmatrix}38\\50\end{pmatrix})"),
      prose('Each diagonal entry measures persistence within one series. An off-diagonal entry measures the change in one conditional mean per unit increase in the other lagged variable, holding the remaining lagged values fixed. Changing measurement units changes these coefficients.')),
    'Contemporaneous covariance'=rich(
      prose('A weather event can surprise both equations on the same day. Put each innovation variance on the diagonal and their shared covariance in both off-diagonal positions.'),
      math_block(r"(\Sigma=\begin{pmatrix}4&3\\3&9\end{pmatrix},\qquad \operatorname{Corr}(\varepsilon_{1t},\varepsilon_{2t})=\frac{3}{\sqrt{4}\sqrt{9}}=0.5)"),
      prose('A positive covariance here describes simultaneous forecast errors. Cross-lag effects belong to the mean equations. To keep the covariance matrix positive definite, each variance must be positive and the absolute covariance must be smaller than the product of the standard deviations.')),
    'Feedback and eigenvalues'=rich(
      prose('A disturbance vector v becomes Av after one step and A²v after two. An eigenvector is a direction whose multiplication by A merely scales it. Its eigenvalue is that scale factor.'),
      math_block(r"(Av=\lambda v\quad\Longrightarrow\quad A^h v=\lambda^h v)"),
      prose('For equal diagonals of 0.7 and equal cross-effects b, a common movement (1, 1) has multiplier 0.7 + b. An opposing movement (1, −1) has multiplier 0.7 − b. A shock to the first series alone is half of each movement added together.'))),
  ts_vol=list(
    'Conditional and unconditional variation'=rich(
      prose('Imagine two equally common regimes. In calm periods the next error has standard deviation 1. In turbulent periods it has standard deviation 3. Both regimes have zero mean. Before learning the regime, the variance is the average of 1 and 9, which is 5. Knowing the regime changes our uncertainty even though the expected error stays zero.'),
      math_block(r"(h_t=E(\varepsilon_t^2\mid\mathcal F_{t-1}),\qquad E(h_t)=E(\varepsilon_t^2))"),
      prose('The symbol F with index t−1 denotes information available through yesterday. Conditional heteroskedasticity means that the variance given this information changes over time. Volatility is the square root of that variance and has the same units as the response.')),
    'Squared innovations and clustering'=rich(
      prose('If the direction of a shock is unpredictable, the correlation of successive errors can be close to zero. Squaring removes the sign. A sequence of large positive and negative errors then appears as a run of large squares.'),
      math_block(r"(h_t=\omega+\alpha\varepsilon_{t-1}^2,\qquad \varepsilon_t=\sqrt{h_t}z_t)"),
      prose('This first-order ARCH model gives the most recent squared shock a direct role. The standardized shock z has conditional mean zero and conditional variance one. If the fitted model captures the clustering, the autocorrelation of squared standardized residuals should weaken.')),
    'Long-run variance'=rich(
      prose('Add a term β times yesterday’s variance. In a stationary process with finite variance V, the expected squared error and expected conditional variance are both V. Taking expectations and collecting the terms gives'),
      math_block(r"(V=\omega+(\alpha+\beta)V,\qquad V=\frac{\omega}{1-\alpha-\beta})"),
      prose('The experiment holds V at one by setting the intercept to 1 − α − β. With α fixed at 0.2 a shock of magnitude 3 from variance one raises next period’s variance by 0.2 × (9 − 1) = 1.6. Each later expected excess is multiplied by α + β.'))),
  ts_ecm=list(
    'Common trends and spurious regression'=rich(
      prose('Two independent random walks sometimes travel in the same direction for many periods. A regression in levels can then have a high coefficient of determination even though the innovations are unrelated. Persistent residuals invalidate the usual independent-error standard errors. This is called spurious regression.'),
      prose('A stationary series is often denoted I(0). A series whose first differences are stationary but whose level has a unit root is I(1). Cointegration asks whether a combination of I(1) levels removes the stochastic trend.')),
    'Cancellation of a shared trend'=rich(
      prose('Construct x by accumulating independent shocks. Let y track twice x with an additional deviation e. A second innovation u changes the deviation, while the coefficient ρ determines how much of yesterday’s deviation persists.'),
      math_block(r"(\begin{aligned}x_t&=x_{t-1}+w_t\\y_t&=2x_t+e_t\\e_t&=\rho e_{t-1}+u_t\end{aligned})"),
      prose('For |ρ| below one the deviation has a stationary solution. The combination y − 2x removes the entire random walk. At ρ = 1, independent u shocks create another permanent trend. Even a convincing visual match of the levels can then be misleading.')),
    'Derivation of the correction term'=rich(
      prose('Subtract yesterday’s equation for y from today’s and replace the change in the deviation by its autoregressive expression.'),
      math_block(r"(\begin{aligned}\Delta y_t&=2\Delta x_t+e_t-e_{t-1}\\&=2\Delta x_t+(\rho-1)(y_{t-1}-2x_{t-1})+u_t\end{aligned})"),
      prose('A persistence of 0.8 implies an adjustment of −0.2. Conditional on the past, the new x shock has expectation zero. In a joint model the two equations can absorb that shared shock through their innovation covariance. The general model below also allows for recent changes.'))))

series_estimation <- function(id) switch(id,
  ts_start=rich(
    prose('The starting model fits a straight line to pairs of consecutive readings. Least squares chooses the intercept and slope that minimize the sum of squared prediction errors. Each residual is an observed value minus its fitted value.'),
    math_block(r"(\widehat Y_t=\widehat c+\widehat\phi Y_{t-1},\qquad r_t=Y_t-\widehat Y_t)"),
    prose('The slope describes the association between adjacent readings. Inspect the residuals in date order. If a seasonal pattern remains, a large slope may be partly capturing a shared seasonal mean. The next chapter adds an explicit model for innovations.')),
  ts_ar=rich(
    prose('For a Gaussian model, the conditional mean m and variance h determine how much probability density the model assigns to each reading given its history. With a specified initialization, each prediction contributes a term to the conditional log likelihood.'),
    math_block(r"(\ell_t=-\tfrac12\left[\log(2\pi)+\log h_t+\frac{(y_t-m_t)^2}{h_t}\right])"),
    prose('A larger variance reduces the penalty for a large error but increases the log variance term. Fisher scoring uses the gradient of the sum and the expected information to update the coefficients. The recursion and its starting values determine how earlier errors enter later contributions.'),
    math_block(r"(\eta_1=c,\qquad\eta_2=\log h,\qquad\eta_3=\phi)"),
    prose('In the ARXff() example, drift and the autoregressive coefficient use identity links. A log variance predictor of log(4) means variance 4 and standard deviation 2. The drift is only one part of the fitted conditional mean. ARMAXff() adds a moving average coefficient. An identity link alone cannot guarantee stability, so inspect the root checks.')),
  ts_integrated=rich(
    prose('In the example with a signal, ARIMAXff() differences both the response and the covariate. The fitted predictor columns correspond to drift, log variance and two dependence coefficients. A single change in the signal can enter two distinct equations.'),
    math_block(r"(\eta_{1t}=a_1+b_1\Delta x_t,\qquad \eta_{2t}=a_2+b_2\Delta x_t,\qquad h_t=\exp(\eta_{2t}))"),
    prose('An increase of one unit in the differenced signal changes drift by b₁ and multiplies variance by exp(b₂). Read Diffx:1 and Diffx:2 in that order. The model without the signal estimates constant drift and log variance.'),
    prose('The comparison in R fits regression with integrated errors by likelihood. Its external coefficient describes a level effect before the error process is differenced. Use the held-out mean absolute error to compare its forecast with persistence. Comparing the two packages’ coefficients alone cannot establish forecast accuracy.')),
  ts_var=rich(
    prose('VARff() estimates both mean equations and the covariance structure jointly. For two series the five predictors in this fit are'),
    math_block(r"(\boldsymbol\eta_t=(m_{1t},m_{2t},\log h_1,\log h_2,\sigma_{12})^\mathsf T)"),
    prose('The first two are conditional means. Exponentiate the next two to recover innovation variances. The last is a covariance on its original scale. The Gaussian likelihood measures joint prediction errors relative to this covariance matrix, accounting for their different scales and shared movement.'),
    prose('Read Y1Lag1:2 as the effect of the first lagged variable in the second equation. To test whether the second variable adds predictive information for the first, compare forecasts with and without that lag using the same chronological evaluation period.')),
  ts_vol=rich(
    prose('The experimental ARMAX.GARCHff() fit returns the conditional variance on its original scale. With this identity link a value of 4 means a conditional standard deviation of 2. Verify positive variances, nonnegative lag weights and their sum below one before using the long-run formula.'),
    math_block(r"(z_t=\frac{y_t-\widehat m_t}{\sqrt{\widehat h_t}},\qquad \operatorname{Var}(sT_\nu)=s^2\frac{\nu}{\nu-2}\quad(\nu>2))"),
    prose('In the separate Student t fit, the scale uses a log link and degrees of freedom use a log-log link. Invert the latter by exponentiating twice. At five degrees of freedom and unit scale the variance is 5/3. Curvature in a normal quantile plot can persist after a good Student t fit because its tails differ from Gaussian tails.')),
  ts_ecm=rich(
    prose('The Engle–Granger approach first estimates a relationship in levels and then uses its lagged residual in equations for changes. With observed data the first-stage residual must be assessed for stationarity. Its critical values account for estimating the long-run coefficients.'),
    math_block(r"(\widehat e_t=x_t-\widehat a-\widehat b y_t,\qquad \Delta\mathbf Y_t=\mathbf c+\boldsymbol\alpha\widehat e_{t-1}+\Gamma\Delta\mathbf Y_{t-1}+\mathbf u_t)"),
    prose('ECM.EngleGran() normalizes this example on x, the second response. ErrorsLag1:1 and ErrorsLag1:2 measure the response of each change to the estimated gap. The first two predictors give expected changes, followed by two log variances and a covariance. Inspect both adjustment coefficients because either variable may contribute to restoring equilibrium.')))
