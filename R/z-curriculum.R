# Course architecture follows Yee (2015) TOC, current VGAM help and 2026 workshop.
# Lessons progress from mathematical foundations to software and applications.
original_chapters <- setNames(chapters,c('orientation','glm','links','zip','constraints','smooth','vfl','gaitd','flation','boundary'))
course_lesson <- function(title,subtitle,sections,code,question,choices,explanation,help='vglm',time='25 min') {
  lesson(title,subtitle,time,c('Connect the mathematical definition to a worked example','Read and reproduce the corresponding R calculation'),sections,code,question,choices,1L,explanation,help=help)
}
rich <- function(...) shiny::tagList(...)
prose <- function(...) shiny::p(...)
new_chapters <- list(
 likelihood=course_lesson('Likelihood, score and information','How probability models become parameter estimates.',list(
  'Start from a probability model'=rich(prose('A probability model assigns a probability or density to a possible response. In likelihood, the observed responses stay fixed while the unknown parameters vary. Conditional independence allows the contribution of each observation to be multiplied; taking logarithms turns the product into a sum.'),math_block(r'(L(\boldsymbol\beta;\mathbf y)=\prod_{i=1}^n f(y_i;\boldsymbol\theta_i(\boldsymbol\beta)),\qquad \ell(\boldsymbol\beta)=\sum_{i=1}^n\log f(y_i;\boldsymbol\theta_i(\boldsymbol\beta)))')),
  'Work it out for one Poisson rate'=rich(prose('Suppose independent counts share one positive rate. The factorial terms affect the log likelihood but not its derivative with respect to the rate. Differentiating tells us which direction increases the objective.'),math_block(r'(\ell(\lambda)=\left(\sum_i y_i\right)\log\lambda-n\lambda-\sum_i\log(y_i!),\qquad U(\lambda)=\frac{\sum_i y_i}{\lambda}-n)'),prose('For counts 1, 3, 2 and 6, their sum is 12 and n is 4. Setting the score to zero gives an estimated rate of 3. This is the sample mean. This result needs no regression algorithm because it has a closed form.')),
  'Score is slope; information is curvature'=rich(math_block(r'(\mathbf U(\boldsymbol\beta)=\frac{\partial\ell}{\partial\boldsymbol\beta},\quad \mathbf J(\boldsymbol\beta)=-\frac{\partial^2\ell}{\partial\boldsymbol\beta\,\partial\boldsymbol\beta^{\mathsf T}},\quad \mathcal I(\boldsymbol\beta)=\operatorname E[\mathbf J(\boldsymbol\beta)])'),prose('U is the score vector. J is observed information, the negative Hessian of log likelihood at the observed data. I is expected information under the model. Near a regular, identifiable maximum, inverse information approximates the covariance of the estimated coefficients. Boundary estimates and separation require further examination because these approximations can fail.'),math_block(r'(\widehat{\operatorname{Cov}}(\widehat{\boldsymbol\beta})\approx\mathcal I(\widehat{\boldsymbol\beta})^{-1},\qquad \widehat{\operatorname{SE}}(\widehat\beta_j)=\sqrt{[\widehat{\operatorname{Cov}}]_{jj}})')),
  'The same rate on the link scale'=rich(prose('Use the log link so the predictor can be any real number. The likelihood has not changed: it is being expressed in another coordinate. The score changes by the chain rule.'),math_block(r'(\eta=\log\lambda,\quad \ell(\eta)=\eta\sum_i y_i-ne^\eta-\sum_i\log(y_i!),\quad U(\eta)=\sum_i y_i-ne^\eta,\quad\mathcal I(\eta)=ne^\eta)'),prose('This is why a link is part of estimation as well as interpretation. The next lessons connect the vector of linked parameters to Fisher scoring and weighted least squares.'))),
 r'(y <- c(1, 3, 2, 6)
# For each trial rate, add the log probabilities of the observed counts.
loglik <- function(lambda) sum(dpois(y, lambda, log = TRUE))
# maximum = TRUE finds the peak. Compare fit$maximum with mean(y).
fit <- optimize(loglik, interval = c(0.01, 12), maximum = TRUE)
c(numerical_MLE = fit$maximum, sample_mean = mean(y))
lambda <- seq(0.1, 10, length.out = 200)
plot(lambda, vapply(lambda, loglik, numeric(1)), type = "l")
abline(v = mean(y), lty = 2)
)', 'For counts 1, 3, 2 and 6 with a shared Poisson rate, what is the MLE?',c('3, the sample mean','12, the total count','The rate must be 1'),'The score is 12/λ − 4. Its zero occurs at λ = 3.'),
 irls=course_lesson('Fisher scoring and IRLS','Follow a model from its first guess to a fitted solution.',list(
  'Turn likelihood into an iterative update'=rich(prose('When a likelihood has no convenient closed-form maximum, start with coefficients, evaluate a score and information matrix, and update. Newton–Raphson uses observed information; Fisher scoring uses its expectation. The workshop expresses this as an iteratively reweighted least-squares problem.'),math_block(r'(\boldsymbol\beta^{(t+1)}=\boldsymbol\beta^{(t)}+\mathcal I(\boldsymbol\beta^{(t)})^{-1}\mathbf U(\boldsymbol\beta^{(t)}))'),prose('The inverse denotes the mathematical solution. Software normally solves a linear system rather than forming that inverse explicitly. Changing weights and pseudo-responses at each iteration is the reason for “iteratively reweighted”.')),
  'Derive the Poisson log-link case'=rich(math_block(r'(\eta_i=\mathbf x_i^{\mathsf T}\boldsymbol\beta,\quad\mu_i=e^{\eta_i},\quad\mathbf U=\mathbf X^{\mathsf T}(\mathbf y-\boldsymbol\mu),\quad\mathcal I=\mathbf X^{\mathsf T}\operatorname{diag}(\mu_i)\mathbf X)'),math_block(r'(w_i=\mu_i,\qquad z_i=\eta_i+\frac{y_i-\mu_i}{\mu_i},\qquad\boldsymbol\beta^{(t+1)}=(\mathbf X^{\mathsf T}\mathbf W\mathbf X)^{-1}\mathbf X^{\mathsf T}\mathbf W\mathbf z)'),prose('At the first iteration with all coefficients zero, every mean and weight is 1 and each pseudo-response is y minus 1. This is a working regression, not a transformed-response model: the pseudo-response is recomputed from the current fit. The lab lets you inspect this update.')),
  'Extend weights from scalars to blocks'=rich(prose('For M predictors per observation, the observation score is an M-vector and its weight is an M-by-M information block. Off-diagonal entries allow information about different predictors to interact. Stack observation blocks and combine them with the constrained big design matrix.'),math_block(r'(\mathbf u_i=\frac{\partial\ell_i}{\partial\boldsymbol\eta_i},\quad\mathbf W_i=-\operatorname E\!\left[\frac{\partial^2\ell_i}{\partial\boldsymbol\eta_i\partial\boldsymbol\eta_i^{\mathsf T}}\right],\quad\mathbf z_i=\boldsymbol\eta_i+\mathbf W_i^{-1}\mathbf u_i)'),prose('With known offsets, regress the adjusted working response z minus the offset on the big design. Use the scalar Poisson experiment to follow one update, then relate each quantity to its vector counterpart.')),
  'Convergence needs inspection'=rich(prose('Track log likelihood, coefficient changes, valid parameter values and warnings. A full step can overshoot: half-stepping tries a smaller fraction of the update. Near-collinearity and poor scaling can cause numerical difficulty; separation can instead mean a finite MLE does not exist. More iterations do not resolve every problem.'))),
 r'(set.seed(42)
d <- data.frame(x = runif(120, -1, 1))
d$y <- rpois(120, exp(0.3 + 0.6*d$x))
# ~ x builds two columns, a column of ones and the observed x values.
X <- model.matrix(~x, d)
beta <- c(0, 0)
# Recompute the working response z and weights mu at each step.
for (iteration in 1:8) {
  eta <- drop(X %*% beta)
  mu <- exp(eta)
  z <- eta + (d$y - mu)/mu
  beta <- lm.wfit(X, z, w = mu)$coefficients
  print(c(iteration = iteration, beta))
}
# Compare the last printed pair with the intercept and slope from glm().
coef(glm(y ~ x, poisson(), data = d))
)', 'In Poisson log-link IRLS, what changes between iterations?',c('The fitted means, working weights and pseudo-response','The observed response values','The explanatory variables must be randomly redrawn'),'The observations stay fixed. The current coefficients determine new means, weights and working responses.'),
 design=course_lesson('Design matrices and predictor-specific covariates','See how data and constraints shape each predictor.',list(
  'Small design: observations by explanatory terms'=rich(prose('Recall the discoveries regression. The command model.matrix(~ x, d) puts a 1 and the decade value in each row. Multiplying the 1900 row (1, 0) by the coefficients gives the intercept. The 1910 row (1, 1) adds one slope.'),math_block(r'(\mathbf X\boldsymbol\beta=\boldsymbol\eta)'),prose('model.matrix() converts a formula into a numerical design. A factor may produce several columns; an intercept is one column of ones. Count columns and free coefficients rather than treating the number of named variables as the model dimension.'),math_block(r'(\mathbf X\in\mathbb R^{n\times p},\qquad\mathbf x_i=(1,x_{i1},\ldots,x_{i,p-1})^{\mathsf T})')),
  'Big design: stack predictors within each observation'=rich(prose('Here we order two predictors for observation 1 first, then two for observation 2. Group free coefficients by explanatory term. With no constraints, an intercept contributes two free coefficients and one slope contributes another two.'),math_block(r'(\mathbf D=\begin{pmatrix}1&0&x_1&0\\0&1&0&x_1\\1&0&x_2&0\\0&1&0&x_2\\\vdots&\vdots&\vdots&\vdots\end{pmatrix},\quad\boldsymbol\gamma=(a_0,b_0,a_1,b_1)^{\mathsf T},\quad\boldsymbol\eta=\mathbf D\boldsymbol\gamma)'),prose('The ordering is stated explicitly because a different stacking convention produces a different-looking matrix with the same model. Constraints replace the identity contribution for a term with its H matrix, reducing the number of free columns.')),
  'The xij facility allows predictor-specific values'=rich(math_block(r'(\boldsymbol\eta_i=\boldsymbol\omega_i+\sum_{k=1}^p\operatorname{diag}(x_{ik1},\ldots,x_{ikM})\mathbf H_k\boldsymbol\gamma_k)'),prose('Without the special facility, a term uses the same covariate value in every predictor. The xij facility allows the value itself to depend on the predictor index. This differs from sharing coefficients with H. Check the current vglm/control documentation before specifying xij and form2; their dimensions and term matching matter.')),
  'Offsets and identifiability'=rich(prose('An offset is known and has coefficient fixed at one. A regression coefficient is estimated. Duplicate free columns create a rank-deficient design, so more than one coefficient vector gives the same predictor. Constraint matrices must be full column rank, and the resulting combined design must contain enough independent information to estimate its free coefficients.'),math_block(r'(\operatorname{rank}(\mathbf H_k)=r_k,\qquad\operatorname{rank}(\mathbf D)=\text{number of free coefficients})'))),
 r'(x <- c(0, 1, 2)
# Coefficient order: a0, b0, a1, b1
# For each xi, bind two rows. The last two columns are xi times the identity.
D <- do.call(rbind, lapply(x, function(xi)
  rbind(c(1, 0, xi, 0), c(0, 1, 0, xi))))
gamma <- c(-1, 1, -2, 2)
matrix(D %*% gamma, ncol = 2, byrow = TRUE)
qr(D)$rank
# A shared slope has three, rather than four, free coefficients.
# The last column is now xi times the shared constraint column (1, 1).
D_shared <- do.call(rbind, lapply(x, function(xi)
  rbind(c(1, 0, xi), c(0, 1, xi))))
ncol(D_shared)
)', 'What is different about xij compared with a parallelism constraint?',c('xij changes predictor-specific covariate values; H restricts coefficients','They always mean the same operation','xij changes observed responses'),'A covariate can have different values across predictors, while H controls how free coefficients contribute to those predictors.',help='vglm.control'),
 inference=course_lesson('Inference, residuals and model checks','Assess fit, uncertainty and statistical evidence.',list(
  'Regular inference has conditions'=rich(prose('For interior, identifiable parameters with adequate information, inverse information estimates coefficient uncertainty. Normal and chi-square approximations then support common tests. These assumptions can fail with sparse data, a boundary MLE, non-identifiability or separation. A fitting convergence flag does not establish those conditions.')),
  'Compare three hypothesis tests'=rich(math_block(r'(z_{\mathrm W}=\frac{\widehat\beta_j-\beta_{j0}}{\widehat{\operatorname{SE}}(\widehat\beta_j)},\quad D_{\mathrm{LR}}=2(\ell_{\mathrm{full}}-\ell_{\mathrm{null}}),\quad S=\mathbf U_0^{\mathsf T}\mathcal I_0^{-1}\mathbf U_0)'),prose('Wald uses the full-model estimate; likelihood ratio compares nested maximized likelihoods; score uses the null model. For nuisance parameters, the score statistic must use the appropriately adjusted information. These simple formulas do not remove the need for regularity or the correct reference distribution. Use the same response observations in nested comparisons.')),
  'Residuals ask a different question'=rich(math_block(r'(r_i^{\mathrm{response}}=y_i-\widehat\mu_i,\qquad r_i^{\mathrm{Pearson}}=\frac{y_i-\widehat\mu_i}{\sqrt{\widehat{\operatorname{Var}}(Y_i\mid\mathbf x_i)}})'),prose('A coefficient test concerns a specified restriction. Residual patterns concern lack of fit. Plot residuals against fitted means and covariates; look for mean patterns, unequal variability, influential observations and dependence. VGLMs can return several working residual components; read their dimensions and family definitions before treating them as ordinary response residuals.')),
  'Deviance, dispersion and AIC'=rich(math_block(r'(D=2(\ell_{\mathrm{saturated}}-\ell_{\mathrm{fitted}}),\qquad \widehat\phi_{\mathrm P}=\frac{\sum_i(r_i^{\mathrm P})^2}{n-p},\qquad\operatorname{AIC}=-2\ell(\widehat{\boldsymbol\beta})+2k)'),prose('The Pearson dispersion estimate shown is the familiar scalar GLM diagnostic, not a universal VGLM degrees-of-freedom rule. Saturated-model likelihoods and deviance are family-specific and may not be available for every VGAM family. AIC counts free fitted parameters and requires comparable likelihoods; quasi-likelihood is not an ordinary likelihood.')),
  'Follow the evidence to the workshop'=rich(prose('If Wald inference behaves unexpectedly near a boundary, continue to the parameter-space chapter for HDE, COPS, COPSD and WSDM. If residual variation remains after modelling the mean, continue to NB/VFL. If spikes reflect the observation mechanism, examine ZIP or GAITD. These are follow-up model questions, not automatic rules for choosing a family.'))),
 r'(d <- datasets::warpbreaks
small <- glm(breaks ~ wool, poisson(), data = d)
full <- glm(breaks ~ wool + tension, poisson(), data = d)
# Test the extra tension coefficients together under the Poisson assumption.
anova(small, full, test = "LRT")
# A ratio well above 1 calls the Poisson variance and the test into question.
c(Pearson_dispersion = sum(residuals(full, type = "pearson")^2)/df.residual(full))
AIC(small, full)
plot(fitted(full), residuals(full, type = "pearson"),
     xlab = "Fitted mean", ylab = "Pearson residual")
abline(h = 0, lty = 2)
)', 'A model converges but has a clear pattern in Pearson residuals. What follows?',c('Investigate model fit; convergence does not establish adequacy','Convergence proves the family is correct','Delete every coefficient with p > 0.05'),'Convergence concerns the fitting algorithm. Residual structure can still show a misspecified mean, variance or dependence.'),
 reducedrank=course_lesson('Reduced rank and the wider model family','Represent several predictors with a few latent combinations.',list(
  'A low-dimensional coefficient structure'=rich(prose('A full VGLM gives each predictor its own coefficient vector. Reduced rank makes selected effects pass through fewer latent combinations of explanatory variables. This is a coefficient-structure restriction, different from replacing straight-line effects with smooth functions.'),math_block(r'(\boldsymbol\eta_i=\mathbf B_1^{\mathsf T}\mathbf x_{i[1]}+\mathbf A\boldsymbol\nu_i,\qquad\boldsymbol\nu_i=\mathbf C^{\mathsf T}\mathbf x_{i[2]},\qquad\mathbf B_2=\mathbf C\mathbf A^{\mathsf T})'),prose('If A is M by R and C is p₂ by R, B₂ has rank at most R. The latent scores are covariate combinations, not additional observed responses.')),
  'A small rank-one example'=rich(math_block(r'(\boldsymbol\nu_i=c_1x_{i1}+c_2x_{i2},\qquad\boldsymbol\eta_i=\boldsymbol\alpha+\begin{pmatrix}a_1\\a_2\end{pmatrix}\nu_i)'),prose('Two predictors share one latent covariate combination, with different loadings. Scaling C up and A down leaves the product unchanged; identifying normalizations are therefore necessary. The VGAM implementation supplies model-specific conventions.')),
  'Where ordination fits'=rich(prose('The book develops reduced-rank VGLMs, constrained quadratic ordination and constrained additive ordination after VGAMs. rrvglm(), cqo(), cao() and rcim() address related but distinct structures. Use the book chapters and family documentation to develop these ideas into an ecological ordination analysis.'))),
 r'(C <- matrix(c(1, -0.5), ncol = 1)
A <- matrix(c(0.8, -1.2), ncol = 1)
# Multiply the weights by the transposed loadings. Check the rank with qr().
B <- C %*% t(A)
B
qr(B)$rank
x <- c(2, 1)
# The two calculations are identical.
drop(t(B) %*% x)
drop(A %*% (t(C) %*% x))
)', 'What does reduced rank restrict?',c('The coefficient structure through shared latent covariate combinations','The response must be a small integer','All effects must be smooth'),'Reduced rank imposes a factorization on a coefficient block and needs identifying normalizations.',help='rrvglm',time='15 min'),
 software=course_lesson('Using VGAM: specify, inspect, predict','Turn a model specification into interpretable results.',list(
  'The formula is only part of the model'=rich(prose('Choose a response distribution and parameterization, select its links, specify constraints and offsets, then construct the formula and data. Two fits with the same formula may represent different statistical models because their families or constraints differ.')),
  'Use accessors rather than guessing slots'=rich(prose('vglm() returns an S4 object. coef(fit, matrix = TRUE) labels predictor columns. constraints(fit) exposes coefficient restrictions. predict(fit, type = "link") returns linked predictors; type = "response" returns the family-defined response summary. AIC(), logLik(), vcov() and summary() provide different aspects of a fit. Inspect family help before interpreting each output.')),
  'Mean prediction versus parameter recovery'=rich(prose('For NB with default response prediction, the result is the expected count. Both link columns may exist even when size is intercept-only. Recover linked size with the inverse of its chosen link, not by assuming the second column is already on the parameter scale. The code below checks its reconstruction numerically.')),
  'Keep the analysis reproducible'=rich(prose('Record the VGAM version, seed for simulated data, response filtering, formula, family arguments and warning messages. Compare models on identical observations. Record sessionInfo() alongside an analysis so that package versions and numerical results can be checked when the analysis is reproduced.'))),
 r'(library(VGAM)
set.seed(81)
d <- data.frame(x = runif(300))
d$y <- rnbinom(300, mu = exp(1 + d$x), size = 2)
# Inspect the coefficient columns and term constraints before predicting.
fit <- vglm(y ~ x, negbinomial(), data = d)
coef(fit, matrix = TRUE)
constraints(fit)
eta <- predict(fit, type = "link")
colnames(eta)
# Undo both log links. Compare the recovered mean with response predictions.
mu <- exp(eta[, 1]); size <- exp(eta[, 2])
max(abs(mu - as.numeric(predict(fit, type = "response"))))
head(data.frame(mu, size, variance = mu + mu^2/size))
packageVersion("VGAM")
)', 'Does type = "response" always return every distribution parameter?',c('No; the family defines the returned response summary','Yes; it always returns the coefficient matrix','Yes; it is identical to type = "link"'),'For NB it normally returns the mean, whereas linked predictors can be inverted to recover both mean and size.'),
 families=course_lesson('Distribution families and count-model foundations','Choose a probability model for counts.',list(
  'A family specifies more than a mean'=rich(prose('The applications part of the book includes LM/GLM variants, discrete and continuous families, categorical responses, quantiles and extremes. The workshop emphasizes count distributions, so this route develops Poisson and NB before special-value modifications. Other families are documented extensions of the same VGLM machinery.')),
  'Write the Poisson and NB PMFs'=rich(math_block(r'(P_{\mathrm P}(Y=y)=\frac{e^{-\mu}\mu^y}{y!},\qquad y=0,1,2,\ldots)'),math_block(r'(P_{\mathrm{NB}}(Y=y)=\frac{\Gamma(y+\kappa)}{\Gamma(\kappa)\Gamma(y+1)}\left(\frac{\kappa}{\kappa+\mu}\right)^\kappa\left(\frac{\mu}{\kappa+\mu}\right)^y)'),prose('The Gamma function extends factorials so size need not be an integer. Both models can generate zero counts. A structural-zero mixture is an additional mechanism, not part of ordinary NB by definition.')),
  'Mean–variance relations and the Poisson limit'=rich(math_block(r'(\operatorname E(Y)=\mu,\qquad\operatorname{Var}_{\mathrm P}(Y)=\mu,\qquad\operatorname{Var}_{\mathrm{NB}}(Y)=\mu+\frac{\mu^2}{\kappa},\qquad\kappa\to\infty\Longrightarrow\mathrm{Poisson}(\mu))'),prose('Smaller positive NB size gives more variation at fixed mean. This statement is conditional on explanatory variables in regression. Mixing observations with different conditional means can increase raw variability even without residual overdispersion.')),
  'Use the mechanism to choose the next question'=rich(prose('NB may describe heterogeneous rates. A ZIP model can represent a separate structural-zero process. Truncation conditions on a restricted support. GAITD combines structured changes at selected values. None of these interpretations follows from a histogram alone: account for exposure, dependence, sampling and how values were recorded.'))),
 r'(mu <- 4; size <- 2
y <- 0:40
# Keep the mean fixed and compare the probabilities at y = 0 and in the tail.
p <- dpois(y, mu)
nb <- dnbinom(y, mu = mu, size = size)
matplot(y, cbind(p, nb), type = "b", pch = c(1, 16),
        xlab = "Count", ylab = "Probability")
rbind(Poisson = c(mean = mu, variance = mu, pzero = dpois(0, mu)),
      NB = c(mean = mu, variance = mu + mu^2/size,
             pzero = dnbinom(0, mu = mu, size = size)))
)', 'At fixed mean, what happens to ordinary NB as size becomes very large?',c('Its variance approaches the mean and it approaches Poisson','Its overdispersion increases without limit','It becomes a structural-zero mixture'),'The extra variance μ²/κ tends to zero.',help='negbinomial')
)

original_chapters$glm$sections <- c(list(
 'The LM is the starting point'=rich(prose('A linear model writes a continuous response as a systematic mean plus an error. Under independent Gaussian errors with constant variance, ordinary least squares estimates the regression coefficients. Generalized linear models retain a linear predictor but change the response distribution and connect the conditional mean through a link.'),math_block(r'(Y_i=\mathbf x_i^{\mathsf T}\boldsymbol\beta+\varepsilon_i,\qquad\varepsilon_i\overset{\mathrm{ind}}\sim N(0,\sigma^2),\qquad\widehat{\boldsymbol\beta}=\underset{\boldsymbol\beta}{\arg\min}\sum_i(y_i-\mathbf x_i^{\mathsf T}\boldsymbol\beta)^2)')),
 'The exponential-family foundation'=rich(math_block(r'(f(y_i;\vartheta_i,\phi)=\exp\!\left\{\frac{y_i\vartheta_i-b(\vartheta_i)}{a(\phi)}+c(y_i,\phi)\right\},\quad\mu_i=b'(\vartheta_i),\quad\operatorname{Var}(Y_i)=a(\phi)b''(\vartheta_i))'),prose('Here vartheta is the natural parameter, which need not equal the mean. The GLM link maps the mean to the predictor; a canonical link makes the predictor equal the natural parameter. VGLMs deliberately go beyond a single exponential-family mean predictor. You do not need to memorize b and c to begin; use this formula to see why distribution, link and variance are separate ingredients.'))),original_chapters$glm$sections)
original_chapters$smooth$sections[['Penalization and identifiability']] <- rich(
 math_block(r'(\ell_{\mathrm{pen}}=\ell-\frac12\sum_{j,k}\lambda_{jk}\int [f_{jk}''(u)]^2\,du)'),
 prose('This is the smoothing-spline form of a roughness penalty, one important construction rather than a universal formula for every smoother. The likelihood rewards fit while the penalty discourages curvature. Larger nonnegative penalty weights favor smoother functions. Smooth terms need centering or equivalent constraints to distinguish them from intercepts. The existing lab selects degrees of freedom directly; it does not estimate the penalty weights in this expression.'))
original_chapters$gaitd$sections[['The full combo PMF, built from the slide notation']] <- rich(
 prose('The workshop introduces seven mutually disjoint special sets: parametric and nonparametric alteration, inflation and deflation, plus truncation. Let A, I and D combine their two variants, and let T be the truncated set. To make the full formula readable, write a(y), i(y) and d(y) for their allocated probability masses, all nonnegative.'),
 math_block(r'(\mathcal S=\{A_{\mathrm P},A_{\mathrm{NP}},I_{\mathrm P},I_{\mathrm{NP}},D_{\mathrm P},D_{\mathrm{NP}},T\})'),
 math_block(r'(p(y)=\begin{cases}0,&y\in T,\\a(y),&y\in A,\\\Delta f(y)+i(y),&y\in I,\\\Delta f(y)-d(y),&y\in D,\\\Delta f(y),&y\notin A\cup I\cup D\cup T.\end{cases})'),
 math_block(r'(\alpha=\sum_{y\in A}a(y),\quad\varphi=\sum_{y\in I}i(y),\quad\psi=\sum_{y\in D}d(y),\qquad\Delta=\frac{1-\alpha-\varphi+\psi}{1-\sum_{y\in A}f(y)-\sum_{y\in T}f(y)})'),
 prose('The parent f is normalized on its support, and the denominator must be positive. Structured component masses are proportional to a chosen component PMF within its set; nonparametric masses are allocated separately. Normalization alone is insufficient: every resulting probability must remain nonnegative, especially at deflated values. Begin with the inflation experiment below, then use the workshop examples to investigate combined alterations, inflation, deflation and truncation.'))
original_chapters$boundary$sections[['Derive the logistic Wald turnover']] <- rich(
 prose('For an intercept-only binomial model, express the signed Wald statistic as a function of the estimated log odds. For a null log odds of zero, its derivative changes sign at the turning points.'),
 math_block(r'(p=\frac1{1+e^{-\eta}},\qquad z(\eta)=\eta\sqrt{np(1-p)}=\frac{\sqrt n\,\eta}{2\cosh(\eta/2)})'),
 math_block(r'(z'(\eta)=\frac{\sqrt n}{2\cosh(\eta/2)}\left[1-\frac\eta2\tanh(\eta/2)\right],\qquad z'(\eta)=0\Longrightarrow\eta\approx\pm2.399)'),
 prose('Beyond the positive turning point the signed Wald statistic decreases even as the estimate increases. The location does not depend on n in this example, though the height does. The result is specific to this model, link and null; do not use 2.399 as a universal threshold for all VGLMs.'))
original_chapters$boundary$sections[['Information centres and derivative landmarks']] <- rich(
 math_block(r'(\eta_{\mathrm{O\text{-}COPS}}=\underset\eta{\arg\max}\;j(\eta),\qquad\eta_{\mathrm{E\text{-}COPS}}=\underset\eta{\arg\max}\;i(\eta))'),
 prose('The workshop distinguishes observed and expected information centres when information is positive and suitably unimodal. Not every model has a finite unique centre. Coefficient-wise diagnostics require their own definitions and treatment of other coefficients; COPSD is not simply the ordinary Euclidean distance from a universal centre.'),
 math_block(r'(w_\nu[0]=\{\eta:\widetilde W^{(\nu)}(\eta;\eta_0)=0\},\qquad\Sigma(w_\nu^{\pm}[0];\eta_0)=\nu)'),
 prose('The workshop’s WSDM function maps successive derivative-root landmarks onto an ordered diagnostic scale under its stated conditions. This explains the name Wald statistic derivative measure. The displayed intercept-only experiment shows a first derivative root; it does not calculate a general WSDM or COPSD. Read the full assumptions and software notes before applying those diagnostics to other families.'))

# Stable identifiers keep content order independent of lab implementations.
all_lessons <- c(original_chapters,new_chapters)
course_order <- c('orientation','glm','likelihood','links','irls','constraints','design','inference','smooth','reducedrank','software','families','zip','vfl','gaitd','flation','boundary')
course_meta <- list(
 orientation=c('Introduction','Book ch. 1 · Framework and illustrative models','1','3:9','none'),
 glm=c('I · LM and GLM foundations','Book ch. 2 · LMs, GLM basics and diagnostics','1','3:5','none'),
 likelihood=c('I · LM and GLM foundations','Book §§2.3, 3.2 · Likelihood and estimation','1','14:15','likelihood'),
 links=c('II · VGLM theory','Book ch. 3 · Parameter links; VGAM Links help','1','4:9','none'),
 irls=c('II · VGLM theory','Book §3.2 · Iteratively reweighted least squares','1','14:15','irls'),
 constraints=c('II · VGLM theory','Book §3.3 · Constraints on component functions','1','6:6','none'),
 design=c('II · VGLM theory','Book §3.4 · The xij argument','1','6:6','none'),
 inference=c('II · VGLM theory','Book §§3.5–3.7 · Convergence, inference and diagnostics','1','14:15','none'),
 smooth=c('III · VGAMs and extensions','Book ch. 4 · Smoothing and VGAM estimation','1','7:8','smooth'),
 reducedrank=c('III · VGAMs and extensions','Book chs. 5–7 · Reduced rank and ordination overview','1','7:8','none'),
 software=c('IV · VGAM software','Book ch. 8 · Package use and family documentation','1','12:21','none'),
 families=c('V · Distribution applications','Book ch. 11 · Univariate discrete distributions','2','5:6','none'),
 zip=c('V · Distribution applications','Book ch. 17 · Zero-inflated, altered and positive counts','1','17:20','zip'),
 vfl=c('VI · Workshop extensions (2026)','Workshop session 2 · VFL; negbinomial help','2','3:10','vfl'),
 gaitd=c('VI · Workshop extensions (2026)','Workshop session 3 · GAITD; gaitdpoisson help','3','8:11','gaitd'),
 flation=c('VI · Workshop extensions (2026)','Workshop session 4 · Generally-flated regression','4','3:4','flation'),
 boundary=c('VI · Workshop extensions (2026)','Workshop session 5 · Parameter-space inference','5','14:36','boundary')
)
chapters <- lapply(seq_along(course_order),function(i){
 id<-course_order[i];x<-all_lessons[[id]];meta<-course_meta[[id]]
 x$id<-id;x$part<-meta[1];x$book_ref<-meta[2];x$source<-as.integer(meta[3]);x$slide_pages<-meta[4];x$lab<-meta[5]
 x$prerequisites<-if(i==1)'Basic R syntax and a little probability' else paste(vapply(all_lessons[course_order[max(1,i-2):(i-1)]],`[[`,character(1),'title'),collapse=' → ')
 x
})
chapter_index <- function(id) match(id,vapply(chapters,`[[`,character(1),'id'))
resources_id <- length(chapters)+1L
chapters[[1]]$title <- 'Learn regression with VGAM'
chapters[[1]]$subtitle <- 'Understand the models. Explore the mathematics. Put them to work in R.'
chapters[[1]]$objectives <- c('Connect regression questions to probability models','Find a path from foundations to practical applications')
chapters[[1]]$sections <- list(
 'A richer view of regression'=rich(intro_map()),
 'Who this course is for'=prose('Begin here if you know basic R and want to understand generalized linear models and their vector extensions. Familiarity with data frames, simple plots, means and probabilities is helpful. Each new idea introduces its notation before using it in a calculation. Readers with GLM experience can begin with parameter links and the VGLM framework.'),
 'Build understanding step by step'=prose('Start with linear and generalized linear models. Learn how links connect distribution parameters to predictors, how likelihood estimates their coefficients, and how constraints connect multiple predictors. Then explore smoothing, model diagnostics and real-data applications before studying VFL, GAITD and inference near parameter boundaries.'),
 'Learn by changing one thing at a time'=prose('Read the modelling question, follow the equations and try a small calculation. In an interactive experiment, change one parameter and explain what happens before moving another. Use the worked applications to inspect data, compare models and interpret the results. Download the R examples to reproduce and extend an analysis.'),
 'Explore the course'=rich(shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Part'),shiny::tags$th('Lessons'))),shiny::tags$tbody(lapply(unique(vapply(chapters,`[[`,character(1),'part')),function(part)shiny::tags$tr(shiny::tags$td(part),shiny::tags$td(paste(vapply(Filter(function(z)z$part==part,chapters),`[[`,character(1),'title'),collapse=' · ')))))))),
 'Continue learning'=rich(prose('Follow the chapters in order or choose an application and return to its prerequisites. References in each chapter connect the lesson to Thomas Yee’s VGAM book, package documentation and Auckland workshop materials.'),shiny::tags$button(type='button',class='btn btn-primary',`data-chapter`=2,'Start with GLMs →'))
)
chapters[[1]]$code <- ''
chapters[[1]]$question <- 'Why model more than the conditional mean?'
chapters[[1]]$choices <- c('Variability, category probabilities and zero processes can also depend on predictors','Every response must have several columns','A more complex model always fits new observations better')
chapters[[1]]$explanation <- 'The mean is one feature of a response distribution. VGLMs can connect other parameters to predictors, helping answer questions about variation, probabilities and distinct response processes.'
