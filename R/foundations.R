# Trusted, original mathematical teaching notes based on workshop pages 4–6 and 9.
math_block <- function(tex, label=NULL) {
  shiny::div(class='equation-block', if(!is.null(label)) shiny::div(class='equation-label',label),
             shiny::div(class='math-tex', `data-tex`=tex, `data-display`='true', tex))
}
math_inline <- function(tex) shiny::span(class='math-tex', `data-tex`=tex, `data-display`='false',tex)
render_lesson_section <- function(value) {
  if(is.character(value)) shiny::p(class='math-prose',value) else value
}

chapters[[2]]$sections[['2 · A systematic component']] <- shiny::tagList(
  shiny::p('For observation i, collect the explanatory variables in a vector. Its first entry is 1 so that the first coefficient is an intercept.'),
  math_block('\\mathbf{x}_i=(1,x_{i1},\\ldots,x_{iq})^{\\mathsf T},\\qquad \\eta_i=\\mathbf{x}_i^{\\mathsf T}\\boldsymbol\\beta=\\beta_0+\\sum_{k=1}^{q}\\beta_kx_{ik}'),
  shiny::p('The predictor is linear in the coefficients. A transformed covariate such as x squared can still enter a linear predictor. The predictor is a modelled quantity, not an observed response.'))
chapters[[2]]$sections[['3 · A link to the mean']] <- shiny::tagList(
  shiny::p('The link maps the conditional mean to the predictor scale. Its inverse takes a fitted predictor back to the mean scale.'),
  math_block('\\mu_i=\\operatorname{E}(Y_i\\mid\\mathbf{x}_i),\\qquad g(\\mu_i)=\\eta_i,\\qquad \\mu_i=g^{-1}(\\eta_i)'),
  math_block('\\underbrace{\\log\\mu_i}_{\\text{link scale}}=\\beta_0+\\beta_1x_i\\quad\\Longleftrightarrow\\quad\\underbrace{\\mu_i=\\exp(\\beta_0+\\beta_1x_i)}_{\\text{response-mean scale}}','Poisson GLM with log link'),
  shiny::p('A one-unit increase in x multiplies the expected count by exp(β₁). This models the logarithm of the mean; it does not mean taking logarithms of observed counts. Observed zeros are allowed.'))

chapters[[3]]$title <- 'Link functions: from GLM to VGLM'
chapters[[3]]$subtitle <- 'Predict on an unconstrained scale. Return to valid distribution parameters.'
chapters[[3]]$time <- '30 min'
chapters[[3]]$objectives <- c('Use forward and inverse links correctly','Explain one response with multiple parameter predictors','Translate the workshop notation into VGAM code')
chapters[[3]]$help <- 'Links'
chapters[[3]]$sections <- list(
  '1 · Know what each symbol represents'=shiny::tagList(
    shiny::p('The observation index is i. A covariate vector contains the intercept and explanatory variables. A distribution parameter might be a mean, a size, a standard deviation, or a probability. A coefficient is a fixed unknown regression weight; the distribution parameter may vary across observations because their covariates differ.'),
    math_block('Y_i\\mid\\mathbf{x}_i\\sim f(\\,\\cdot\\,;\\boldsymbol\\theta_i),\\qquad \\boldsymbol\\theta_i=(\\theta_{i1},\\ldots,\\theta_{iM})^{\\mathsf T}'),
    shiny::p('Here M is the number of linked parameters in the illustrated parameterization. The workshop uses a deliberately broader formulation: some families link functions of parameters, or have coupled links, rather than a simple one-to-one list. The examples below first use separate invertible links.')),
  '2 · A link is a change of parameter scale'=shiny::tagList(
    shiny::p('Probabilities must lie between zero and one, and rates and sizes must be positive. An unrestricted regression expression can be any real number. A suitable link connects these scales, while its inverse ensures valid parameter values.'),
    math_block('\\underbrace{\\theta_{ij}}_{\\text{parameter domain}}\\xrightarrow{\\quad g_j\\quad}\\underbrace{\\eta_{ij}}_{\\text{predictor scale}},\\qquad\\theta_{ij}=g_j^{-1}(\\eta_{ij})'),
    shiny::p('In VGAM, parameter links are normally strictly monotone and sufficiently differentiable for fitting. Increasing links preserve ordering; decreasing links reverse it. The common log and logit links cover the whole real predictor scale. Not every available link has that unrestricted range, so always check both domain and range.')),
  '3 · Choose the link by the parameter’s domain'=shiny::tagList(
    shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Parameter domain'),shiny::tags$th('Forward link'),shiny::tags$th('Inverse link'),shiny::tags$th('VGAM function'))),shiny::tags$tbody(
      shiny::tags$tr(shiny::tags$td(math_inline('\\theta\\in\\mathbb R')),shiny::tags$td(math_inline('g(\\theta)=\\theta')),shiny::tags$td(math_inline('g^{-1}(\\eta)=\\eta')),shiny::tags$td(shiny::tags$code('identitylink'))),
      shiny::tags$tr(shiny::tags$td(math_inline('\\theta>0')),shiny::tags$td(math_inline('g(\\theta)=\\log\\theta')),shiny::tags$td(math_inline('g^{-1}(\\eta)=e^\\eta')),shiny::tags$td(shiny::tags$code('loglink'))),
      shiny::tags$tr(shiny::tags$td(math_inline('0<\\theta<1')),shiny::tags$td(math_inline('g(\\theta)=\\log\\frac{\\theta}{1-\\theta}')),shiny::tags$td(math_inline('g^{-1}(\\eta)=\\frac{1}{1+e^{-\\eta}}')),shiny::tags$td(shiny::tags$code('logitlink'))),
      shiny::tags$tr(shiny::tags$td(math_inline('0<\\theta<1')),shiny::tags$td(math_inline('g(\\theta)=\\Phi^{-1}(\\theta)')),shiny::tags$td(math_inline('g^{-1}(\\eta)=\\Phi(\\eta)')),shiny::tags$td(shiny::tags$code('probitlink'))),
      shiny::tags$tr(shiny::tags$td(math_inline('0<\\theta<1')),shiny::tags$td(math_inline('g(\\theta)=\\log[-\\log(1-\\theta)]')),shiny::tags$td(math_inline('g^{-1}(\\eta)=1-e^{-e^\\eta}')),shiny::tags$td(shiny::tags$code('clogloglink')))
    ))),
    shiny::p('Phi is the standard normal cumulative distribution function. Logit, probit and complementary log-log are different probability links, not different response distributions. A probability parameter does not force a logit link; the choice affects the curve and coefficient interpretation.')),
  '4 · The VGLM has a vector of predictors'=shiny::tagList(
    shiny::p('A GLM usually links one conditional mean. A VGLM can link several distribution parameters, each with its own predictor and coefficient vector. Following the workshop, include a known offset when needed:'),
    math_block('g_j(\\theta_{ij})=\\eta_{ij}=\\omega_{ij}+\\mathbf{x}_i^{\\mathsf T}\\boldsymbol\\beta_j,\\qquad j=1,\\ldots,M'),
    math_block('\\boldsymbol\\eta_i=\\begin{pmatrix}g_1(\\theta_{i1})\\\\\\vdots\\\\g_M(\\theta_{iM})\\end{pmatrix}=\\boldsymbol\\omega_i+\\mathbf B^{\\mathsf T}\\mathbf{x}_i,\\qquad \\mathbf B=[\\boldsymbol\\beta_1\\;\\cdots\\;\\boldsymbol\\beta_M]'),
    shiny::p('With q explanatory variables plus an intercept, B has q + 1 rows and M columns. An offset has a known coefficient of one; for example, log exposure in a rate model. Here the same covariates are listed for each predictor, but constraints can suppress or share their effects. One response variable can require several predictors.')),
  '5 · NB: two positive parameters, two log links'=shiny::tagList(
    math_block('Y_i\\mid\\mathbf{x}_i\\sim\\operatorname{NB}(\\mu_i,\\kappa_i),\\qquad \\operatorname{Var}(Y_i\\mid\\mathbf{x}_i)=\\mu_i+\\frac{\\mu_i^2}{\\kappa_i}'),
    math_block('\\begin{aligned}\\eta_{i1}&=\\log\\mu_i=\\beta_{10}+\\beta_{11}x_i,&\\mu_i&=e^{\\eta_{i1}},\\\\\\eta_{i2}&=\\log\\kappa_i=\\beta_{20}+\\beta_{21}x_i,&\\kappa_i&=e^{\\eta_{i2}}.\\end{aligned}'),
    shiny::p('In negbinomial(), lmu = "loglink" and lsize = "loglink" choose the links. The default zero = "size" makes the size predictor intercept-only; set zero = NULL to let its slope vary. Exponentiating the first slope gives a mean ratio; exponentiating the second gives a size ratio. Since larger size reduces NB overdispersion at fixed mean, these ratios have different meanings.')),
  '6 · ZIP: one logit link and one log link'=shiny::tagList(
    math_block('\\begin{aligned}\\eta_{i1}&=\\operatorname{logit}(\\pi_i)=\\alpha_0+\\alpha_1x_i,&\\pi_i&=\\frac{1}{1+e^{-\\eta_{i1}}},\\\\\\eta_{i2}&=\\log\\lambda_i=\\beta_0+\\beta_1x_i,&\\lambda_i&=e^{\\eta_{i2}}.\\end{aligned}'),
    math_block('\\operatorname{E}(Y_i\\mid x_i)=(1-\\pi_i)\\lambda_i,\\qquad P(Y_i=0\\mid x_i)=\\pi_i+(1-\\pi_i)e^{-\\lambda_i}'),
    shiny::p('For zipoisson(), lpstr0 selects the structural-zero probability link, and llambda selects the Poisson-rate link. The first predictor is the logit of pstr0; the second is the log of lambda. The overall mean combines both parameters. Exponentiating a logit slope gives a structural-zero odds ratio, not a probability ratio or the mean response ratio.')),
  '7 · Distinguish three transformations'=shiny::tagList(
    shiny::p('A link transforms a modelled distribution parameter. A covariate transformation changes an input to the predictor. A response transformation changes the variable being modelled. These lead to different models:'),
    math_block('\\underbrace{\\log\\operatorname{E}(Y_i\\mid x_i)=\\beta_0+\\beta_1x_i}_{\\text{a log link}}\\qquad\\neq\\qquad\\underbrace{\\operatorname{E}(\\log Y_i\\mid x_i)=\\beta_0+\\beta_1x_i}_{\\text{a transformed response}}'),
    shiny::p('Also, the “family” in VGAM bundles the likelihood, parameterization, links, constraints and fitting details. Choosing a link alone does not specify a full model. Inverse links enforce individual parameter domains but may not enforce every joint probability constraint in a complex GAITD family.')),
  '8 · Read an actual fitted object'=shiny::tagList(
    shiny::p('coef(fit, matrix = TRUE) shows coefficients by predictor. predict(fit, type = "link") returns linked predictors. predict(fit, type = "response") returns the family-defined response summary—often a mean—not necessarily every parameter. Invert the correct predictor columns to recover individual parameters, after checking their labels and family defaults.'),
    shiny::p('For a ZIP fit, recover pstr0 with plogis() on the first column and lambda with exp() on the second. Their combination must agree with the predicted mean. The downloadable chapter example checks this identity numerically.'),
    shiny::p('Workshop references: Introduction slides, pages 4–5 (definition and NB), page 6 (constraints), and page 9 (parameter links). These notes use i explicitly for observations and reserve q for the number of non-intercept covariates.'))
)
chapters[[3]]$code <- r"(library(VGAM)
# Forward: parameter -> predictor. Inverse: predictor -> parameter.
loglink(4)
loglink(log(4), inverse = TRUE)
logitlink(0.2)
logitlink(qlogis(0.2), inverse = TRUE)

set.seed(123)
d <- data.frame(x = runif(600))
d$y <- rzipois(600, lambda = exp(1 + 2*d$x),
                  pstr0 = plogis(-1 - 2*d$x))
fit <- vglm(y ~ x,
  zipoisson(lpstr0 = "logitlink", llambda = "loglink"), data = d)
coef(fit, matrix = TRUE)
eta <- predict(fit, type = "link")
colnames(eta)
# Match each column name to its inverse link before computing the overall mean.
pi_hat <- plogis(eta[, 1])
lambda_hat <- exp(eta[, 2])
mean_hat <- (1 - pi_hat)*lambda_hat
max(abs(mean_hat - as.numeric(predict(fit, type = "response"))))
# NB with both linked parameters depending on covariates:
# vglm(y ~ x, negbinomial(lmu="loglink", lsize="loglink",
#                       zero=NULL), data=d)
)"
chapters[[3]]$question <- 'For ZIP with η₁ = −1 and η₂ = 1, how do you obtain the overall mean?'
chapters[[3]]$choices <- c('(1 − plogis(−1)) × exp(1)','exp(1) alone','logitlink(−1) × loglink(1)')
chapters[[3]]$answer <- 1L
chapters[[3]]$explanation <- 'Use inverse links first: π ≈ 0.269 and λ ≈ 2.718. The overall mean is (1 − π)λ ≈ 1.987. A forward link takes a parameter to the predictor scale.'

# Display the central equations in every mathematical chapter.
add_math_foundation <- function(index, ...) {
  chapters[[index]]$sections[['Mathematical foundation']] <<- shiny::tagList(...)
}
add_math_foundation(4,
  math_block('P(Y_i=y\\mid x_i)=\\begin{cases}\\pi_i+(1-\\pi_i)e^{-\\lambda_i},&y=0,\\\\(1-\\pi_i)\\dfrac{e^{-\\lambda_i}\\lambda_i^y}{y!},&y=1,2,\\ldots,\\end{cases}'),
  math_block('\\operatorname{E}(Y_i\\mid x_i)=(1-\\pi_i)\\lambda_i,\\qquad\\operatorname{Var}(Y_i\\mid x_i)=(1-\\pi_i)\\lambda_i(1+\\pi_i\\lambda_i)'),
  shiny::p('The first term in the zero probability comes from the structural-zero process; the second comes from an ordinary Poisson zero.'))
nb_constraint_table <- function() {
  choice <- function(assumption, H, family, extra = NULL) {
    tags$tr(tags$th(scope='row',assumption),
      tags$td(math_inline(paste0('\\begin{pmatrix}',H,'\\end{pmatrix}'))),
      tags$td(tags$code(family),if(!is.null(extra))tagList(tags$br(),tags$code(extra))))
  }
  tagList(
    p('For ',tags$code('vglm(y ~ x, family, data = d)'),', decide what can change with x. The rows of ',
      math_inline('H_x'),' follow the predictors ',math_inline('\\log\\mu'),' and ',math_inline('\\log\\kappa'),
      '. Both intercepts remain free.'),
    div(class='table-wrap',tags$table(class='learning-table',
      tags$thead(tags$tr(tags$th(scope='col','Assumption about x'),tags$th(scope='col',math_inline('H_x')),
        tags$th(scope='col','Arguments to vglm()'))),
      tags$tbody(
        choice('Mean changes, size stays constant (fit a)',r'(1\\0)','negbinomial()'),
        choice('Size changes, mean stays constant',r'(0\\1)','negbinomial(zero = 1)'),
        choice('Mean and size have separate slopes (fit b)',r'(1&0\\0&1)','negbinomial(zero = NULL)'),
        choice('Mean and size change by the same factor per unit of x',r'(1\\1)',
          'negbinomial(zero = NULL),','constraints = list("(Intercept)" = diag(2), x = matrix(c(1, 1), ncol = 1))')))),
    p('Suppose x is patient age. If average hospital stay increases with age, the variance can increase even with constant size because ',
      math_inline('\\operatorname{Var}(Y\\mid x)=\\mu+\\mu^2/\\kappa'),
      '. Try fit b if you expect x to change dispersion beyond this mean–variance relationship. Check the size slope and its standard error with ',
      tags$code('summary(b)'),' before interpreting the extra effect.'))
}
chapters[[5]]$sections[['A concrete example: negative binomial']] <- nb_constraint_table()
add_math_foundation(5,
  math_block('\\boldsymbol\\eta_i=\\boldsymbol\\omega_i+\\sum_{k=0}^{q}x_{ik}\\mathbf H_k\\boldsymbol\\gamma_k,\\qquad x_{i0}=1,\\quad\\mathbf H_k\\in\\mathbb R^{M\\times r_k}'),
  shiny::p('For term k, H has M rows, one for each predictor, and r free columns. The free coefficient vector has length r. Multiplication produces M contributions before the covariate value scales them.'),
  math_block('\\underbrace{\\begin{pmatrix}1&0\\\\0&1\\end{pmatrix}\\begin{pmatrix}a\\\\b\\end{pmatrix}}_{\\text{separate effects}}=\\begin{pmatrix}a\\\\b\\end{pmatrix},\\quad\\underbrace{\\begin{pmatrix}1\\\\1\\end{pmatrix}c}_{\\text{shared effect}}=\\begin{pmatrix}c\\\\c\\end{pmatrix},\\quad\\underbrace{\\begin{pmatrix}1\\\\0\\end{pmatrix}d}_{\\text{first predictor only}}=\\begin{pmatrix}d\\\\0\\end{pmatrix}'))
add_math_foundation(6,
  math_block('g_j(\\theta_{ij})=\\eta_{ij}=\\beta_{0j}+\\sum_{k=1}^{q} f_{jk}(x_{ik})'),
  shiny::p('The smooth functions change the systematic component. The link still connects that predictor to a distribution parameter, so the inverse link remains necessary.'))
add_math_foundation(7,
  math_block('\\operatorname{Var}(Y\\mid\\mathbf x)=\\mu+\\frac{\\mu^2}{\\kappa}=\\mu(1+\\delta),\\qquad\\delta=\\frac{\\mu}{\\kappa}'),
  math_block('\\log\\mu=\\mathbf x^{\\mathsf T}\\boldsymbol\\beta,\\quad\\log\\delta=\\mathbf z^{\\mathsf T}\\boldsymbol\\gamma,\\quad\\log\\kappa=\\mathbf x^{\\mathsf T}\\boldsymbol\\beta-\\mathbf z^{\\mathsf T}\\boldsymbol\\gamma'),
  math_block('\\begin{pmatrix}\\log\\mu\\\\\\log\\kappa\\end{pmatrix}=\\begin{pmatrix}1\\\\1\\end{pmatrix}\\mathbf x^{\\mathsf T}\\boldsymbol\\beta+\\begin{pmatrix}0\\\\-1\\end{pmatrix}\\mathbf z^{\\mathsf T}\\boldsymbol\\gamma'),
  shiny::p('This algebra connects the two log links to the workshop’s VFL constraint matrices. Separate mean and relative-dispersion effects emerge by constraining how terms enter the two original NB predictors.'))
add_math_foundation(8,
  math_block('p(y)=(1-\\omega)f(y)+\\omega g(y),\\qquad 0\\leq\\omega<1,\\qquad\\sum_{y\\in S}g(y)=1'),
  math_block('g_{\\mathrm{P}}(y)=\\frac{f_I(y;\\vartheta)}{\\sum_{s\\in S}f_I(s;\\vartheta)},\\quad y\\in S;\\qquad g_{\\mathrm{NP}}(s_j)=w_j,\\quad\\sum_j w_j=1'),
  shiny::p('The first formula is the inflation-only special case used in the lab. For structured inflation the relative masses share a parametric shape; for separately weighted inflation the weights are free subject to their probability constraints.'))
add_math_foundation(9,
  math_block('\\lambda=e^\\eta,\\qquad p_0=\\exp[-\\exp(\\eta-\\delta)]=\\exp[-\\lambda e^{-\\delta}]'),
  math_block('\\delta=0\\implies p_0=e^{-\\lambda},\\qquad\\operatorname{E}(Y)=\\frac{(1-p_0)\\lambda}{1-e^{-\\lambda}}'),
  shiny::p('Here delta is the generally-flated shift, not the extra-dispersion delta used in the VFL chapter. Reusing a symbol does not make the quantities interchangeable.'))
add_math_foundation(10,
  math_block('z_{\\mathrm W}=\\frac{\\widehat\\beta-\\beta_0}{\\widehat{\\operatorname{SE}}(\\widehat\\beta)},\\qquad D_{\\mathrm{LR}}=2[\\ell(\\widehat{\\boldsymbol\\beta}_{\\mathrm{full}})-\\ell(\\widehat{\\boldsymbol\\beta}_{\\mathrm{null}})]'),
  math_block('\\widehat\\beta=\\log\\frac{k}{n-k},\\qquad\\widehat{\\operatorname{SE}}(\\widehat\\beta)=\\sqrt{\\frac1k+\\frac1{n-k}},\\qquad 0<k<n'),
  math_block('\\boldsymbol\\beta^{(t+1)}=\\boldsymbol\\beta^{(t)}+\\mathcal I(\\boldsymbol\\beta^{(t)})^{-1}\\mathbf U(\\boldsymbol\\beta^{(t)})','Fisher scoring'),
  shiny::p('The score U is a derivative of log likelihood, and I is the expected information matrix. The update connects likelihood estimation to the workshop’s fitting algorithm; it does not guarantee a finite optimum or reliable Wald inference.'))

chapters[[3]]$sections[['9 · Links also matter for fitting']] <- shiny::tagList(
  shiny::p('The inverse-link derivative tells us how a small change in the predictor changes a parameter. It enters the chain rule used to build the score and information in Fisher scoring. For common increasing links:'),
  math_block('\\frac{d\\mu}{d\\eta}=e^\\eta=\\mu\\quad\\text{(log link)},\\qquad\\frac{dp}{d\\eta}=p(1-p)\\quad\\text{(logit link)}'),
  shiny::p('The logistic curve is steepest near probability one-half and flat near zero or one. Equal changes on the log-odds scale therefore produce different probability changes at different starting points. This helps explain both coefficient interpretation and numerical sensitivity near a boundary. The canonical log link for Poisson and canonical logit link for Bernoulli are useful special cases; a VGLM does not require every parameter to use a canonical link.'),
  shiny::tags$details(shiny::tags$summary('Two workshop extensions: a decreasing link and coupled probabilities'),
    shiny::p('The workshop also lists log-negative-log. Unlike complementary log-log, it decreases as the probability increases. Keep the two inverse formulas distinct when interpreting zero probabilities:'),
    math_block('\\begin{aligned}g_{\\mathrm{cloglog}}(p)&=\\log[-\\log(1-p)],&p&=1-e^{-e^\\eta},\\\\g_{\\mathrm{logneglog}}(p)&=\\log[-\\log p],&p&=e^{-e^\\eta}.\\end{aligned}'),
    shiny::p('For categorical probabilities, inverse links must also enforce a joint sum-to-one constraint. With category M + 1 as reference, the multilogit uses M predictors for M + 1 probabilities:'),
    math_block('\\eta_j=\\log\\frac{p_j}{p_{M+1}},\\qquad p_j=\\frac{e^{\\eta_j}}{1+\\sum_{r=1}^M e^{\\eta_r}},\\qquad p_{M+1}=\\frac{1}{1+\\sum_{r=1}^M e^{\\eta_r}}'),
    shiny::p('Applying separate logistic inverses would keep each probability between zero and one but would not make them sum to one. This is a coupled inverse map, unlike the separate NB and ZIP parameter links above.')))
