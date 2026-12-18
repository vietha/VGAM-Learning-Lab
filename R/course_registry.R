# Canonical course registry: content is indexed by stable IDs, never display position.
# New lesson definitions and experiment registration live here; legacy lessons are imported once.
build_course_registry <- function(existing) {
  extra <- list()
  extra[["r_basics"]] <- lesson("First Steps in Linear Regression with R", "Annual discoveries and a first fitted line", "25–35 min",
    c("Inspect the data", "Fit a line", "Interpret the prediction"),
    list(
      "Model and assumptions" = rich(
        prose('The built-in discoveries series in R gives a count for each year from 1860 to 1959. One row represents a year. The response is the count, and the predictor is time.'),
        prose('Start with a benchmark. The 100 years contain 310 discoveries, so predicting 3.1 for every year would ignore time completely. Can a straight line tell us something that one average misses?')),
      "Mathematical formulation" = rich(
        prose('Measure time in decades from 1900. This makes the equation easy to read. In 1900, x is 0. In 1910, x is 1. In 1890, x is −1.'),
        math_block(r"(x=\frac{\mathrm{year}-1900}{10},\qquad \widehat{y}=b_0+b_1x)"),
        prose('The hat marks a fitted value. The intercept b₀ gives the fitted mean in 1900. The slope b₁ tells us how much that mean changes in one decade. A negative slope describes a decline.'),
        prose('Many lines could cross this cloud of points. Least squares chooses the line with the smallest sum of squared vertical gaps. Squaring prevents positive and negative gaps from cancelling.')),
      "Application and interpretation" = rich(
        prose('In lm(count ~ x, data = d), the response goes on the left of ~ and the predictor on the right. R includes an intercept automatically. Save the fitted model as linear so you can ask it several questions.'),
        trend_code_ui('fit'),uiOutput('trend_coef'),
        prose('In summary(linear), find the Estimate column in the coefficients table. The (Intercept) row gives 3.257. The x row gives −0.165. You can retrieve just these numbers with coef(linear).'),
        prose('In words, the fitted mean falls by about 0.165 discoveries per decade. This is an average across the century. An individual year can still have many more discoveries than the preceding year.')),
      "Diagnostics and limitations" = rich(
        prose('Plot the residuals in year order. Positive residuals mean the line predicted too few discoveries. Negative residuals mean it predicted too many. Look for stretches of years on the same side of zero.'),
        trend_code_ui('residual'),plotOutput('trend_residuals',height='260px'),uiOutput('residual_periods'),
        prose('In 1860–1879 the line overpredicts by about 1.21 discoveries per year on average. In 1880–1899 it underpredicts by about 1.17. Such a reversal is a reason to investigate a changing trend. It cannot tell us whether the cause was scientific activity, recording practices or something else.'),
        prose('All fitted means here are positive, but a straight line can fall below zero. Counts cannot. A single slope also forces the same change in every decade.'))),
    trend_script('r_basics'), "What should be recorded before fitting?",
    c("The sampling unit, variable meanings and missing-data decisions","Only the number of columns","Only the final p-values"), 1L,
    "Here the sampling unit is a year. A recorded zero belongs in the analysis. A missing record needs investigation.", help="lm")
  extra[["r_basics"]]$help_package <- "stats"
  extra[["r_basics"]]$id <- "r_basics"
  extra[["r_basics"]]$part <- "I · Regression foundations"
  extra[["r_basics"]]$book_ref <- "Book ch. 2 · Linear models and regression in R"
  extra[["r_basics"]]$source <- NA_integer_
  extra[["r_basics"]]$slide_pages <- NULL
  extra[["r_basics"]]$lab <- "none"
  extra[["r_basics"]]$experiment <- NULL
  extra[["r_basics"]]$coverage <- "Interactive lesson"
  extra[["vglm_framework"]] <- lesson("The VGLM Framework", "One framework for several parameters and several response types.", "30–45 min",
    c("Explain the vglm framework", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("A GLM connects a conditional mean to one predictor. A VGLM connects M parameter functions to M predictors, with a common likelihood and a structured coefficient system. One response may require several parameters; several response columns may also be modelled jointly. The family determines how the response matrix is interpreted."),
      "Mathematical formulation" = math_block("\\eta_{ij}=g_j(\\boldsymbol\\theta_i)=\\sum_{k=1}^{p}x_{ik}\\boldsymbol h_{jk}^{\\mathsf T}\\boldsymbol\\gamma_k,\\quad j=1,\\ldots,M"),
      "Application and interpretation" = prose("For Poisson, M=1 and the link is log mean. For a normal location–scale model, M=2: identity mean and log standard deviation. For ZIP, distinguish structural-zero probability from the overall zero probability and from the response mean."),
      "Diagnostics and limitations" = prose("Check predictor ordering in each family help topic. predict(type=\"response\") returns a family-defined summary, not necessarily every distribution parameter. Recover parameters from documented links when necessary.")),
    "library(VGAM)\nhelp(\"vglm\", package = \"VGAM\")\n", "What does M count?", c("The linked predictors required by the family","Always the number of response columns","Always the number of covariates"), 1L, "The linked predictors required by the family. Check predictor ordering in each family help topic. predict(type=\"response\") returns a family-defined summary, not necessarily every distribution parameter. Recover parameters from documented links when necessary.", help="vglm")
  extra[["vglm_framework"]]$id <- "vglm_framework"
  extra[["vglm_framework"]]$part <- "II · Vector generalized linear models"
  extra[["vglm_framework"]]$book_ref <- "Book chs. 1, 3"
  extra[["vglm_framework"]]$source <- NA_integer_
  extra[["vglm_framework"]]$slide_pages <- NULL
  extra[["vglm_framework"]]$lab <- "none"
  extra[["vglm_framework"]]$experiment <- NULL
  extra[["vglm_framework"]]$coverage <- "Theory and reference"
  extra[["gam_foundations"]] <- lesson("Smoothing and Generalized Additive Models", "Represent nonlinear effects with basis functions and penalties.", "30–45 min",
    c("Explain smoothing and generalized additive models", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("A smooth represents an unknown function by weighted basis functions. A flexible basis alone can follow noise; a roughness penalty discourages unnecessary variation. The smoothing parameter controls the fit–roughness tradeoff, while basis dimension limits what shapes are representable."),
      "Mathematical formulation" = math_block("f(x)=\\sum_{k=1}^{K}b_k(x)\\alpha_k,\\qquad \\ell_p=\\ell-\\tfrac12\\lambda\\boldsymbol\\alpha^{\\mathsf T}\\mathbf S\\boldsymbol\\alpha"),
      "Application and interpretation" = prose("At small lambda, data fit dominates. At large lambda, penalized components shrink toward the penalty null space. Smooth terms are usually centered so the intercept remains identifiable. A smooth curve on the link scale becomes a different shape after the inverse link."),
      "Diagnostics and limitations" = prose("An additive predictor excludes interactions unless they are included explicitly. Extrapolation beyond observed covariates is especially sensitive to basis and boundary assumptions.")),
    "library(VGAM)\nhelp(\"sm.os\", package = \"VGAM\")\n", "What is the smoothing penalty for?", c("Discouraging unnecessary roughness","Forcing every response to its fitted value","Removing the need for a likelihood"), 1L, "Discouraging unnecessary roughness. An additive predictor excludes interactions unless they are included explicitly. Extrapolation beyond observed covariates is especially sensitive to basis and boundary assumptions.", help="sm.os")
  extra[["gam_foundations"]]$id <- "gam_foundations"
  extra[["gam_foundations"]]$part <- "I · Regression foundations"
  extra[["gam_foundations"]]$book_ref <- "Book §§2.4–2.5"
  extra[["gam_foundations"]]$source <- NA_integer_
  extra[["gam_foundations"]]$slide_pages <- NULL
  extra[["gam_foundations"]]$lab <- "none"
  extra[["gam_foundations"]]$experiment <- NULL
  extra[["gam_foundations"]]$coverage <- "Theory and reference"
  extra[["penalized"]] <- lesson("Penalized Vector Generalized Additive Models", "Compare backfitting, O-splines and P-splines on identical data.", "30–45 min",
    c("Explain penalized vector generalized additive models", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("VGAM distinguishes first-generation s() smooths using vector backfitting from second-generation sm.os() and sm.ps() smooths using penalized spline systems. O-splines approximate derivative-based roughness penalties; P-splines penalize coefficient differences. Automatic smoothing selection is a numerical procedure, not a guarantee of the best model."),
      "Mathematical formulation" = math_block("\\widehat{\\boldsymbol\\alpha}=\\arg\\max_{\\boldsymbol\\alpha}\\left\\{\\ell(\\boldsymbol\\alpha)-\\tfrac12\\sum_j\\lambda_j\\boldsymbol\\alpha^{\\mathsf T}\\mathbf S_j\\boldsymbol\\alpha\\right\\}"),
      "Application and interpretation" = prose("The lab fits Poisson counts with a known nonlinear mean. It reserves 150 of 500 observations for testing, fits on 350, and shows the generating mean only because this is simulation. Compare held-out log scores across the three methods using the same split."),
      "Diagnostics and limitations" = prose("The chosen degrees of freedom for s() and automatic smoothing parameters for penalized splines are different controls. The package cautions that automatic selection needs a reasonably large sample. One simulated split does not establish universal superiority.")),
    paste(readLines("www/examples/course/penalized.R",warn=FALSE),collapse="\n"), "Where should the test observations be used?", c("Only for evaluation after fitting and smoothing selection","For choosing every smoothing parameter","As extra training observations"), 1L, "Only for evaluation after fitting and smoothing selection. The chosen degrees of freedom for s() and automatic smoothing parameters for penalized splines are different controls. The package cautions that automatic selection needs a reasonably large sample. One simulated split does not establish universal superiority.", help="sm.os")
  extra[["penalized"]]$id <- "penalized"
  extra[["penalized"]]$part <- "III · Vector generalized additive models"
  extra[["penalized"]]$book_ref <- "Book ch. 4; current sm.os/sm.ps documentation"
  extra[["penalized"]]$source <- NA_integer_
  extra[["penalized"]]$slide_pages <- NULL
  extra[["penalized"]]$lab <- "none"
  extra[["penalized"]]$experiment <- "penalized"
  extra[["penalized"]]$coverage <- "Interactive analysis"
  extra[["rr_fit"]] <- lesson("Reduced-Rank VGLMs: Hunting Spiders", "Estimate shared environmental gradients from multiple count responses.", "30–45 min",
    c("Explain reduced-rank vglms: hunting spiders", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Reduced-rank regression estimates some constraint matrices instead of fixing them. A few latent variables summarize covariate combinations shared across response predictors. Rank R controls the dimension of that shared signal, not the number of observed species."),
      "Mathematical formulation" = math_block("\\boldsymbol\\nu_i=\\mathbf C^{\\mathsf T}\\mathbf x_{i2},\\qquad \\boldsymbol\\eta_i=\\mathbf B_1^{\\mathsf T}\\mathbf x_{i1}+\\mathbf A\\boldsymbol\\nu_i"),
      "Application and interpretation" = prose("The hspider data contain 28 sampled sites. Fit four spider count responses against six standardized habitat covariates. Compare rank 1 and rank 2 fits with a full-rank Poisson VGLM. The lab displays the first latent axis and each fitted species mean at observed sites."),
      "Diagnostics and limitations" = prose("Corner constraints identify a representation; sign, scale and rotations otherwise need conventions. Compare fitted values or coefficient products rather than raw latent signs. These are observational habitat associations; Poisson conditional independence and dispersion need checking.")),
    paste(readLines("www/examples/course/rr_fit.R",warn=FALSE),collapse="\n"), "What does lowering rank impose?", c("A lower-dimensional shared coefficient structure","Fewer observed sites","A guarantee of ecological causality"), 1L, "A lower-dimensional shared coefficient structure. Corner constraints identify a representation; sign, scale and rotations otherwise need conventions. Compare fitted values or coefficient products rather than raw latent signs. These are observational habitat associations; Poisson conditional independence and dispersion need checking.", help="rrvglm")
  extra[["rr_fit"]]$id <- "rr_fit"
  extra[["rr_fit"]]$part <- "IV · Reduced rank and ordination"
  extra[["rr_fit"]]$book_ref <- "Book ch. 5"
  extra[["rr_fit"]]$source <- NA_integer_
  extra[["rr_fit"]]$slide_pages <- NULL
  extra[["rr_fit"]]$lab <- "none"
  extra[["rr_fit"]]$experiment <- "rr_fit"
  extra[["rr_fit"]]$coverage <- "Interactive analysis"
  extra[["drr"]] <- lesson("Doubly Constrained Reduced-Rank VGLMs", "Structure both response loadings and environmental gradients.", "30–45 min",
    c("Explain doubly constrained reduced-rank vglms", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Ordinary reduced-rank regression estimates response loadings A and covariate weights C with identification constraints. Doubly constrained models add scientifically specified structure to both matrices. For example, separate latent axes might use different groups of explanatory variables."),
      "Mathematical formulation" = math_block("\\mathbf B=\\mathbf C\\mathbf A^{\\mathsf T},\\qquad \\mathbf a_r=\\mathbf H_{A,r}\\boldsymbol\\alpha_r,\\quad \\mathbf c_r=\\mathbf H_{C,r}\\boldsymbol\\zeta_r"),
      "Application and interpretation" = prose("Inspect H.A.thy and H.C in rrvglm.control before specifying a model. They constrain latent-factor matrices and are distinct from the fixed per-term constraints of vglm(). Start from a fitted ordinary RR-VGLM and define the hypothesized zero pattern explicitly."),
      "Diagnostics and limitations" = prose("Doubly constrained estimation requires separable structures and compatible corner constraints. The permitted zero patterns must preserve identification of the latent-factor matrices; arbitrary restrictions are not automatically admissible. The accompanying matrix example describes disjoint covariate subspaces.")),
    "library(VGAM)\nhelp(\"rrvglm\", package = \"VGAM\")\n", "What receives extra structure in a doubly constrained model?", c("Both latent-factor matrices","Only the observed response values","Only the row names"), 1L, "Both latent-factor matrices. Doubly constrained estimation requires separable structures and compatible corner constraints. The permitted zero patterns must preserve identification of the latent-factor matrices; arbitrary restrictions are not automatically admissible. The accompanying matrix example describes disjoint covariate subspaces.", help="rrvglm")
  extra[["drr"]]$id <- "drr"
  extra[["drr"]]$part <- "IV · Reduced rank and ordination"
  extra[["drr"]]$book_ref <- "Book ch. 5; rrvglm.control documentation"
  extra[["drr"]]$source <- NA_integer_
  extra[["drr"]]$slide_pages <- NULL
  extra[["drr"]]$lab <- "none"
  extra[["drr"]]$experiment <- NULL
  extra[["drr"]]$coverage <- "Theory and reference"
  extra[["rcim"]] <- lesson("Row–Column Interaction Models", "Separate table margins from low-dimensional association.", "30–45 min",
    c("Explain row–column interaction models", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("An RCIM models a matrix of responses using row effects, column effects and a reduced-rank interaction. For a Poisson table, rank zero represents a multiplicative mean with no row–column association beyond the margins; positive rank adds structured association."),
      "Mathematical formulation" = math_block("\\log\\mu_{ij}=\\alpha+\\rho_i+\\kappa_j+\\sum_{r=1}^{R}u_{ir}v_{jr}"),
      "Application and interpretation" = prose("Use the auuc undergraduate enrolment table with its original row and column labels. Compare rank zero and rank one or two. Inspect observed and fitted cell counts and raw residual patterns rather than reading a latent score as a direct percentage change."),
      "Diagnostics and limitations" = prose("Table sampling may condition on totals; inferential interpretation must match that design. RCIM family support and predictor ordering differ across distributions. A better training likelihood alone is not justification for more interaction dimensions.")),
    paste(readLines("www/examples/course/rcim.R",warn=FALSE),collapse="\n"), "What does rank zero omit?", c("The row–column interaction term","All row effects","All column effects"), 1L, "The row–column interaction term. Table sampling may condition on totals; inferential interpretation must match that design. RCIM family support and predictor ordering differ across distributions. A better training likelihood alone is not justification for more interaction dimensions.", help="rcim")
  extra[["rcim"]]$id <- "rcim"
  extra[["rcim"]]$part <- "IV · Reduced rank and ordination"
  extra[["rcim"]]$book_ref <- "Book §1.3.6; rcim documentation"
  extra[["rcim"]]$source <- NA_integer_
  extra[["rcim"]]$slide_pages <- NULL
  extra[["rcim"]]$lab <- "none"
  extra[["rcim"]]$experiment <- "rcim"
  extra[["rcim"]]$coverage <- "Interactive analysis"
  extra[["cqo"]] <- lesson("Constrained Quadratic Ordination", "Model species responses with quadratic latent predictors.", "30–45 min",
    c("Explain constrained quadratic ordination", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Constrained quadratic ordination obtains site scores from environmental covariates and uses quadratic functions along those scores. A negative quadratic coefficient under a log link yields a unimodal response, with an optimum and a tolerance. A nonnegative coefficient does not describe a finite interior maximum."),
      "Mathematical formulation" = math_block("\\nu_i=\\mathbf c^{\\mathsf T}\\mathbf x_i,\\qquad \\log\\mu_{ij}=a_j+b_j\\nu_i+d_j\\nu_i^2,\\quad d_j<0\\Rightarrow \\nu_j^*=-b_j/(2d_j)"),
      "Application and interpretation" = prose("Fit four hspider count responses using six standardized habitat covariates and an equal-tolerance rank-one model. Plot fitted means against the estimated gradient, then inspect residuals. Multiple starting points let the optimizer seek a better solution."),
      "Diagnostics and limitations" = prose("CQO supports a restricted set of families, not every vglm family. Optima outside the observed gradient are extrapolations. More starts reduce local optimum risk but do not prove a global maximum. The selected four species are a teaching subset.")),
    paste(readLines("www/examples/course/cqo.R",warn=FALSE),collapse="\n"), "When is the log-quadratic response unimodal with an interior maximum?", c("When its quadratic coefficient is negative","Whenever the coefficient is positive","For every quadratic function"), 1L, "When its quadratic coefficient is negative. CQO supports a restricted set of families, not every vglm family. Optima outside the observed gradient are extrapolations. More starts reduce local optimum risk but do not prove a global maximum. The selected four species are a teaching subset.", help="cqo")
  extra[["cqo"]]$id <- "cqo"
  extra[["cqo"]]$part <- "IV · Reduced rank and ordination"
  extra[["cqo"]]$book_ref <- "Book ch. 6"
  extra[["cqo"]]$source <- NA_integer_
  extra[["cqo"]]$slide_pages <- NULL
  extra[["cqo"]]$lab <- "none"
  extra[["cqo"]]$experiment <- "cqo"
  extra[["cqo"]]$coverage <- "Interactive analysis"
  extra[["cao"]] <- lesson("Constrained Additive Ordination", "Estimate flexible species responses along a shared gradient.", "30–45 min",
    c("Explain constrained additive ordination", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Constrained additive ordination retains covariate-derived latent axes but replaces the quadratic response function with a smooth. It can represent asymmetric or more complex response shapes. It is a reduced-rank VGAM application with its own fitting restrictions."),
      "Mathematical formulation" = math_block("\\nu_i=\\mathbf c^{\\mathsf T}\\mathbf x_i,\\qquad g_j(\\mu_{ij})=\\alpha_j+f_j(\\nu_i)"),
      "Application and interpretation" = prose("Use the same hspider responses and habitat covariates as CQO. The lab fixes smooth degrees of freedom at 2.5 and varies the number of starts. Inspect fitted curves, gradient ordering and observed/fitted counts. Reproduce each analysis with the exact downloaded script."),
      "Diagnostics and limitations" = prose("Smoothness is a modelling choice. A flexible curve need not be unimodal, and visual peaks need not be stable. Compare common responses and assumptions across models, and avoid interpreting arbitrary axis orientation substantively.")),
    paste(readLines("www/examples/course/cao.R",warn=FALSE),collapse="\n"), "What changes from CQO to CAO?", c("Quadratic response curves become smooth response functions","Environmental covariates disappear","The responses must become Gaussian"), 1L, "Quadratic response curves become smooth response functions. Smoothness is a modelling choice. A flexible curve need not be unimodal, and visual peaks need not be stable. Compare common responses and assumptions across models, and avoid interpreting arbitrary axis orientation substantively.", help="cao")
  extra[["cao"]]$id <- "cao"
  extra[["cao"]]$part <- "IV · Reduced rank and ordination"
  extra[["cao"]]$book_ref <- "Book ch. 7"
  extra[["cao"]]$source <- NA_integer_
  extra[["cao"]]$slide_pages <- NULL
  extra[["cao"]]$lab <- "none"
  extra[["cao"]]$experiment <- "cao"
  extra[["cao"]]$coverage <- "Interactive analysis"
  extra[["location_scale"]] <- lesson("Normal Location–Scale Regression", "Let both the mean and conditional variability change.", "30–45 min",
    c("Explain normal location–scale regression", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("A normal model has a location and a positive standard deviation. Modelling both allows heteroscedasticity conditional on covariates. The mean predictor describes expected response; the log-SD predictor describes multiplicative changes in residual spread."),
      "Mathematical formulation" = math_block("Y_i\\mid x_i\\sim N(\\mu_i,\\sigma_i^2),\\quad \\mu_i=\\beta_0+\\beta_1x_i,\\quad\\log\\sigma_i=\\gamma_0+\\gamma_1x_i"),
      "Application and interpretation" = prose("The cars data record speed and stopping distance for 50 observations. Compare uninormal(zero=NULL), which lets both parameters vary, with zero=2, which fixes the second predictor to an intercept. Inspect coefficient matrices to separate mean and scale slopes."),
      "Diagnostics and limitations" = prose("A normal model allows negative stopping distances. These historical data illustrate a modelling workflow, not a validated braking model. Residual asymmetry or extreme observations can undermine the normal assumption.")),
    paste(readLines("www/examples/course/location_scale.R",warn=FALSE),collapse="\n"), "What does exp(gamma1) describe?", c("The SD multiplier for a one-unit increase in x","The mean response itself","The variance increase in response units"), 1L, "The SD multiplier for a one-unit increase in x. A normal model allows negative stopping distances. These historical data illustrate a modelling workflow, not a validated braking model. Residual asymmetry or extreme observations can undermine the normal assumption.", help="uninormal")
  extra[["location_scale"]]$id <- "location_scale"
  extra[["location_scale"]]$part <- "V · Distribution applications"
  extra[["location_scale"]]$book_ref <- "Book chs. 3, 10"
  extra[["location_scale"]]$source <- NA_integer_
  extra[["location_scale"]]$slide_pages <- NULL
  extra[["location_scale"]]$lab <- "none"
  extra[["location_scale"]]$experiment <- "location_scale"
  extra[["location_scale"]]$coverage <- "Interactive analysis"
  extra[["continuous"]] <- lesson("Univariate Continuous Distributions", "Choose support and interpret location, scale and shape.", "30–45 min",
    c("Explain univariate continuous distributions", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Continuous families differ in support, skewness, tail weight and parameterization. Location, scale and shape need not equal mean, standard deviation and skewness. A gamma model uses positive support and can represent right-skewed responses."),
      "Mathematical formulation" = math_block("Y_i\\sim\\operatorname{Gamma}(k_i,\\text{scale}=\\mu_i/k_i),\\quad E(Y_i)=\\mu_i,\\quad\\operatorname{Var}(Y_i)=\\mu_i^2/k_i"),
      "Application and interpretation" = prose("Fit gamma2 to timber volume in the trees dataset using log girth as a predictor. There are 31 black cherry trees; Volume and Girth have different units. gamma2 models a mean and shape, with constant shape by default. Compare predicted volumes inside the observed girth range."),
      "Diagnostics and limitations" = prose("Logging a covariate is different from using a log link and from logging the response. Check residual patterns and the plausibility of variance proportional to squared mean. A Gamma distribution cannot represent exact zero volumes.")),
    paste(readLines("www/examples/course/continuous.R",warn=FALSE),collapse="\n"), "Which responses are suitable for a Gamma model?", c("Strictly positive continuous measurements","Arbitrary negative measurements","Unordered category labels"), 1L, "Strictly positive continuous measurements. Logging a covariate is different from using a log link and from logging the response. Check residual patterns and the plausibility of variance proportional to squared mean. A Gamma distribution cannot represent exact zero volumes.", help="gamma2")
  extra[["continuous"]]$id <- "continuous"
  extra[["continuous"]]$part <- "V · Distribution applications"
  extra[["continuous"]]$book_ref <- "Book ch. 12"
  extra[["continuous"]]$source <- NA_integer_
  extra[["continuous"]]$slide_pages <- NULL
  extra[["continuous"]]$lab <- "none"
  extra[["continuous"]]$experiment <- "continuous"
  extra[["continuous"]]$coverage <- "Interactive analysis"
  extra[["bivariate"]] <- lesson("Bivariate Continuous Distributions", "Model marginal scales and dependence together.", "30–45 min",
    c("Explain bivariate continuous distributions", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("A bivariate normal model specifies two means, two positive standard deviations and a correlation strictly between minus one and one. Dependence affects joint uncertainty and the probability of simultaneous extreme observations. Two marginal regressions alone do not estimate this correlation."),
      "Mathematical formulation" = math_block("\\boldsymbol\\Sigma=\\begin{pmatrix}\\sigma_1^2&\\rho\\sigma_1\\sigma_2\\\\\\rho\\sigma_1\\sigma_2&\\sigma_2^2\\end{pmatrix},\\qquad |\\rho|<1"),
      "Application and interpretation" = prose("Fit binormal to sepal length and width for the 50 setosa flowers in iris. Inspect Coef() for parameter estimates and coef(matrix=TRUE) for linked predictors. The intercept-only fitted response contains the two means; it does not expose every fitted parameter."),
      "Diagnostics and limitations" = prose("A correlation describes linear dependence under this model and does not imply causation. General bivariate families and copulas use different dependence structures. The broader family catalogue links to their documentation.")),
    paste(readLines("www/examples/course/bivariate.R",warn=FALSE),collapse="\n"), "Which parameter captures dependence here?", c("The correlation rho","Only the first mean","Only the sample size"), 1L, "The correlation rho. A correlation describes linear dependence under this model and does not imply causation. General bivariate families and copulas use different dependence structures. The broader family catalogue links to their documentation.", help="binormal")
  extra[["bivariate"]]$id <- "bivariate"
  extra[["bivariate"]]$part <- "V · Distribution applications"
  extra[["bivariate"]]$book_ref <- "Book ch. 13"
  extra[["bivariate"]]$source <- NA_integer_
  extra[["bivariate"]]$slide_pages <- NULL
  extra[["bivariate"]]$lab <- "none"
  extra[["bivariate"]]$experiment <- "bivariate"
  extra[["bivariate"]]$coverage <- "Interactive analysis"
  extra[["nominal"]] <- lesson("Multinomial Regression", "Compare categories through linked probability ratios.", "30–45 min",
    c("Explain multinomial regression", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("For K unordered categories choose a reference and model K−1 log probability ratios. Probabilities must remain positive and sum to one. A change of reference changes coefficients but leaves fitted probabilities unchanged when the same model is represented."),
      "Mathematical formulation" = math_block("\\eta_{ik}=\\log(p_{ik}/p_{iK}),\\quad p_{ik}=\\frac{e^{\\eta_{ik}}}{1+\\sum_{h<K}e^{\\eta_{ih}}},\\quad p_{iK}=\\frac1{1+\\sum_{h<K}e^{\\eta_{ih}}}"),
      "Application and interpretation" = prose("Use all 150 iris flowers and predict species from sepal length alone, with setosa as reference. Adding width to this small example gives nearly separated groups and unstable coefficient estimates. Inspect the probability matrix, row sums and observed category indicators. Compare this unconstrained category model with the ordered response assumptions in the pneumoconiosis chapter."),
      "Diagnostics and limitations" = prose("Training classification accuracy is optimistic. Near separation can cause very large coefficients even when fitted probabilities look reasonable. Do not interpret separate category probabilities as independent binomial fits.")),
    paste(readLines("www/examples/course/nominal.R",warn=FALSE),collapse="\n"), "What is unchanged by an equivalent reference-category recoding?", c("The fitted category probabilities","Every coefficient value","The printed reference label"), 1L, "The fitted category probabilities. Training classification accuracy is optimistic. Near separation can cause very large coefficients even when fitted probabilities look reasonable. Do not interpret separate category probabilities as independent binomial fits.", help="multinomial")
  extra[["nominal"]]$id <- "nominal"
  extra[["nominal"]]$part <- "V · Distribution applications"
  extra[["nominal"]]$book_ref <- "Book ch. 14"
  extra[["nominal"]]$source <- NA_integer_
  extra[["nominal"]]$slide_pages <- NULL
  extra[["nominal"]]$lab <- "none"
  extra[["nominal"]]$experiment <- "nominal"
  extra[["nominal"]]$coverage <- "Interactive analysis"
  extra[["quantiles"]] <- lesson("Quantile Regression", "Estimate conditional percentiles rather than conditional means.", "30–45 min",
    c("Explain conditional quantiles", "Connect check loss to the working likelihood", "Interpret warnings and limitations"),
    list("Model and assumptions" = prose("The tau quantile minimizes expected check loss. Unlike least squares, its target is a conditional percentile. An asymmetric Laplace working likelihood connects this loss to maximum likelihood software, but a quantile restriction alone does not establish the full likelihood model."),
      "Mathematical formulation" = math_block("\\widehat{\\boldsymbol\\beta}_{\\tau}=\\arg\\min_{\\boldsymbol\\beta}\\sum_i\\rho_\\tau(y_i-\\mathbf x_i^{\\mathsf T}\\boldsymbol\\beta),\\qquad \\rho_\\tau(u)=u\\{\\tau-\\mathbf1(u<0)\\}"),
      "Application and interpretation" = prose("Fit cars stopping distance at tau=0.25, 0.5 or 0.75. The asymmetric Laplace family is supplied by VGAMdata in the tested environment. Inspect how the fitted line changes and how many observations lie below it; ties and finite samples can change that fraction. Compare the fitted check loss with the minimum over all lines through two observations at distinct speeds. A small gap supports the fitted line for this example. It does not establish reliable standard errors. At low speeds the lower quantile can even predict a negative distance, a limitation of this linear specification."),
      "Diagnostics and limitations" = prose("Separately estimated quantiles may cross. Likelihood-based standard errors depend on stronger assumptions than the quantile restriction. The median is not generally equal to the mean.")),
    paste(readLines("www/examples/course/quantiles.R",warn=FALSE),collapse="\n"),
    "What does tau=0.5 target?", c("The conditional median","Always the conditional mean","The conditional variance"), 1L, "The conditional median. Separately estimated quantiles may cross. Likelihood-based standard errors depend on stronger assumptions than the quantile restriction. The median is not generally equal to the mean.", help="alaplace1")
  extra[["quantiles"]]$id <- "quantiles"
  extra[["quantiles"]]$part <- "V · Distribution applications"
  extra[["quantiles"]]$book_ref <- "Book ch. 15; VGAMdata alaplace1"
  extra[["quantiles"]]$source <- NA_integer_
  extra[["quantiles"]]$slide_pages <- NULL
  extra[["quantiles"]]$lab <- "none"
  extra[["quantiles"]]$experiment <- "quantiles"
  extra[["quantiles"]]$coverage <- "Interactive analysis"
  extra[["expectiles"]] <- lesson("Expectile Regression", "Use asymmetric squared loss to explore distributional position.", "30–45 min",
    c("Explain expectile regression", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("An expectile minimizes asymmetric squared deviations. Unlike quantiles, it responds to the magnitude of residuals, making tails influential. Symmetric squared loss targets the mean. VGAM amlnormal uses a weight ratio rather than a percentile probability."),
      "Mathematical formulation" = math_block("e_\\tau=\\arg\\min_a E\\!\\left[|\\tau-\\mathbf1(Y<a)|(Y-a)^2\\right]"),
      "Application and interpretation" = prose("Fit cars stopping distance with amlnormal weights 0.1, 1 and 10. The symmetric weight of 1 targets the mean under squared loss. Inspect the fitted line and residuals. Do not label a weight of 0.1 as the tenth percentile."),
      "Diagnostics and limitations" = prose("Expectiles and quantiles generally differ, and an expectile weight has no distribution-free percentile interpretation. Large observations influence squared loss more strongly than absolute/check loss.")),
    paste(readLines("www/examples/course/expectiles.R",warn=FALSE),collapse="\n"), "What does the symmetric amlnormal weight target?", c("A conditional mean under squared loss","A fixed tail percentile","The minimum observed value"), 1L, "A conditional mean under squared loss. Expectiles and quantiles generally differ, and an expectile weight has no distribution-free percentile interpretation. Large observations influence squared loss more strongly than absolute/check loss.", help="amlnormal")
  extra[["expectiles"]]$id <- "expectiles"
  extra[["expectiles"]]$part <- "V · Distribution applications"
  extra[["expectiles"]]$book_ref <- "Book ch. 15"
  extra[["expectiles"]]$source <- NA_integer_
  extra[["expectiles"]]$slide_pages <- NULL
  extra[["expectiles"]]$lab <- "none"
  extra[["expectiles"]]$experiment <- "expectiles"
  extra[["expectiles"]]$coverage <- "Interactive analysis"
  extra[["extremes"]] <- lesson("Extreme-Value Models", "Model block maxima and understand tail extrapolation.", "30–45 min",
    c("Explain extreme-value models", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("The generalized extreme-value family describes limiting distributions of suitably normalized block maxima. Its location, positive scale and shape govern central position, spread and tail behavior. The support restriction depends jointly on the parameters and the observation."),
      "Mathematical formulation" = math_block("G(y)=\\exp\\left[-\\left\\{1+\\xi\\frac{y-\\mu}{\\sigma}\\right\\}^{-1/\\xi}\\right],\\quad 1+\\xi(y-\\mu)/\\sigma>0,\\quad\\sigma>0"),
      "Application and interpretation" = prose("Fit an intercept-only gevff model to Oxford annual maximum temperatures in oxtemp. Inspect Coef() for the parameterization and use rlplot() in R for return levels. A T-year return level is a quantile with non-exceedance probability 1−1/T under a stationary annual-block model."),
      "Diagnostics and limitations" = prose("Annual maxima discard within-year information. Nonstationarity, dependence and uncertain shape estimates complicate return periods. Support violations or boundary estimates need investigation; extrapolated tail levels can be highly uncertain.")),
    paste(readLines("www/examples/course/extremes.R",warn=FALSE),collapse="\n"), "What is a stationary T-year return level?", c("A level with annual exceedance probability 1/T","A level guaranteed to occur every T years","The maximum of the observed sample"), 1L, "A level with annual exceedance probability 1/T. Annual maxima discard within-year information. Nonstationarity, dependence and uncertain shape estimates complicate return periods. Support violations or boundary estimates need investigation; extrapolated tail levels can be highly uncertain.", help="gev")
  extra[["extremes"]]$id <- "extremes"
  extra[["extremes"]]$part <- "V · Distribution applications"
  extra[["extremes"]]$book_ref <- "Book ch. 16"
  extra[["extremes"]]$source <- NA_integer_
  extra[["extremes"]]$slide_pages <- NULL
  extra[["extremes"]]$lab <- "none"
  extra[["extremes"]]$experiment <- "extremes"
  extra[["extremes"]]$coverage <- "Interactive analysis"
  extra[["censored"]] <- lesson("Censoring and Truncation", "Write likelihood contributions for what was actually observed.", "30–45 min",
    c("Explain censoring and truncation", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Censoring retains a unit but reveals only a bound on its response. Truncation excludes a unit outside the sampling window. A likelihood must represent the observation mechanism. For left censoring, the contribution is a probability for censored observations and a density for exact observations."),
      "Mathematical formulation" = math_block("L_i=\\begin{cases}F(L_i;\\boldsymbol\\theta_i),&Y_i\\le L_i\\text{ is censored},\\\\f(y_i;\\boldsymbol\\theta_i),&y_i>L_i\\text{ observed exactly}.\\end{cases}"),
      "Application and interpretation" = prose("The Tobit simulation generates a normal latent response then reports zero for negative values. Fit tobit(Lower=0) and compare its latent mean slope with OLS on observed values. The generated latent variable is visible only to explain the simulation; it is unavailable in a real censored dataset."),
      "Diagnostics and limitations" = prose("Tobit assumptions include normal latent errors and the specified censoring rule. Its latent mean is not automatically the mean of the observed censored response. Censoring that depends on unmodelled outcomes requires additional assumptions.")),
    paste(readLines("www/examples/course/censored.R",warn=FALSE),collapse="\n"), "What happens to a censored unit?", c("It remains observed with a bound on its response","It is always removed from the sample","Its exact latent value is known"), 1L, "It remains observed with a bound on its response. Tobit assumptions include normal latent errors and the specified censoring rule. Its latent mean is not automatically the mean of the observed censored response. Censoring that depends on unmodelled outcomes requires additional assumptions.", help="tobit")
  extra[["censored"]]$id <- "censored"
  extra[["censored"]]$part <- "V · Distribution applications"
  extra[["censored"]]$book_ref <- "Book ch. 10 and family documentation"
  extra[["censored"]]$source <- NA_integer_
  extra[["censored"]]$slide_pages <- NULL
  extra[["censored"]]$lab <- "none"
  extra[["censored"]]$experiment <- "censored"
  extra[["censored"]]$coverage <- "Interactive analysis"
  extra[["capture"]] <- lesson("Positive Counts and Capture–Recapture", "Estimate an unseen zero class under explicit sampling assumptions.", "30–45 min",
    c("Explain positive counts and capture–recapture", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("In encounter-count studies, individuals with no encounters are absent. A positive Poisson likelihood conditions on at least one encounter. Once the encounter rate is estimated, the probability of being observed connects the observed sample size to population size."),
      "Mathematical formulation" = math_block("P(Y=y\\mid Y>0)=\\frac{e^{-\\lambda}\\lambda^y/y!}{1-e^{-\\lambda}},\\quad y\\ge1,\\qquad \\widehat N=\\frac{n_{\\rm observed}}{1-e^{-\\widehat\\lambda}}"),
      "Application and interpretation" = prose("The lab generates a closed population of 1,000 individuals, discards the zero encounter counts, and fits pospoisson to those observed. Change the encounter rate to see how the unseen class changes. The population estimate is a plug-in illustration, not an interval estimate."),
      "Diagnostics and limitations" = prose("Equal catchability, independent encounter processes and population closure are strong assumptions. Heterogeneity can produce serious underestimation. Individual encounter histories require other capture–recapture models; this positive-count example does not cover all designs.")),
    paste(readLines("www/examples/course/capture.R",warn=FALSE),collapse="\n"), "Why is an ordinary Poisson fit to observed positive counts inappropriate?", c("The sampling process excludes the zero class","Poisson probabilities never include zero","There are no count responses"), 1L, "The sampling process excludes the zero class. Equal catchability, independent encounter processes and population closure are strong assumptions. Heterogeneity can produce serious underestimation. Individual encounter histories require other capture–recapture models; this positive-count example does not cover all designs.", help="pospoisson")
  extra[["capture"]]$id <- "capture"
  extra[["capture"]]$part <- "V · Distribution applications"
  extra[["capture"]]$book_ref <- "Book ch. 17 · Positive counts and conditional sampling"
  extra[["capture"]]$source <- NA_integer_
  extra[["capture"]]$slide_pages <- NULL
  extra[["capture"]]$lab <- "none"
  extra[["capture"]]$experiment <- "capture"
  extra[["capture"]]$coverage <- "Interactive analysis"
  extra[["validation"]] <- lesson("Model Assessment and Predictive Validation", "Separate fit, assumptions and predictive performance.", "30–45 min",
    c("Explain model assessment and predictive validation", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("Likelihood and residuals describe different aspects of a fitted model. AIC compares fitted likelihood with a complexity penalty under its conditions; held-out proper scores assess predictions on observations not used for fitting. Neither establishes that a scientific interpretation is causal."),
      "Mathematical formulation" = math_block("\\operatorname{AIC}=-2\\ell(\\widehat{\\boldsymbol\\beta})+2k,\\qquad \\overline s_{\\rm test}=\\frac1{n_{\\rm test}}\\sum_i\\log\\widehat p(y_i\\mid x_i)"),
      "Application and interpretation" = prose("The warpbreaks analysis splits within wool–tension groups, fitting Poisson and NB models on 36 rows and evaluating the remaining 18. The NB score uses both mean and size. Larger mean log score is better. Inspect fitted residuals and compare with the original full-data descriptive analysis."),
      "Diagnostics and limitations" = prose("A single small split has substantial uncertainty. Dependent observations require grouped or time-respecting splits. Do not compare AIC across different response transformations, incompatible likelihood constants or different observation sets without adjustment.")),
    paste(readLines("www/examples/course/validation.R",warn=FALSE),collapse="\n"), "What makes a test-set score a validation measure?", c("Those observations were excluded from fitting and selection","It is computed on the training rows","It is always larger than zero"), 1L, "Those observations were excluded from fitting and selection. A single small split has substantial uncertainty. Dependent observations require grouped or time-respecting splits. Do not compare AIC across different response transformations, incompatible likelihood constants or different observation sets without adjustment.", help="negbinomial")
  extra[["validation"]]$id <- "validation"
  extra[["validation"]]$part <- "VIII · Modelling practice and reference"
  extra[["validation"]]$book_ref <- "Book §§3.7 and 9.3 · Residual diagnostics and information criteria"
  extra[["validation"]]$source <- NA_integer_
  extra[["validation"]]$slide_pages <- NULL
  extra[["validation"]]$lab <- "none"
  extra[["validation"]]$experiment <- "validation"
  extra[["validation"]]$coverage <- "Interactive analysis"
  extra[["companions"]] <- lesson("Companion Packages and Applied Studies", "Locate extensions while keeping package boundaries clear.", "30–45 min",
    c("Explain companion packages and further study", "Connect the equations to assumptions and fitted quantities", "Interpret results and identify limitations"),
    list("Model and assumptions" = prose("VGAMdata supplies datasets and some family functions moved from VGAM. VGAMextra adds families and links with an emphasis on time-series problems. svyVGAM supports design-based inference for survey applications. Distinguish these extensions from the core package being taught."),
      "Mathematical formulation" = math_block("\\text{model likelihood assumptions}\\quad\\ne\\quad\\text{survey sampling design assumptions}"),
      "Application and interpretation" = prose("Check the package named by each example, record its version and follow its own documentation. Positive prior weights in vglm do not, by themselves, implement all survey design variance calculations. The quantile application demonstrates a family currently supplied by VGAMdata."),
      "Diagnostics and limitations" = prose("Companion packages have their own families, supported methods and inferential assumptions. Complex survey designs, time-series dependence and additional distributional structures require the corresponding package documentation and diagnostics.")),
    "library(VGAM)\nhelp(\"VGAM-package\", package = \"VGAM\")\n", "Why identify a companion package explicitly?", c("Its functions and assumptions may differ from core VGAM","All companion functions are core VGAM functions","Version information is unnecessary"), 1L, "Its functions and assumptions may differ from core VGAM. Companion packages have their own families, supported methods and inferential assumptions. Complex survey designs, time-series dependence and additional distributional structures require the corresponding package documentation and diagnostics.", help="VGAM-package")
  extra[["companions"]]$id <- "companions"
  extra[["companions"]]$part <- "VIII · Modelling practice and reference"
  extra[["companions"]]$book_ref <- "VGAM package overview"
  extra[["companions"]]$source <- NA_integer_
  extra[["companions"]]$slide_pages <- NULL
  extra[["companions"]]$lab <- "none"
  extra[["companions"]]$experiment <- NULL
  extra[["companions"]]$coverage <- "Theory and reference"
  for (id in c('copula','survival')) {
    is_copula <- id=='copula'
    extra[[id]] <- lesson(
      if(is_copula)'Copulas and Dependence' else 'Survival and Event-Time Regression',
      if(is_copula)'Separate marginal distributions from their dependence structure.' else 'Represent censored event times and interpret an accelerated failure time model.',
      '35 min',c('Specify the joint model and observation mechanism','Interpret the fitted parameter on its proper scale','Inspect assumptions and limitations'),
      list('Model and assumptions'=prose(if(is_copula)
        'A copula combines marginal cumulative distributions into a joint distribution. Transforming continuous responses through their correct marginal CDFs gives uniform variables; their dependence remains. The Frank copula example uses genuinely uniform simulated margins so marginal estimation is not hidden.'
        else 'Survival functions describe the probability of an event time exceeding t. A right-censored unit is known to survive at least to its censoring time. An accelerated failure time model regresses log time; a normal log-time distribution gives lognormal event times.'),
        'Mathematical formulation'=math_block(if(is_copula)
          'F(y_1,y_2)=C(F_1(y_1),F_2(y_2)),\\qquad U_j=F_j(Y_j)'
          else 'S(t\\mid x)=P(T>t\\mid x),\\quad L_i=f(t_i\\mid x_i)^{d_i}S(t_i\\mid x_i)^{1-d_i},\\quad\\log T_i=\\beta_0+\\beta_1x_i+\\sigma Z_i'),
        'Application and interpretation'=prose(if(is_copula)
          'Generate 600 uniform pairs with a positive Frank dependence parameter, fit bifrankcop, and compare the generating and fitted parameters. Select Dependence contours to see the joint scatter and fitted density contours. Both fitted marginal means remain 0.5, so mean-prediction plots alone do not reveal dependence.'
          else 'Generate 500 lognormal event times, censor at exp(0.8), and fit a censored normal model on log observed time with tobit(Lower=-Inf, Upper=0.8). This is a lognormal accelerated failure time analysis implemented through VGAM. Inspect the fitted survival probability at time 1.5 and distinguish it from a prediction of log time.'),
        'Diagnostics and limitations'=prose(if(is_copula)
          'The positive-parameter Frank family in this example does not cover every dependence pattern. For real data, estimated or empirical margins change the inferential problem; pseudo-observations are not known true CDF values. Examine marginal fit and joint tails as well as an association coefficient.'
          else 'The fixed administrative censoring rule is known in this simulation. Real analyses need independent censoring conditional on covariates, suitable event definitions and an appropriate time distribution. An AFT time multiplier is not a proportional-hazards ratio. Response residuals here compare censored log observations with the latent mean and are only a descriptive check.')),
      paste(readLines(file.path('www','examples','course',paste0(id,'.R')),warn=FALSE),collapse='\n'),
      if(is_copula)'Why can fitted marginal means stay constant when dependence changes?' else 'What does exp(beta1) represent in this AFT model?',
      if(is_copula)c('Dependence is distinct from the marginal means','The fitted model ignores all dependence','Every copula implies independence') else c('A multiplier on conditional time quantiles','A constant hazard ratio','The probability of an event'),
      1L,if(is_copula)'A copula changes joint dependence while retaining the specified uniform margins.' else 'Adding beta1 on log time multiplies time quantiles by exp(beta1). This is distinct from a proportional-hazards effect.',
      help=if(is_copula)'bifrankcop' else 'tobit')
    extra[[id]]$id<-id;extra[[id]]$part<-'V · Distribution applications'
    extra[[id]]$book_ref<-if(is_copula)'Book §13.3 · Copulas' else 'Censoring and survival likelihood; tobit documentation'
    extra[[id]]$source<-NA_integer_;extra[[id]]$lab<-'none'
    extra[[id]]$experiment<-id;extra[[id]]$coverage<-'Interactive analysis'
  }
  extra <- c(extra,categorical_lessons())
  imported <- setNames(existing, vapply(existing, `[[`, character(1), "id"))
  registry <- c(imported, extra)
  order <- c("orientation","r_basics","glm","gam_foundations","likelihood","vglm_framework","links","irls","constraints","design","inference","smooth","penalized","reducedrank","rr_fit","drr","rcim","cqo","cao","location_scale","families","case_counts","zip","case_zeros","continuous","bivariate","copula","categorical","factor_predictors","nominal","case_ordinal","ordinal_families","partial_po","smooth_ordinal","quantiles","expectiles","extremes","censored","survival","capture","case_ecology","vfl","gaitd","flation","boundary","software","validation","companions")
  stopifnot(!anyDuplicated(names(registry)), setequal(names(registry), order))
  registry <- registry[order]
  for (i in seq_along(registry)) {
    x <- registry[[i]]
    if (is.null(x$coverage)) x$coverage <- if (!is.null(x$application)) "Interactive analysis" else if (x$id %in% c("links", "irls", "likelihood", "smooth", "boundary", "zip")) "Interactive lesson" else "Theory and exploration"
    if (x$id %in% c("glm", "likelihood")) x$part <- "I · Regression foundations"
    if (x$id %in% c("links", "irls", "constraints", "design", "inference")) x$part <- "II · Vector generalized linear models"
    if (x$id == "smooth") x$part <- "III · Vector generalized additive models"
    if (x$id == "reducedrank") x$part <- "IV · Reduced rank and ordination"
    if (x$id == "software") x$part <- "VIII · Modelling practice and reference"
    if(x$id %in% c("nominal","case_ordinal"))x$part <- "V · Categorical data analysis"
    x$prerequisite_ids <- if (i > 1) order[max(1, i-1)] else character()
    x$prerequisites <- if (i > 1) registry[[i-1]]$title else "Basic arithmetic; R essentials are introduced next"
    registry[[i]] <- x
  }
  for (pair in list(c("vfl","vfl_fit"),c("gaitd","gaitd_fit"))) {
    id <- pair[1]; experiment <- pair[2]
    registry[[id]]$experiment <- experiment
    registry[[id]]$coverage <- "Interactive analysis"
    registry[[id]]$code <- paste(readLines(file.path("www","examples","course",paste0(experiment,".R")),warn=FALSE),collapse="\n")
    registry[[id]]$sections[["Application and interpretation"]] <- prose(if(id=="vfl")
      "Fit a simulated NB regression with separate effects on log mean and log relative dispersion. The explicit H matrices express VFL coordinates through the native log-mean/log-size family. Compare the fitted coefficient directions with the generating mean and dispersion; the simulation is independent of the hospital-data workshop example."
      else "Fit an intercept-only GAITD Poisson model with alteration at 1, inflation at 5, deflation at 6 and truncation at 0. The generating distribution is checked for nonnegative probabilities summing to one. Compare observed special-value frequencies with their generating probabilities and inspect the fitted coefficients.")
    registry[[id]]$sections[["Diagnostics and limitations"]] <- prose(if(id=="vfl")
      "The example assumes conditionally independent NB responses. Constraints specify parameter directions, not evidence of a scientific mechanism. A fitted dispersion effect is conditional on the chosen mean model; unmodelled dependence or mean misspecification can change its interpretation."
      else "Feasible mass subtraction and renormalization are essential. The special-value sets are prespecified, and low special-value counts may destabilize estimation. An intercept-only teaching analysis does not replace a covariate-based heaping study or identify its measurement mechanism.")
  }
  registry[["flation"]]$experiment <- "flation_fit"
  registry[["flation"]]$coverage <- "Interactive analysis"
  registry[["flation"]]$code <- paste(readLines("www/examples/course/flation_fit.R",warn=FALSE),collapse="\n")
  registry[["flation"]]$sections[["Application and interpretation"]] <- prose("Fit the generally-flated Poisson law by explicit maximum likelihood. A simulated rate depends on x, while a constant delta moves zero mass relative to the Poisson reference. The positive conditional counts remain positive-Poisson. Compare the fitted unrestricted delta with the nested Poisson model using a likelihood-ratio statistic. This analysis runs without the newer zfpoisson() helper and is labelled as an explicit MLE implementation.")
  registry[["flation"]]$sections[["Diagnostics and limitations"]] <- prose("The likelihood optimization uses stated numerical bounds and checks convergence. An active bound requires investigation before inference. The LR chi-squared approximation assumes an identifiable interior solution and adequate sample size. Simulation exposes the generating truth; a real fitted delta does not identify the mechanism behind excess or deficient zeros. The package-native zfpoisson() workshop example requires VGAM 1.1-15 or later.")
  registry[["factor_predictors"]]$intro_data_code <- "data(warpbreaks, package=\"datasets\")\n# Run each line in order. Look for factor levels in the output of str().\nstr(warpbreaks)\nwith(warpbreaks, table(wool, tension))\n# Read the first six rows. Each indicator compares a level with its reference.\nhead(model.matrix(~ wool + tension, warpbreaks))\nsessionInfo()"
  registry[["vglm_framework"]]$code <- "library(VGAM)\ndata(cars)\n# zero = NULL lets speed enter both the mean and log SD equations.\nfit <- vglm(dist ~ speed, uninormal(zero=NULL), data=cars)\neta <- predict(fit, type=\"link\")\n# Keep the mean as fitted and undo the log link only for the second column.\nhead(cbind(mean=eta[,1], SD=exp(eta[,2])))\ncoef(fit, matrix=TRUE)\nconstraints(fit)"
  registry[["gam_foundations"]]$code <- "set.seed(149)\nx <- seq(-1,1,length.out=200)\ny <- sin(3*x)+rnorm(200,sd=0.3)\nB <- splines::bs(x,df=8,intercept=TRUE)\nD <- diff(diag(ncol(B)),differences=2)\nS <- crossprod(D)\ncurve <- function(lambda) drop(B %*% solve(crossprod(B)+lambda*S,crossprod(B,y)))\nplot(x,y,col=\"grey60\")\nlines(x,curve(0.1),col=\"darkgreen\",lwd=2)\nlines(x,curve(100),col=\"orange\",lwd=2)\n# Large lambda penalizes second differences more strongly."
  registry[["drr"]]$code <- "library(VGAM)\n# Two separate covariate groups for two latent axes:\nH_C1 <- rbind(c(1,0), c(0,1), c(0,0), c(0,0))\nH_C2 <- rbind(c(0,0), c(0,0), c(1,0), c(0,1))\ncrossprod(H_C1,H_C2) # Orthogonal, disjoint subspaces\n# A complete DRR fit also needs compatible H.A.thy and corner constraints.\n# The Reduced-Rank VGLMs application supplies a fitted ordinary baseline.\nnames(formals(VGAM::rrvglm.control))"
  registry[["companions"]]$code <- "# Test each package without attaching it. Only read versions for available packages.\nfor (pkg in c(\"VGAM\",\"VGAMdata\",\"VGAMextra\",\"svyVGAM\")) {\n  available <- requireNamespace(pkg,quietly=TRUE)\n  cat(pkg, if(available) as.character(packageVersion(pkg)) else \"not installed\", \"\\n\")\n}\n# Install optional packages deliberately; the app does not install them."
  registry[["quantiles"]]$help_package <- "VGAMdata"
  registry[["penalized"]]$sections[["Penalized score equations"]] <- shiny::tags$details(
    shiny::tags$summary("Optional derivation: from a penalty to a working solve"),
    prose("Differentiate the penalized log likelihood. For a fixed smoothing parameter, the penalty subtracts S_lambda times the coefficients from the score and adds S_lambda to the information. A Fisher-scoring working step therefore solves a penalized weighted least-squares system."),
    math_block("\\mathbf U_p=\\mathbf U-\\mathbf S_\\lambda\\boldsymbol\\alpha,\\qquad (\\mathbf X^{\\mathsf T}\\mathbf W\\mathbf X+\\mathbf S_\\lambda)\\boldsymbol\\alpha^{new}=\\mathbf X^{\\mathsf T}\\mathbf W\\mathbf z"),
    prose("This equation conditions on the smoothing parameters. Automatic selection adds an outer optimization; it is different from treating those parameters as known for all uncertainty calculations."))
  registry[["rr_fit"]]$sections[["Latent representation and identifiability"]] <- shiny::tags$details(
    shiny::tags$summary("Optional derivation: why rotations preserve predictions"),
    math_block("\\mathbf C_* = \\mathbf C\\mathbf T,\\quad\\mathbf A_* = \\mathbf A\\mathbf T^{-\\mathsf T},\\qquad\\mathbf C_*\\mathbf A_*^{\\mathsf T}=\\mathbf C\\mathbf A^{\\mathsf T}"),
    prose("For any invertible rank-by-rank T, the coefficient product is unchanged. Identification conventions select a representation; they do not create new fitted information. This is why numerical checks compare predictors or fitted responses rather than raw factor signs."))
  registry[["orientation"]]$subtitle <- "Regression beyond the mean"
  registry[["orientation"]]$sections[["Learning path"]] <- prose("Build regression foundations, understand parameter links and constraints, then study additive models, reduced-rank methods and ordination. Apply these tools across distribution families before exploring the Auckland workshop extensions. Use Find a model for the versioned package reference. Coverage labels distinguish fitted analyses from theory lessons.")
  registry
}
