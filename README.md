# VGAM Learning Lab

A public R Shiny course and searchable package reference for learning the VGAM framework. The course progresses from regression foundations to all six central modelling functions, distribution applications, and Thomas Yee’s Auckland workshop extensions (16 December 2026).

## Run locally

```r
install.packages(c("shiny", "bslib", "VGAM", "VGAMdata", "VGAMextra", "sass"))
shiny::runApp(".", launch.browser = TRUE)
```

`renv.lock` records the tested environment: R 4.5.1, VGAM 1.1-14 and VGAMdata 1.1-13, plus UI dependencies. For a project-local environment, install `renv` and run `renv::restore()` before starting the app. The app never installs dependencies itself.

## Learn and find a model

A separate Mathematical Foundations reader offers M1–M12 with contextual links in all 54 chapters. Each lesson includes a numerical example, a live plot, its corresponding R calculation and a worked question. Closing the reader returns to the same chapter and fitted analysis.

The 54-chapter course follows the VGAM book’s framework and application areas, supplemented by current package documentation and workshop material. Chapters separate Theory, Application (or a conceptual Explore lab), R Code, Exercises and References. Each content section appears once. Fitted examples combine their question, data, controls, results and interpretation in Application; conceptual chapters omit tabs they do not need. Application scripts are downloadable within Application, with an optional View R code panel. Conceptual chapters retain R Code for separate coding examples. Parameter Space Inference retains its eight specialized topic tabs and calculated visualizations.

The model finder indexes all 535 installed VGAM help topics, including 188 topics whose documented return values identify family objects. Search includes titles, descriptions and aliases. Filters cover entry type, application area, parameter structure and reviewed fitting-function combinations. Unreviewed combinations are explicitly distinguished from unsupported combinations. The index is generated from the installed version rather than maintaining a fixed family count.

Coverage badges distinguish full interactive analyses, interactive lessons, theory/exploration and theory/reference chapters. A coverage map, six-function pathway and glossary are available in Find a model. The course provides broad framework coverage; it does not claim an individual fitted lesson for every family or complete instruction for companion packages.

<details>
<summary>Course chapters</summary>

1. Introduction
2. R, Data and Reproducible Analysis
3. Linear and Generalized Linear Models
4. Smoothing and Generalized Additive Models
5. Likelihood, Score and Information
6. The VGLM Framework
7. Parameter Link Functions for VGLMs
8. VGLM Estimation: Fisher Scoring and IRLS
9. Constraint Matrices
10. Predictor-Specific Covariates and Design Matrices
11. VGLM Inference and Diagnostics
12. Vector Generalized Additive Models
13. Penalized Vector Generalized Additive Models
14. Reduced-Rank VGLMs and Ordination
15. Reduced-Rank VGLMs: Hunting Spiders
16. Doubly Constrained Reduced-Rank VGLMs
17. Row–Column Interaction Models
18. Constrained Quadratic Ordination
19. Constrained Additive Ordination
20. Normal Location–Scale Regression
21. Univariate Discrete Distributions
22. Poisson and Negative Binomial Models: Machinists
23. Zero-Inflated Poisson Regression
24. Zero-Inflated Models: Leadbeater’s Possums
25. Univariate Continuous Distributions
26. Bivariate Continuous Distributions
27. Copulas and Dependence
28. Categorical Responses and Model Choice
29. Categorical Predictors and Reference Coding
30. Multinomial Regression
31. Ordinal Regression: Pneumoconiosis
32. Ordinal Regression Families
33. Partial Proportional-Odds Models
34. Ordinal Vector Generalized Additive Models
35. Quantile Regression
36. Expectile Regression
37. Extreme-Value Models
38. Censoring and Truncation
39. Survival and Event-Time Regression
40. Positive Counts and Capture–Recapture
41. Binary VGAMs: Hunua Plant Presence
42. Variance Factorized Loglinear Models
43. GAITD Regression
44. Generally-Flated Regression
45. Parameter Space Inference
46. The VGAM Package
47. Model Assessment and Predictive Validation
48. Companion Packages and Further Study
49. Foundations of Time Series Analysis
50. Autoregressive and Moving Average Models
51. Integrated Time Series and ARIMAX Models
52. Vector Autoregressive Models
53. Conditional Volatility and Heavy-Tailed Errors
54. Cointegration and Error Correction Models

Chapters 49–54 use VGAMextra 0.0-9, Hong Kong and Mexico City observations, and seeded simulations. The integrated model comparison uses a chronological holdout with a stats::arima forecast. The experimental volatility family is under review in VGAMextra. Each download includes the common plotting functions.

</details>

## Explanation before experimentation

Every chapter now includes a topic-specific modelling motivation, a numerical worked calculation and an explained reasoning check. Eleven original SVG figures support the explanations of links, likelihood, dispersion, smoothing, latent responses, ordered probabilities, zeros, censoring and return levels. These figures complement the interactive analyses; they are not presented as empirical evidence.

GAITD has a longer source-led treatment: parent distributions, heaping/seeping, four operators, a worked normalization budget, parametric versus nonparametric components, regression links, moments, feasibility/identification, GT-expansion and interpretation. A Theory module builds valid modified Poisson/NB laws interactively. Five figures are generated in R from VGAMdata datasets and VGAM probability functions, with methodological slide citations, explicit filters, interpretations, and downloadable plotting code and data. No slide screenshots are served. Section headings use formal statistical terminology throughout the standard chapters.

The GAITD Application now reproduces the workshop's real sleep-duration analysis by aggregating sleep records in VGAMdata::xs.nz (10,264 reports). It compares all eight GT-expansion multipliers and displays the fitted law on the original hours scale. The preferred multiplier 5 reproduces the reported log likelihood and added eight-hour mass. A separate combined-operator simulation remains downloadable as an additional example. Parent rate, final response mean and special-value component mass are explicitly distinguished.

The editorial standard and source crosswalk are documented in [docs/teaching-standard.md](docs/teaching-standard.md).

## Reproducible practical work

All six central functions have fitted applications: `vglm()`, `vgam()`, `rrvglm()`, `rcim()`, `cqo()` and `cao()`. The original machinists, possums, pneumoconiosis and Hunua applications remain available.

Twenty-four additional shared labs use standalone scripts in `www/examples/course/` as their executable source. Curated controls select validated settings; explicit Run buttons trigger fits, and results are cached within the session. Downloads contain the exact script used for the displayed fit and the analysis dataset. Changing a control marks results stale until the next run. Learner input is never interpreted as arbitrary R code.

Applications include:

- Hunting-spider reduced-rank regression, quadratic ordination and additive ordination; labelled enrolment-table RCIMs.
- Backfitting versus O/P-spline VGAMs with a fixed held-out evaluation set.
- Normal location–scale, Gamma, bivariate normal, multinomial, quantile, expectile and extreme-value models.
- Frank copula dependence and right-censored lognormal event-time regression.
- Tobit censoring, positive-count population estimation and stratified predictive validation.
- Fitted VFL coordinates through native NB constraints; combined alteration/inflation/truncation/deflation; generally-flated Poisson regression.

Real datasets come from VGAM or R’s datasets package. Simulations are explicitly labelled and retain their generating assumptions. Data dictionaries, provenance, interpretation, practice tasks and limitations accompany the labs. Warnings are retained, and an unavailable likelihood is not represented as a successful likelihood estimate.

The generally-flated lab uses an explicit bounded maximum-likelihood optimization, not the newer package-native `zfpoisson()` helper. It checks convergence and flags active bounds; LR inference requires an interior regular solution. Native `zfpoisson()` examples require VGAM >= 1.1-15. Quantile families are supplied by VGAMdata in the pinned environment and may produce convergence warnings. Doubly constrained reduced-rank models have theory and a constraint-construction example; their specialized fitting restrictions are documented, rather than presenting an unvalidated general-purpose fitter.

## Categorical data analysis

Chapters 28–34 form a dedicated pathway based on Yee (2010), *The VGAM Package for Categorical Data Analysis*, and current family documentation:

- Categorical responses and model choice, with a live probability-target calculator.
- Factor predictors and reference coding, including why log1p() is a covariate specification choice.
- Multinomial regression and the pneumoconiosis worked application.
- Cumulative/propodds, adjacent-category, continuation-ratio and stopping-ratio comparisons on the same real grouped data.
- Partial proportional odds, including equivalent parallel formulas and explicit constraint checks.
- Ordinal VGAM smooths and partially shared effects.

Categorical labs show category probabilities, cumulative probabilities where order is meaningful, linked predictors, factor profiles and coefficient constraints. They retain exact scripts and dataset downloads. The partial and smooth ordinal examples are clearly labelled simulations; their chosen age/sex effects are not clinical claims. Directions are explicit: propodds and cumulative defaults differ. Equivalent logit continuation/stopping parameterizations are tested for identical fitted probabilities. Point-prediction curves are not presented as confidence intervals.

## Reading and navigation

White and warm-paper backgrounds and 19/21/23px reading sizes persist in local storage. Correct quiz answers also persist as stable chapter IDs in this browser; there are no accounts or server-side learner records. Shareable links use `#chapter=penalized&tab=explore` and restore the chapter and tab on reload.

KaTeX 0.16.22, fonts and the renderer are bundled locally with their license. Mathematical output includes accessible MathML. Equations and tables scroll inside their panels on small screens. Curated computations and bundled assets work without an internet connection; external documentation links require internet access.

## Architecture

- `R/teaching_notes.R`, `R/gaitd_lesson.R` and `R/teaching_visuals.R` provide the deeper explanatory material and probability constructions.
- `R/course_registry.R` builds the canonical registry with stable IDs, prerequisites, coverage, sources and experiments. Existing validated lesson content is imported from the original content files.
- `R/learning_platform.R` supplies the shared experiment interface, Shiny module, script runner, package catalogue, glossary, coverage map, data dictionaries and applied tasks.
- `www/examples/course/` contains the standalone analyses; `app.R` connects the registry to course navigation and the reference interface.
- Existing model, application and parameter-space helpers retain their numerical checks and workshop visualizations.

The reference catalogue is derived from VGAM’s installed help files, attributed to Thomas Yee and contributors, with links back to each source topic. Application categories are discovery aids; fitting compatibility and parameterizations must be checked against each family’s restrictions.

## Validation

```sh
Rscript tests/check.R
Rscript tests/check_platform.R
Rscript tests/check_categorical.R
Rscript tests/check_chapter_layout.R
Rscript tests/check_teaching.R
Rscript tests/check_independent.R
```

The original checks verify GLM/VGLM agreement, probability identities, weighted likelihoods, links, IRLS, application models, parameter-space calculations and Shiny behavior. Expanded checks run every exposed shared-lab setting, validate rank-zero table expectations, response probabilities, finite fitted quantities, script/control validation and stale-result handling. Categorical checks additionally reconstruct probabilities from each link, compare equivalent parameterizations, verify partial/smooth constraints, check grouped multinomial likelihoods and exercise all probability views. Browser checks cover all chapters, mathematical rendering, live fitting, reference search, deep links and mobile overflow.

The independent check copies the deployable app into a temporary directory without the workshop sources and runs all statistical and chapter-layout suites. `.gitignore` and `.rscignore` exclude `VGAM-Workshop-DEC2026/`. The app serves only its own bundled assets; original workshop PDFs and scripts are never registered as public resource paths.

## Sources

- Yee (2015), *Vector Generalized Linear and Additive Models: With an Implementation in R*, Springer. [Book contents](https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf).
- Yee (2010), [The VGAM Package for Categorical Data Analysis](https://www.jstatsoft.org/article/view/v032i10), *Journal of Statistical Software*, 32(10).
- [VGAM package documentation](https://search.r-project.org/CRAN/refmans/VGAM/html/VGAM-package.html) and the installed, versioned family help topics.
- Thomas Yee’s Auckland workshop (16 December 2026): Introduction, VFL, GAITD, Generally-Flated Regression and Parameter Space Inference. Original materials remain local references; selected bundled figures retain author attribution and source-page citations.
- [Thomas Yee’s GAITD companion](https://frigau-gaitd.share.connect.posit.cloud/).
- The book-style navigation was inspired by [Forecasting: Principles and Practice](https://otexts.com/fpp3/). Lesson prose and application explanations are original teaching material.

Highlighted terms open inline definitions on hover, focus or click. The glossary uses the same definitions. Run `Rscript tests/check_reproduction.R` to verify terminology coverage and generated figures.
