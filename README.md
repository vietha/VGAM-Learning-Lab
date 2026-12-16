# VGAM Learning Lab

An R Shiny learning companion to Thomas Yee’s Auckland workshop (16 December 2026). A responsive, book-style interface combines original explanatory notes, live experiments, quizzes, reproducible R examples, real and simulated data, and references to the workshop’s statistical framework.

## Run locally

From this directory, install the dependencies once:

```r
install.packages(c("shiny", "bslib", "VGAM", "sass"))
```

Then start the app:

```r
shiny::runApp(".", launch.browser = TRUE)
```

Or use a fixed local port:

```sh
Rscript -e 'shiny::runApp(".", host="127.0.0.1", port=3876, launch.browser=FALSE)'
```

The live core experiments work with installed VGAM 1.1-14. **The workshop requests VGAM 1.1-15 or later**; use that version for the advanced `zfpoisson()` example. Optional workshop dependencies include `VGAMdata`, `COUNT`, `FlexReg`, `detectseparation`, and `brglm2`; check the packages named in each advanced example. The app does not install packages automatically.

## Learning path

The course introduces regression through Yee (2015), VGAM package documentation and the Auckland workshop. Lessons connect statistical questions to mathematical definitions, interactive experiments and worked R analyses.

1. Introduction
2. Linear and Generalized Linear Models
3. Likelihood, Score and Information
4. Parameter Link Functions for VGLMs
5. VGLM Estimation: Fisher Scoring and IRLS
6. Constraint Matrices
7. Predictor-Specific Covariates and Design Matrices
8. VGLM Inference and Diagnostics
9. Vector Generalized Additive Models
10. Reduced-Rank VGLMs and Ordination
11. The VGAM Package
12. Univariate Discrete Distributions
13. Poisson and Negative Binomial Models: Machinists
14. Zero-Inflated Poisson Regression
15. Zero-Inflated Models: Leadbeater’s Possums
16. Ordinal Regression: Pneumoconiosis
17. Binary VGAMs: Hunua Plant Presence
18. Variance Factorized Loglinear Models
19. GAITD Regression
20. Generally-Flated Regression
21. Parameter Space Inference

The introduction workshop supports the core VGLM chapters and software examples. Each chapter displays prerequisites and book/documentation references; workshop references are bibliographic citations with source-page numbers. The resources page includes a complete crosswalk. The author's [published book contents](https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf) were used to verify the architecture. The app contains original teaching notes and a selected subset of topics, not a reproduction or complete treatment of all book chapters. Quiz progress is session-only.

Live experiments:

- A fixed-sample Poisson likelihood curve, its score and its maximum.
- A step-by-step Poisson IRLS trace with coefficient, likelihood and score checks against `glm()`.

- ZIP versus Poisson regression, with structural-zero probability, rate slope, sample size and resampling controls; fitted means, AIC, coefficient matrices and constraints. The current dataset and exactly reproducible lab script can be downloaded.
- Straight Poisson GLM versus a VGAM smoother, with adjustable degrees of freedom and the true simulated mean.
- NB2 versus Poisson probability curves, with equal means but different variances. This is preparation for VFL, not a fitted VFL analysis.
- Parent, zero-inflated and zero-truncated distributions.
- Zero-altered probabilities with positive and negative flation relative to a Poisson parent. This experiment uses formulas and does not fit `zfpoisson()`.
- The intercept-only logistic Wald statistic near the parameter-space boundary.

The GLM chapter also includes the built-in real `warpbreaks` dataset, an example and a CSV download. Advanced VFL and GAITD analyses can require optional packages; dependencies are listed in their examples. The app’s own chapter scripts and visual-experiment script are independently downloadable.

## Structure and validation

- `app.R`: Shiny interface and server
- `R/content.R`: original lesson content and source mapping
- `R/models.R`: curated computations
- `R/foundations.R`: formatted mathematics and the link-function lesson
- `R/z-curriculum.R`: stable lesson IDs, source-led order, additional theory and source crosswalk
- `R/zz-applications.R`: four dataset-based application chapters, interactive analysis and downloads
- `R/public_resources.R`: public reference page and further reading
- `www/`: responsive styling and small browser enhancements
- `VGAM-Workshop-DEC2026/`: optional local reference materials, ignored by Git and deployment; not needed by the app
- `.rscignore`: deployment exclusions for local reference materials and development files
- `tests/check.R`: model, probability and Shiny server checks

Run `Rscript tests/check.R` from the project root. The checks include matching GLM/VGLM fits, ZIP fits at control extremes, probability normalization, no-flation equivalence, HDE turnover, runnable examples, chapter navigation and quiz feedback. The VFL and generally-flated fitted examples require workshop dependencies/version and are not executed by this core check.

The app executes curated R computations only. Copy buttons copy code; they do not execute arbitrary input. Progress is session-only. No account, database, deployment or saved learner history is included. Only bundled app assets are served; local reference materials are not registered as a Shiny resource path. Internet access is only needed for external reference links, not for the local app’s fonts or computations.

## Sources and attribution

- Thomas Yee, Auckland workshop, 16 December 2026: Introduction to VGAM, VFL, GAITD, Generally-Flated Regression and Parameter Space Inference. Source PDFs and workshop R scripts remain local reference materials; selected figure snapshots in `www/workshop-figures/` retain author attribution.
- [VGAM package](https://cran.r-project.org/package=VGAM) and [reference manual](https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html).
- Yee (2015), *Vector Generalized Linear and Additive Models: With an Implementation in R*. Springer.
- The reading/navigation structure was inspired by [Forecasting: Principles and Practice](https://otexts.com/fpp3/); lesson text and styling are original.

Thomas Yee’s [GAITD companion](https://frigau-gaitd.share.connect.posit.cloud/) offers further distribution experiments. Links appear in the GAITD chapter and references page.


## Reading comfort and expanded experiments

The default page is white with dark neutral text, 19px lesson text, 15px navigation/code and larger chart labels. The header provides 19/21/23px reading sizes and white/warm-paper backgrounds. These preferences persist in browser local storage, including after refresh. On phones the font size is retained.

The VFL chapter now offers a mean–variance view comparing Poisson, constant-size NB2 and constant-extra-dispersion VFL relationships. The GAITD chapter adds inflation at {0, 5, 10}: a parametric Poisson-shaped component versus separately weighted special values, computed using `VGAM::dgaitdpois()`. The table exposes the mass budget. This is a valid inflation-only special case, not a full GAITD regression fitter.

## Mathematical foundations and link functions

`R/foundations.R` adds original workshop-based mathematical teaching notes, including a detailed **Link functions: from GLM to VGLM** chapter. The notation follows Introduction slides pp. 4–6 and 9, with an explicit observation index. It covers parameter domains, forward and inverse links, the vector of predictors, offsets, coefficient matrices, NB and ZIP parameterizations, link/response/covariate transformations, inverse-link derivatives, decreasing probability links and coupled multilogit probabilities. The chapter script reconstructs ZIP means from fitted link predictors.

The interactive link explorer supports identity, log, logit, probit and complementary log-log in both directions. A two-predictor calculator traces selected coefficients and a covariate through inverse links to NB/ZIP parameters and distribution summaries. It is a calculator rather than an estimated regression. The ZIP fitting lab appears in its own application chapter; it is no longer repeated across unrelated foundations chapters.

Equations use locally bundled **KaTeX 0.16.22** (`www/vendor/katex/`, MIT license included). TeX is rendered to visual HTML plus accessible MathML. A mutation observer typesets new chapter and reactive calculator content without touching code blocks. Renderer scripts, styles and fonts are all local; long display equations and tables scroll within their panels on small screens. Other chapters also contain display equations for constraints, VFL, GAITD and inference.

References: [VGAM Links](https://search.r-project.org/CRAN/refmans/VGAM/html/Links.html), [negative binomial family](https://search.r-project.org/CRAN/refmans/VGAM/html/negbinomial.html), [ZIP family](https://search.r-project.org/CRAN/refmans/VGAM/html/zipoisson.html), plus the original supplied workshop slides. Tests check inverse-link round trips, agreement with VGAM implementations, ZIP/NB calculations, fitted-link reconstruction and reactive displays. Browser checks also inspect math rendering across chapters and on mobile.

The new mathematical background includes the LM and exponential-family GLM formulation, likelihood/score/observed and expected information, scalar and block Fisher-scoring IRLS, full-rank constraints, predictor-specific covariates, penalty-based smoothing, reduced-rank factorization, the regrouped GAITD combo PMF and normalizer, and the logistic Wald derivative/turning point. The full GAITD formula is taught separately from the simpler live inflation-only experiment.

## Real-data application chapters

All four datasets are distributed with **VGAM**, so the applications need no optional data package. They appear in the distribution-applications section before the workshop extensions:

| Dataset | Modelling task | Live controls and checks |
| --- | --- | --- |
| `machinists` | Intercept-only Poisson versus NB for 414 accident counts summarized in eight frequency rows | Inspect either fit, expected frequencies including the upper tail, or square-root frequency differences |
| `lpossums` | Poisson, NB and ZIP for 151 site counts | Compare fitted zeros, overall means, likelihood/AIC and positive counts; distinguish missing frequency rows from truncation |
| `pneumo` | Proportional cumulative logit versus multinomial logit for grouped ordinal outcomes | Select model and exposure within the observed range; reconstruct cumulative/category probabilities and inspect constraints |
| `hunua` | Linear binomial logit versus additive logit for recorded plant presence at 392 sites | Select Kauri/Rewarewa and 2–5 smooth degrees of freedom; compare curves and descriptive training log loss |

Every application includes the question, sampling unit, dictionary, preview, mathematical specification, fitted results, interpretation, diagnostics, limitations, a practice task and a quiz. Original CSV data and a script reflecting current analysis controls are downloadable. In-sample loss is explicitly distinguished from predictive validation. Count cases use frequency weights and include unobserved count values and remaining tail probability.

Tests verify weighted/expanded likelihood agreement, probability and expected-frequency normalization, explicit multinomial log likelihood, ordinal inverse-link reconstruction and ecological inverse-link predictions. Dataset metadata and provenance are linked to the corresponding installed/package help topics.

## Topic tabs and Parameter Space Inference

Chapters use Theory, Explore, R Examples, Exercises and Further Reading tabs. The introduction remains an overview. Chapter titles use VGAM/book/workshop terminology; workshop chapters are Variance Factorized Loglinear Models, GAITD Regression, Generally-Flated Regression and Parameter Space Inference.

Parameter Space Inference has eight topic tabs: Background; Test Statistics; Hauck–Donner Effect; HDE Detection; COPS/COPSD; WSDM; Examples; and R & Exercises. The visual material includes:

- Three-statistic curves across logit, probit, complementary-log-log, Cauchit and Poisson log links.
- The machinists NB likelihood on size/log-size coordinates, with reparameterization-sensitive Wald statistics.
- The workshop two-group HD table, signed/squared Wald, LR/score curves, p-values and Wald derivatives.
- Analytic logistic signed-Wald derivatives and their computed roots.
- Expected information and an intercept-only COPS, plus actual VGAM coefficient-wise COPS/COPSD/WSDM/HDE diagnostics.
- The exact symmetric-logit specialization of the workshop derivative-ratio WSDM construction, with severity bands labelled as workshop guidelines.
- Complete-separation and Iris multinomial diagnostic sequences. Deliberately incomplete fits retain their fitting/diagnostic messages; nonfinite results are not silently substituted.

Selected unmodified workshop pages are rendered locally under `www/workshop-figures/`, with author attribution and source-page citations. They are separate from the app’s analytic calculations and fitted experiments. The full standalone visual-analysis code is downloadable at `www/examples/parameter-space-inference.R`.

`R/psi_models.R` contains the mathematical calculations; `R/zzz-workshop.R` supplies formal titles, visual UI and server outputs. General foundation chapters also include interactive mean-link curves, constraint effects, expanded design matrices, Pearson residuals, reduced-rank coefficient matrices and equal-mean distribution comparisons.

## Independent deployment

The app runs without `VGAM-Workshop-DEC2026/`. That folder is excluded by both `.gitignore` and `.rscignore`. Startup does not register it as a resource directory, and no page or download links to its PDFs or R scripts.

Keep the app-owned files in `app.R`, `R/` and `www/` when deploying. The selected, attributed figure snapshots in `www/workshop-figures/`, local KaTeX assets and standalone R examples are bundled app assets. Figures do not need to be regenerated from the source PDFs at startup or deployment. Datasets come from the installed VGAM package. Further-reading links point to public documentation or the author’s website; workshop sessions remain bibliographic references.

Run `Rscript tests/check_independent.R` to copy the runtime files into a temporary directory without the workshop folder and run the complete statistical/Shiny checks there. When rsconnect is installed, the check also verifies that its deployment-file list excludes the workshop folder while retaining bundled figures and examples.
