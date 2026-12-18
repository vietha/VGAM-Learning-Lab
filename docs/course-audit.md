# VGAM Learning Lab review

The course has 55 chapters and 12 mathematical foundations lessons. The review covers the local Shiny app. It does not certify the hosted build or constitute independent peer review.

## Findings and priorities

1. **Correctness.** A quantile line could look plausible even when the optimizer had difficulty. The example now compares check loss with an independent minimization and flags unreliable inference. The nominal example uses a predictor with overlap between classes. The survival example handles the censoring boundary explicitly. Recheck warnings when changing package versions.
2. **Learning sequence.** Keep the short GAM introduction before likelihood. It gives readers a visual reason to study smoothing before introducing penalties. Use Chapters 6–10 to connect parameters, links, estimation, constraints and design. Chapter 14 brings the five regression frameworks together. Keep software and validation at the end. The nine routes in Chapter 1 let returning readers take shorter paths.
3. **Lesson structure.** Start with a question about the observations. State the prediction target before the equation. Introduce notation where it appears, then show one calculation. Give each experiment a prediction, one change and a result to inspect. Keep scripts beside the activity and put assessment after interpretation. The introduction and parameter-space lab warrant their own layouts.
4. **Interaction.** Hidden output could swallow the first fit request. Results now appear after a successful run and disappear when settings become stale. Resetting lab inputs is separate from clearing exercise history. Check the skip link, current chapter, keyboard focus and wrapping tabs after navigation changes.
5. **Next teaching review.** Ask new learners to recover two parameters in Chapter 7, explain a denominator in Chapter 33 and interpret a warning in Chapter 36 without help. Check whether they can transfer the reasoning to Chapter 54. Prioritize ambiguous answers and misleading plots over additional topics. Test with a screen reader and real touch devices before claiming accessibility conformance.

## Coverage and remaining limits

The [course map](course-map.csv) records source links, prerequisites, objectives, R topics, activities and assessment counts for all chapters and mathematics lessons. Regenerate from the project root after editing the registry with `Rscript tools/course_map.R`.

- Chapters 6–11 link parameter changes to probabilities, working quantities, constraints, design rows and uncertainty. The paired example uses the installed vglm help example as a starting point, with each simulated response generated from its own measurement.
- The ZIP lesson distinguishes hurdles before its comparison exercise. The downloadable comparison conditions all four models on the same observations. Positive-only sampling is a separate analysis in Chapter 53.
- The book’s advanced working-weight algorithms, bias reduction, and several specialised regression variants remain further reading. The doubly constrained reduced-rank example constructs restrictions only. Workshop and time-series extensions are identified separately.
- The extra visualisations are illustrations. The asymmetric gradient curve and GEV shape sensitivity bands do not estimate parameters or quantify sampling uncertainty.

## Learner evaluation protocol

Recruit three to five readers who know basic R but have not used VGAM. Start each task in a fresh browser profile and let the reader work without coaching. Record the first point of confusion, any hint needed and the explanation in their own words.

1. Ask them to fit a size-only slope and show how one observation enters the two predictors. Look for an unchanged mean and a zero in the correct row of the slope block.
2. Ask why the joint tension test might overstate precision. Look for a comparison of Pearson dispersion with one and a defensible follow-up.
3. Ask them to choose between ZIP, hurdle and positive-only models for a survey excluding zeros. Look for a sampling argument and recognition that unconditional AIC values no longer apply.
4. Ask them to reproduce the selected fit from a clean R session and explain its predictions. Record whether they can identify the response scale without assistance.

Treat these as proposed tasks until actual participants have completed them. Resolve any incorrect statistical interpretation observed repeatedly before public release.

## Evidence and limits

Use [Yee’s book contents](https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf) to locate sections, the [VGAM manual](https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html) for argument conventions and [release notes](https://cran.r-project.org/web/packages/VGAM/NEWS) for version differences. Book references were checked against the contents, without access to every page. In particular, the information criteria discussion in section 9.3 does not establish the held-out result in Chapter 54.

The categorical sequence draws on [Yee’s categorical data paper](https://www.jstatsoft.org/article/view/v032i10). For specialized models see the [capture–recapture paper](https://www.jstatsoft.org/article/view/v065i05), [GAITD paper](https://doi.org/10.1214/24-STS925) and [Hauck–Donner effect paper](https://doi.org/10.1080/01621459.2021.1886936). Teaching datasets and simulations illustrate methods. They do not reproduce every published analysis. Seven of 77 reading URLs denied automated requests. The one missing help page was replaced with the [VGAMdata manual entry](https://cran.r-project.org/web/packages/VGAMdata/refman/VGAMdata.html#topic+alaplace1).

Run `Rscript tests/check_independent.R` to stage the deployable files without workshop materials. The exercises comprise 456 chapter items and 72 mathematics items. Independent expressions check 201 numerical answers. Enumeration tests the grader against the stored keys for the other 327 questions. This cannot establish that every distractor has only one reasonable interpretation.

Chrome checks covered chapter navigation at 390 pixels and a representative application at 390, 820 and 1440 pixels. They sampled controls and results. They did not exercise every view at every size.

## Lesson review matrix

Each row gives the distinction a learner should be able to demonstrate. Use these as instructor review prompts alongside the automated checks. They are not ratings of learning outcomes.

| Chapter | Topic | Evidence to ask for |
|---|---|---|
|1|Introduction|Choose a route from the response and the question.|
|2|First regression in R|Predict a mean for 1900 with lm(), explain a residual and distinguish rows from frequency counts.|
|3|LM and GLM|Compare an identity mean with an inverse-linked mean on the same scale.|
|4|GAM|Locate the smooth in the predictor and identify the link.|
|5|Likelihood|Derive the Poisson rate estimate before changing scale.|
|6|VGLM|Label each predictor and its parameter.|
|7|Links|Recover mean and size separately and explain what fitted values return.|
|8|Iterative fitting|Separate working responses from observations.|
|9|Constraints|Identify the free slopes after imposing equality.|
|10|Design|Check dimensions after stacking rows across predictors.|
|11|Inference|Compare estimates and standard errors on the same scale.|
|12|VGAM|Read a partial smooth with the other terms fixed.|
|13|Penalties|Explain how a larger penalty changes roughness.|
|14|Model comparison|Separate smooth effects from multiple predictors.|
|15|Reduced rank|Bound rank using both matrix dimensions.|
|16|Reduced-rank fit|Interpret a reconstructed effect despite axis sign ambiguity.|
|17|Constrained gradients|Check loading and weight restrictions separately.|
|18|Row and column models|Check margins before interpreting association.|
|19|Quadratic ordination|Locate the optimum within the observed gradient.|
|20|Additive ordination|Assess support for curvature near the ends.|
|21|Location and scale|Separate a shift in mean from a change in spread.|
|22|Count families|Compare variance assumptions at the same mean.|
|23|Grouped counts|Use the same frequency weights for both fits.|
|24|Zero inflation|Include zeros from the count component.|
|25|Possums|Give two mechanisms compatible with observed zeros.|
|26|Continuous outcomes|Match the support to possible observations.|
|27|Bivariate models|Distinguish marginal parameters from dependence.|
|28|Copulas|Explain what changes when only dependence changes.|
|29|Categorical data|Identify whether the factor is a response or predictor.|
|30|Factor predictors|Recover a group contrast from the design matrix.|
|31|Nominal responses|Identify the baseline and check probabilities sum to one.|
|32|Ordered severity|Recover category probabilities from cumulative probabilities.|
|33|Ordinal families|Write the denominator for each adjacent or conditional comparison.|
|34|Partial proportional odds|Mark shared slopes and check for crossing cumulative probabilities.|
|35|Smooth ordinal effects|Separate parallelism from linearity.|
|36|Quantiles|Compare check losses and qualify inference after a half-step.|
|37|Expectiles|Explain why a loss weight need not equal coverage.|
|38|Extremes|State the block size behind a return level.|
|39|Censoring|Distinguish a censored observation from truncation.|
|40|Survival|Connect survival to hazard and identify censoring times.|
|41|Capture|Condition the likelihood on being observed.|
|42|Ecology|Distinguish recorded presence from detection probability.|
|43|Variance functions|Compare fixed size with fixed relative dispersion.|
|44|GAITD|Trace probability moved into spikes and out of other values.|
|45|Zero modification|Compare zero mass against the specified parent distribution.|
|46|Parameter-space inference|Track the estimate and its standard error as the boundary approaches.|
|47|Time series|Identify the sampling interval before describing a lag.|
|48|Autoregression|Relate persistence to forecast decay.|
|49|Integrated models|Return a differenced forecast to the observed scale.|
|50|Vector autoregression|Read effects by response row and lagged variable column.|
|51|Volatility|Separate conditional variance from innovation tails.|
|52|Error correction|Interpret adjustment using the chosen sign of the gap.|
|53|Software|Identify which arguments belong to the family.|
|54|Validation|Compare held-out mean log scores and repeat the split. Larger scores win.|
|55|Companions|Match the sampling design and analysis to the package.|

| Foundations | Skill | Transfer |
|---|---|---|
|1|Conditional probability|Choose the denominator in Chapter 33.|
|2|Distribution support|Rule out impossible outcomes in Chapter 26.|
|3|Expectation and variance|Compare dispersion in Chapter 22.|
|4|Covariance|Read dependence in Chapter 27.|
|5|Inverse functions|Undo both links in Chapter 7.|
|6|Derivatives|Interpret a score in Chapter 5.|
|7|Matrix products|Check the stacked design in Chapter 10.|
|8|Likelihood|Condition on capture in Chapter 41.|
|9|Optimization|Interpret the stopping warning in Chapter 36.|
|10|Inference|Explain the Wald statistic in Chapter 46.|
|11|Assessment|Distinguish log loss from log score in Chapter 54.|
|12|Regularization|Explain the smoothing penalty in Chapter 13.|
