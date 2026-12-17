# Teaching standard for VGAM Learning Lab

A chapter should let a learner explain the statistical question and reason through a small example before asking them to interpret a fitted object. Adding a function name, a formula and a Run button does not satisfy this standard.

Use formal statistical topic names for section headings, such as “Parent Distributions and Special Values” or “Parameter-Space Inference”. Avoid rhetorical headings and commentary about constructing or testing the app. Main exposition uses complete explanatory prose; questions belong in review or exercise material. Generate figures from package datasets or model calculations; cite the methodological source and explain data filters and modelling implications.

For each topic, write a specific motivating question, explain why a simpler model does not answer it, identify the response and observation mechanism, define the parameters and scales, and walk through an actual calculation. Illustrations need a reading instruction and an explanation of what changes and what remains fixed. Separate an illustration, a simulated experiment, a fitted application and scientific evidence.

Theory contains the motivating explanation, mathematical development and worked reasoning. Application contains the data, fitted analysis, diagnostics and substantive limitations. Place the downloadable R script alongside the example. In Explore, ask learners to predict a change, adjust one control and explain the result. State when a new fit is needed. Exercises ask learners to apply the ideas; reasoning checks within Theory explain common misconceptions. Each content section has one home. Do not add tabs merely to repeat a summary of another tab.

Reference-only coverage must remain labelled. A collection of separately parameterized masses is not a fully developed heaping analysis; a simulated example is not evidence about a real population; a convergence message is not a model check. Explain these distinctions when they affect interpretation, rather than adding a generic disclaimer to every paragraph.

## Review before publication

Use the [lesson matrix](course-audit.md) to check the interpretation task. Verify the family and link defaults against installed package help. Test the first fit in a fresh session, change a setting and confirm that stale results disappear. Give fitting warnings an explicit consequence for interpretation. Recalculate numerical exercise keys independently and have a second reader check plausible alternative answers.

## Workshop source mapping

GAITD Theory follows the workshop's teaching sequence: motivation and heaping (pp.4–7), operators and special-value sets (pp.8–10), probability construction (pp.11–20), GT-expansion (p.21), moments and linked parameters (pp.22–24), software interpretation (pp.25–28), and sleep/smoking applications (pp.29–38). Selected figures are recreated using VGAMdata datasets and VGAM probability functions. Explanatory text, calculations, SVG plots and the distribution-building module are original teaching material.

The live sleep application reproduces the frequency table on pp.29–30 with independent-observation frequency weights. Its candidate likelihoods reproduce the source's optimum at multiplier 5, with log likelihood about -15,711.94 and added eight-hour mass about 0.1568. Selected reporting bounds and model-selection uncertainty remain part of the interpretation.

The other chapters now have topic-specific motivation, a worked numerical bridge and a reasoning check. Their existing model-class and coverage labels still apply; explanatory expansion does not imply that every specialized package feature has a fitted lab.

## Maintaining figures and checks

The SVG teaching figures are bundled runtime assets. Regenerate them from the repository root with `Rscript tools/generate_teaching_figures.R` after installing the optional development package `svglite`. Running the app does not require that package or the original workshop folder. Generated figures retain methodological author/page attribution; do not serve the original workshop directory.

Run the statistical and Shiny suites, `tests/check_teaching.R`, `tests/check_chapter_layout.R`, and the independent deployment check. Inspect browser math, plot labels, responsive layout and image loading. Numerical checks validate probability normalization and operator identities against VGAM; the real sleep example additionally checks agreement between frequency-weighted and expanded observations.

Figures must be calculated from data or statistical models, never copied as slide images. Offer the exact R plotting script and plotted data. State dataset versions, filters and sample sizes. Theoretical diagrams should identify their assumptions. Offer definitions on first use in the introduction and each tab through inline help; preserve equations and code.
