# VGAM Learning Lab [![Open app ↗](docs/open-app.svg)](https://hatruong87-vgam-learning-lab.share.connect.posit.cloud/)

**Learn to fit and interpret vector generalized linear and additive models in R.** This interactive Shiny app combines 54 course chapters, 12 mathematical foundations lessons, and a searchable guide to the [VGAM package](https://cran.r-project.org/package=VGAM).

If you know basic statistics and can run an R script, you can start here. The course builds from ordinary linear regression to models that describe several features of a distribution at once. For example, you can investigate whether a predictor changes both the **average** of a response and its **variability**.

[Try a first experiment](#try-a-first-experiment) · [Choose a learning path](#choose-a-learning-path) · [Browse R examples](www/examples/course/) · [Run locally](#run-locally)

![Chapter 7 of VGAM Learning Lab. The inverse logit curve maps a predictor of zero to a probability of one half.](docs/link-explorer.png)

## Run locally

Install [R](https://cran.r-project.org/), then download and extract the repository using **Code → Download ZIP** on GitHub. If you use Git, you can clone it instead.

```sh
git clone https://github.com/vietha/VGAM-Learning-Lab.git
cd VGAM-Learning-Lab
```

Open `VGAM-Learning-App.Rproj` in RStudio, or start R in the folder containing `app.R`. Run the following in the **R console**.

```r
# Install once
install.packages(c(
  "shiny", "bslib", "sass", "jsonlite",
  "VGAM", "VGAMdata", "VGAMextra"
))

# Start the app
shiny::runApp(".", launch.browser = TRUE)
```

The app opens in your browser. Keep R running while you work. Press **Esc** in RStudio or **Ctrl+C** in a terminal to stop the app. The repository includes the examples and figures needed to run the course. No workshop files are required.

## Try a first experiment

How can a regression predictor take any real value while a probability stays between zero and one?

1. Search for **7** and open **Parameter Link Functions for VGLMs → Explore**.
2. Select **Logit · probability** and keep the direction set to **Inverse**. Move the predictor from 0 to 1. The probability rises from 0.50 to about 0.73.
3. Move from 1 to 2. The probability now rises to about 0.88. The same step on the predictor scale produces a smaller change in probability.
4. Switch to **Log · positive parameter**. At zero the curve now gives 1. Each unit increase multiplies the parameter by about 2.72.

You can reproduce those values in base R.

```r
eta <- 0:2
data.frame(eta, probability = plogis(eta), positive_mean = exp(eta))
```

This distinction matters in a **vector generalized linear model (VGLM)**. A zero-inflated Poisson model can use one predictor for the probability of a structural zero and another for the mean count in the Poisson component. Each predictor has its own link. Chapter 23 brings them together.

## Choose a learning path

| What would you like to learn? | Chapters | What you can try |
| --- | --- | --- |
| Start with regression | 1–5 | Compare a linear model, a generalized linear model (GLM) and a generalized additive model (GAM). |
| Fit a VGLM or a vector generalized additive model (VGAM) | 6–13 | Use `vglm()` and `vgam()` to explore links, shared coefficients and smooth effects. |
| Model several responses together | 14–19 | Explore reduced rank, row–column interactions and ordination with `rrvglm()`, `rcim()`, `cqo()` and `cao()`. |
| Choose a response distribution | 20–27 | Compare Poisson and negative binomial fits to machinist accident counts, investigate excess zeros, or model dependence. |
| Analyse categorical data | 28–34 | Compare nominal and ordinal models and examine the proportional odds assumption. |
| Study tails, censoring or incomplete counts | 35–41 | Fit quantiles, analyse event times or estimate population size from positive counts. |
| Investigate unusual counts and inference | 42–45 | Explore dispersion, spikes in reported sleep hours and the behaviour of Wald tests near parameter boundaries. |
| Work with time series | 46–51 | Use VGAMextra to study lagged effects, multiple series, changing volatility and long-run relationships. |
| Modelling practice and reference | 52–54 | Check package versions, validate predictions and try R exercises inspired by studies of adolescent resilience, bird detection and smoking duration. |

<details>
<summary>View all 54 chapter titles</summary>

1. Introduction
2. R, Data and Reproducible Analysis
3. From Linear Models (LMs) to Generalized Linear Models (GLMs)
4. From GLMs to Generalized Additive Models (GAMs)
5. Likelihood, Score and Information
6. The VGLM Framework
7. Parameter Link Functions for VGLMs
8. Vector Generalized Linear Model Estimation: Fisher Scoring and Iteratively Reweighted Least Squares
9. Constraint Matrices
10. Predictor-Specific Covariates and Design Matrices
11. VGLM Inference and Diagnostics
12. Vector Generalized Additive Models
13. Penalized Vector Generalized Additive Models
14. Reduced-Rank Vector Generalized Linear Models and Ordination
15. Reduced-Rank Vector Generalized Linear Models: Hunting Spiders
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
43. Generally Altered, Inflated, Truncated and Deflated Regression
44. Generally-Flated Regression
45. Parameter Space Inference
46. Foundations of Time Series Analysis
47. Autoregressive and Moving Average Models
48. Integrated Time Series and ARIMAX Models
49. Vector Autoregressive Models
50. Conditional Volatility and Heavy-Tailed Errors
51. Cointegration and Error Correction Models
52. The VGAM Package
53. Model Assessment and Predictive Validation
54. Companion Packages and Applied Studies

</details>

## Exercises and progress

The course includes **522 automatically graded exercises**. There are 450 across 54 course chapters and six in each of the 12 Mathematical Foundations lessons. Practise choosing a model, reading a graph, interpreting a coefficient or calculating a probability. Enter numerical answers to three decimal places when needed.

- Open **Exercises** to work through one question at a time. Choose **Get a hint** before answering. After a mistake, try again or open the worked solution. Correct answers show the explanation automatically. Only a correct submission earns credit. Retries are unlimited.
- Open **Menu → My Progress** to continue learning, revisit mistakes or jump to a chapter. Circles in the sidebar mark unstarted and in-progress chapters. A check mark means all graded exercises in that chapter are complete.
- Optional R practice and reflection questions are ungraded. Compare your reasoning with the guidance provided.
- Progress stays in the current browser for this site. It includes the last chapter, submitted answers, attempts and exercise positions. A shared chapter link takes priority over the last chapter. Other devices and browser profiles have separate progress. Clearing site data removes it. You can reset a lesson or all progress from the dashboard.

Previously completed chapter quizzes count toward the corresponding original question in each expanded set.

## Study tools

- Open **Prerequisites** for links to earlier chapters and relevant mathematics. Open **Menu → Mathematical Foundations** for lessons on probability, likelihood, calculus, matrix algebra, inference and smoothing. Close the lesson to return to your analysis.
- **Explore** lets you change a quantity and watch the result. **Application** chapters let you fit models to real or simulated data. Where a Run button appears, run the analysis again after changing a setting.
- **View R code** reveals the script beside the example. Copy the code or download the script and, where available, the data. Try the [ordinal regression comparison](www/examples/course/ordinal_families.R) or the [sleep duration analysis](www/examples/course/gaitd_sleep.R).
- **Menu → Find a model** searches help topics from the installed version of VGAM. Use this when you know a function name or want to compare families beyond the worked examples.
- **Menu → Resources** collects journal articles, CRAN manuals, dataset descriptions and a chapter reading guide. **Menu → Settings** adjusts text size and background. Reading preferences are saved in your browser.

## Reproducibility and testing

The [lockfile](renv.lock) records the development environment. To use those package versions, install `renv` and run `renv::restore()` in a fresh project copy before launching the app. To report an issue, include the chapter, selected controls and output of `sessionInfo()`.

To check the app in an isolated directory, install the additional test dependency with `install.packages("xml2")`, then run this command from the project root.

```sh
Rscript tests/check_independent.R
```

The suite checks statistical calculations, reproducible examples, chapter navigation and Shiny server behaviour. See the [teaching guide](docs/teaching-standard.md) for the approach used to develop lessons.

## Authors and further reading

**Ha Truong** developed the app and its learning materials. VGAM Learning Lab is an independent educational project. **Thomas W. Yee** authored VGAM and presented the University of Auckland workshop on 16 December 2026 that informed the advanced lessons. **Victor Miranda** authored VGAMextra.

- Yee, T. W. (2015). [Vector Generalized Linear and Additive Models: With an Implementation in R](https://doi.org/10.1007/978-1-4939-2818-7). Springer.
- Yee, T. W. (2010). [The VGAM Package for Categorical Data Analysis](https://www.jstatsoft.org/article/view/v032i10). *Journal of Statistical Software*, 32(10).
- Package documentation on CRAN for [VGAM](https://cran.r-project.org/package=VGAM), [VGAMdata](https://cran.r-project.org/package=VGAMdata) and [VGAMextra](https://cran.r-project.org/package=VGAMextra).
- Hyndman and Athanasopoulos, [Forecasting: Principles and Practice](https://otexts.com/fpp3/), inspired the book-style navigation.

## License

The app is distributed under the [MIT License](LICENSE). Bundled third-party software and fonts retain their own licenses in [www/vendor](www/vendor/).
