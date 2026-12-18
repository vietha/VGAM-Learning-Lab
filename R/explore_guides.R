# Each experiment points back to the stage that explains its comparison.
explore_guide <- function(stage, question, first, second, interpretation) {
  list(stage=stage,question=question,steps=c(first,second),interpretation=interpretation)
}

explore_guides <- list(
  glm=explore_guide(4,'Does a decade add a fixed amount or multiply the mean?',
    'Compare the fitted counts at 1900 and 1930. Zoom in if the curves look identical.',
    'Use the three years in the table to compare successive differences and ratios.',
    'Across each 30-year interval the LM subtracts about 0.496 discoveries from the mean. The Poisson GLM multiplies it by about 0.851. Both fitted trends decrease throughout. Could they describe an increase followed by a decline?'),
  gam_foundations=explore_guide(5,'Can a smooth capture a change in direction?',
    'Start with four degrees of freedom. Compare the fitted means on either side of 1900.',
    'Try three and then eight degrees of freedom. Check which features of the curve persist.',
    'At four degrees of freedom the GAM predicts about 2.75, 4.02 and 3.01 discoveries in 1870, 1900 and 1930. The GLM declines across both intervals. Extra bends alone cannot establish predictive improvement. Compare predictions on later years before forecasting.'),
  likelihood=explore_guide(3, 'Which Poisson rate best explains these four counts?',
    'Try rates of 2, 3 and 4. Follow the dot and compare the log likelihood at each rate. Higher values indicate a better fit.',
    'Read the score below the graph. If it is positive, move right. If it is negative, move left. Where does it change sign?',
    'The counts sum to 12 over four observations. At their mean of 3 the score is zero. The curve rises on the left and falls on the right, confirming a maximum.'),
  vglm_framework=explore_guide(2,'Does a faster car also have a less predictable stopping distance?',
    'Compare the LM and constant-SD VGLM at 10 mph. Which numbers change?',
    'Choose the varying-SD VGLM and move to 20 mph. Watch the width of the band.',
    'The first two fits give the same mean and spread. With a separate speed slope for log SD, the fitted band widens with speed. Check the data before treating this as a reliable prediction.'),
  links=explore_guide(4, 'What does a predictor of zero mean for two different parameters?',
    'Set η to 0. Compare Logit with Log in the inverse direction. Switch to Forward and follow the same point with the axes exchanged.',
    'In the ZIP calculator below, set x and both intercepts to 0. Compare the structural-zero probability, the Poisson rate and the overall mean.',
    'The inverse logit gives a structural-zero probability of 0.5 and the inverse log gives a rate of 1. Only half the population enters the Poisson component, so the overall mean is 0.5. That component can also generate zeros, making the total probability of zero about 0.684.'),
  irls=explore_guide(5, 'When has the fitting algorithm settled?',
    'Start at iteration 0. Advance one step at a time and compare the last two rows of the table. Track the slope and log likelihood.',
    'Compare iterations 3 and 5. The curve already looks flat. How much does the largest absolute score component change?',
    'The largest score magnitude falls from about 0.078 to nearly zero. By step 5 the coefficients barely move. This is evidence of numerical convergence. Residuals are still needed to assess model fit.'),
  constraints=explore_guide(3, 'Can a covariate affect just one of two predictors?',
    'With separate coefficients, set the first to 1 and the second to −0.5. Read both lines at x = 1.',
    'Choose Shared coefficient, then First predictor only. Check the slope table if one line seems to disappear.',
    'A shared coefficient puts both lines on top of each other because both intercepts here are zero. With the first predictor only, the second line lies at zero. The constraint fixes its slope before any data are fitted.'),
  design=explore_guide(2, 'Where does a shared slope appear in the design matrix?',
    'Choose two separate slopes. Read rows 5 and 6, the two predictors for x = 2. Find the column containing 2 in each row.',
    'Switch to one shared slope. Compare the last two rows again and count the columns. Which entries still distinguish the predictors?',
    'Both rows now place 2 in column 3, so the same coefficient multiplies x. The first two columns still select different intercepts. Six predictor rows remain, but only three coefficients are free.'),
  inference=explore_guide(3, 'Does yarn tension explain the extra variation in break counts?',
    'Fit Wool only. Each dot shows a difference between an observed and fitted count in units of its Poisson standard deviation. Record the dispersion estimate.',
    'Add tension. Compare the vertical spread and the new dispersion estimate with 1, the approximate benchmark under a well-specified Poisson model.',
    'Dispersion falls from about 5.76 to 4.26. Tension explains some variation, yet the remaining spread is still large. Check for unusual counts, dependence and missing predictors before relying on Poisson standard errors.'),
  reducedrank=explore_guide(2, 'How many independent directions do these coefficients describe?',
    'Choose rank 1. Compare the second column with the first in each row. Can one multiplier reproduce both entries?',
    'Choose rank 2. Try the same comparison and inspect the second singular value, which measures the strength of a second independent direction.',
    'At rank 1, multiplying the first column by −1.5 gives the second. The second singular value is zero up to rounding. At rank 2 that proportionality disappears, so one common score no longer suffices.'),
  families=explore_guide(3, 'Can two count models agree on the mean and disagree about zeros?',
    'Set the mean to 3, NB size to 2 and ZIP structural probability to 0. Compare the probabilities at count zero in the table.',
    'Raise the structural probability to 0.3. Then lower NB size to 1. Watch which curve changes each time and check the mean column.',
    'With no structural zeros the ZIP curve coincides with Poisson. At 0.3, the Poisson component needs a rate of 3 / 0.7 ≈ 4.29 to preserve the mean. Reducing NB size also increases zeros, through greater variation in rates. Zero frequency alone cannot identify the mechanism.'),
  categorical=explore_guide(3, 'How does the denominator change an ordinal probability?',
    'Set the weights for None, Mild, Moderate and Severe to 2, 3, 3.5 and 1.5. Compare Probability, Cumulative and Stop in the Mild row.',
    'Increase only None to 4. Predict which Mild values will change when more people fall below the Mild threshold.',
    'Initially 3 in 10 are mild and 5 in 10 are at most mild. Among the 8 who reach at least mild, 3 stop there. Increasing None changes the first two proportions but leaves the conditional probability at 3 / 8.'),
  software=explore_guide(3, 'Which fitted value predicts the average count?',
    'Choose Link predictors. Find the two bars for log mean and log size in the negative binomial fit. Look up their values in the table.',
    'Switch to Distribution parameters. Match each new bar to the inverse-link column. Which one would you report as the expected count?',
    'Exponentiating the first predictor gives the mean μ. Exponentiating the second gives size κ, which controls dispersion. The fit is unchanged when you change scales. Size is a distribution parameter, so it does not represent a second predicted count.')
)

explore_intro <- function(guide) {
  tags$section(class='explore-guide',h2(guide$question),
    tags$ol(lapply(guide$steps,tags$li)))
}

explore_review <- function(x,guide) {
  tagList(tags$details(class='explore-review',tags$summary('Check your interpretation'),
    p(guide$interpretation)),
    tags$button(type='button',class='math-link',
      `data-lesson-target`=paste0('lesson-',x$id,'-',guide$stage),
      paste('Review theory ·',names(x$stages)[guide$stage])))
}

# Match the caption to the same result structure used to draw the plot.
study_plot_guide <- function(r,view) {
  if(!is.null(r$draw))return(switch(view,
    fit='Follow the observed and fitted lines through time. Look for stretches where the fitted line consistently lags behind a rise or fall.',
    levels='Pick a lag in the autocorrelation plot. Compare it with the partial autocorrelation at that lag, which accounts for the intervening lags. Ignore the automatic correlation of 1 at lag zero.',
    difference='Each point is the change since the previous observation. Compare the autocorrelations with the original series. Do they now decay more quickly?',
    diagnostic=paste('Look beyond lag zero. Persistent spikes in the upper plot suggest remaining serial dependence. Spikes below can indicate clustering in the size of errors.',
      if(!is.null(r$variance))'Errors here are divided by the fitted conditional standard deviation.' else 'Both plots use the first response.'),
    forecast='The dashed line marks the last training observation. Compare the green forecast with the observed series after period 150. Does the error grow with the forecast horizon?',
    cross='At lag k, compare PM10 at time t + k with the second series at time t. A peak away from zero suggests a timing relationship. Shared trends can also produce peaks.',
    equilibrium='Find a period when the two upper lines separate. Follow the gap below to see whether it returns toward zero and how long that takes.',
    volatility=if(is.null(r$variance))'Compare the ends of the point cloud with the line. Outward departures at both ends suggest heavier tails than a normal distribution.' else 'Locate a cluster of large movements above. Does the fitted conditional standard deviation rise during that period?'))
  if(!is.null(r$frequency) && view!='residual')
    return('Compare the observed and fitted heights at whole hours and their neighbours. A missed spike can be easy to overlook when the overall shape fits well.')
  if(view=='residual')return('Points above zero have observed values larger than their fitted summaries. Look for repeated patterns across the horizontal axis. These raw differences are on the response scale.')
  if(view=='probability')return('Choose one horizontal position and compare the heights of all curves. The highest gives the most probable category. Together they sum to one. These are point predictions.')
  if(view=='cumulative')return('Read each curve as the probability of being at or below its threshold. Subtract consecutive curves at the same horizontal position to recover an individual category probability.')
  if(view=='link')return('Read the family definition before comparing slopes. Each line represents a linked comparison. Switch to category probabilities to see what those changes mean for the outcome.')
  if(view=='curve'){
    if(!is.null(r$dependence))return('Compare the cloud of paired observations with the fitted density contours. Look for corners where observations cluster more tightly than the contours suggest.')
    if(!is.null(r$grid))return('Choose two covariate values and compare their fitted heights. Use the vertical axis label to identify the quantity being predicted before interpreting the change.')
    if(!is.null(r$latent))return('Follow one response along the estimated gradient. Compare where different responses peak or change fastest. The lines connect sampled sites in score order.')
  }
  'The diagonal marks equality. Points above it have larger observed than fitted values. Look for systematic gaps across groups of points. Agreement on training data alone cannot establish predictive accuracy.'
}
