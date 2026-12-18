# The path links are pointers to existing lessons. The final script combines their
# canonical examples in local scopes so repeated object names cannot collide.
case_paths <- list(
  warpbreaks=list(title='Yarn breaks',steps=c(glm='Inspect breaks by wool and tension',
    factor_predictors='Change the reference wool',inference='Check Poisson dispersion',
    validation='Compare held-out count probabilities'),
    aim='Does a model with extra variation predict breaks more accurately?',
    limit='Compare scores on the same test rows. A single small split is uncertain. Repeat the split before drawing a general conclusion.'),
  pneumo=list(title='Disease severity',steps=c(categorical='Choose the probability target',
    case_ordinal='Use exposure and ordered severity',constraints='Interpret a shared slope',
    ordinal_families='Compare fitted probabilities'),
    aim='Does a shared cumulative slope give a plausible account of exposure and severity?',
    limit='Compare predicted probabilities with grouped proportions. A category association alone cannot establish causation.'),
  hunua=list(title='Plant presence',steps=c(glm='Interpret a binary probability',
    gam_foundations='Identify a change of direction',smooth='Control the flexibility of a smooth',
    case_ecology='Compare linear and smooth altitude effects'),
    aim='How does the predicted probability of recording agaaus vary with altitude?',
    limit='Compare the curves inside the sampled altitudes. A missing record may reflect imperfect detection.'),
  hspider=list(title='Spider communities',steps=c(reducedrank='Interpret one site score',
    rr_fit='Fit shared gradients',cqo='Locate species optima',cao='Check symmetry with a smooth'),
    aim='Do four species share a simple gradient or show different response shapes?',
    limit='Inspect observed counts along each fitted axis. The sign and scale of a latent gradient can change across fits. Avoid interpreting extrapolated optima.'))
case_script <- function(key,registry) {
  path <- case_paths[[key]]
  stopifnot(!is.null(path))
  blocks <- switch(key,
    warpbreaks=list('Inspect the design'=registry$factor_predictors$intro_data_code,'Check reference coding'=study_script('factor_predictors'),
      'Check Poisson residuals'=registry$inference$code,'Test on unseen looms'=study_script('validation')),
    pneumo=list('Inspect ordered counts and the cumulative slope'=sub('d <- transform','print(pneumo)\nd <- transform',registry$case_ordinal$code,fixed=TRUE),
      'Compare family fits'=paste(study_script('ordinal_families'),
        'print(cbind(observed = result$observed, fitted = result$predicted))',sep='\n')),
    hunua=list('Compare curves and inspect observed proportions'=paste(registry$case_ecology$code,
      'd$band <- cut(d$altitude, breaks = 5, include.lowest = TRUE)',
      'print(aggregate(cbind(observed = d$y, linear = fitted(linear), smooth = fitted(smooth)), list(band=d$band), mean))',sep='\n')),
    hspider=setNames(lapply(c('rr_fit','cqo','cao'),function(id)
      paste(study_script(id),'print(colMeans((result$observed - result$predicted)^2))',
        'print(head(cbind(score=result$latent, result$observed, result$predicted)))',sep='\n')),
      c('Linear site score','Quadratic response','Smooth response')) )
  lab_lines(paste('#',path$aim), '# Run from the top. Each stage uses the default chapter settings.',
    vapply(names(blocks),function(n){
      # source() does not auto-print bare expressions inside local().
      lines <- strsplit(blocks[[n]],'\n',fixed=TRUE)[[1]]
      idx <- grepl('^(coef|constraints|anova|AIC|head|with|sessionInfo|c|max)\\(.*\\)$|^p$',lines)
      lines[idx] <- paste0('print(',lines[idx],')')
      lab_lines('',paste('#',n),'local({',paste0('  ',lines),'})')
    },character(1)),paste('# Interpretation check.',path$limit))
}
path_ui <- function(id) {
  keys <- names(Filter(function(z)id=='orientation'|| id %in% names(z$steps),case_paths))
  if(!length(keys))return(NULL)
  tags$details(class='ex-section case-paths',tags$summary(if(id=='orientation')'Follow a dataset through the course' else 'Related case studies'),
    lapply(keys,function(k){
      z <- case_paths[[k]]
      tagList(h3(paste(z$title,'·',k)),p(z$aim),
        tags$ol(lapply(names(z$steps),function(target){
          i <- match(target,course_order)
          label <- paste0(z$steps[[target]],' (Ch. ',i,')')
          tags$li(if(target==id)strong(label) else tags$button(type='button',class='math-link',`data-chapter`=i,label))
        })),
        if(id==tail(names(z$steps),1))tagList(p(z$limit),downloadButton(paste0('case_bundle_',k),'Download complete case study')))
    }))
}

# Independent practice does not overwrite the graded exercise bank.
challenge <- function(task,answer,reason,choices=NULL)list(task=task,answer=answer,reason=reason,choices=choices)
case_challenges <- list(
  vglm_framework=challenge('A fitted log size rises by log(2) while the log mean stays fixed. What happens to variance?',2,
    'Only the extra term μ²/κ halves. The baseline μ remains.',c('It halves','It decreases by less than half','It stays constant')),
  links=challenge('At structural-zero probability 0.25 and Poisson rate 4, calculate the overall predicted mean.',3,
    'Multiply the active proportion 0.75 by 4. The rate is conditional on being active.'),
  irls=challenge('One observation has η = 0 and y = 3. Calculate its Poisson working response under a log link.',2,
    'The current mean is 1. Add (3 − 1)/1 to the current predictor of 0.'),
  constraints=challenge('Age may change size but the mean is constant. Complete the family argument in vglm(y ~ age, …).',3,
    'The first predictor controls log mean. Fix its slope while leaving its intercept free.',c('negbinomial()','negbinomial(zero = NULL)','negbinomial(zero = 1)')),
  design=challenge('At x = 2, two intercepts are 1 and −1. A shared slope is 0.4. Calculate the second linear predictor.',-.2,
    'The second design row is (0, 1, 2). Its product with (1, −1, 0.4) is −0.2.'),
  inference=challenge('A Poisson fit converges, but Pearson dispersion is 4.3. Which conclusion can you defend?',2,
    'Check omitted structure and dependence. Compare a suitable model for extra variation before relying on uncertainty estimates.',c('The standard errors are reliable','The Poisson variance needs investigation','Every zero must be structural')),
  zip=challenge('The sampling frame excludes every unit with no visits. Which family conditions on being seen?',1,
    'A positive Poisson fit accounts for the exclusion of zero counts under a Poisson sampling assumption.',c('pospoisson()','zipoisson()','poissonff()')),
  case_ordinal=challenge('The two fitted cumulative probabilities are 0.35 and 0.8. What probability belongs to the middle category?',.45,
    'Subtract 0.35 from 0.8. The upper cumulative probability includes both lower categories.'),
  case_ecology=challenge('At a sampled altitude the fitted log odds are zero. What is the probability of recorded presence?',.5,
    'plogis(0) is 0.5. This is a probability of recording the plant under the survey conditions.'),
  cao=challenge('A species curve has its fitted maximum outside the sampled gradient. How should you report it?',2,
    'State the range of observed scores and describe the trend within it.',c('Report a measured optimum','Flag extrapolation','Reverse the axis to fix it')),
  validation=challenge('A model gives held-out probabilities 0.2 and 0.5 to the two observed events. Calculate its mean natural log score.',mean(log(c(.2,.5))),
    'Average log(0.2) and log(0.5). Compare this with the other model on the same observations.'))
challenge_ui <- function(id) {
  z <- case_challenges[[id]]
  if(is.null(z))return(NULL)
  key <- paste0('transfer_',id)
  tags$details(class='ex-section',tags$summary('Apply it to a new example · ungraded'),
    p(z$task),if(is.null(z$choices))numericInput(key,'Answer to three decimal places',NA_real_)
    else radioButtons(key,'Choose a conclusion',setNames(seq_along(z$choices),z$choices),selected=character()),
    actionButton(paste0(key,'_check'),'Check reasoning'),uiOutput('transfer_result'),
    tags$details(tags$summary('Write a short analysis'),p('State the response and assumptions, give the R call or calculation, then interpret your answer in the original units.'),
      p('Self-check the sampling unit, predictor scale and one limitation that could change your conclusion.')))
}
path_server <- function(input,output,chapter_key) {
  for(k in names(case_paths))local({
    id <- k
    output[[paste0('case_bundle_',id)]] <- downloadHandler(function()paste0(id,'-case.R'),function(f)writeLines(case_script(id,course_registry),f))
  })
  output$transfer_result <- renderUI({
    id <- chapter_key()
    z <- req(case_challenges[[id]])
    key <- paste0('transfer_',id)
    req(input[[paste0(key,'_check')]]>0)
    a <- suppressWarnings(as.numeric(req(input[[key]])))
    req(length(a)==1,is.finite(a))
    div(class='callout',role='status',strong(if(abs(a-z$answer)<.00051)'Correct. ' else 'Review your answer. '),z$reason)
  })
}
