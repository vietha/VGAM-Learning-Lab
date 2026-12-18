resource_link <- function(label,url) {
  shiny::a(paste(label,'↗'),href=url,target='_blank',rel='noopener noreferrer')
}

slide_range <- function(pages) {
  if(!length(pages) || is.na(pages) || !nzchar(pages))return('')
  if(grepl('^[0-9]+:[0-9]+$',pages)){
    pair <- strsplit(pages,':',fixed=TRUE)[[1]]
    if(pair[1]==pair[2])return(paste('slide',pair[1]))
    pages <- paste(pair,collapse='–')
  }
  paste('slides',pages)
}

workshop_citation <- function(session,pages=NULL,workshop) {
  if(length(session)!=1L || is.na(session) || !session %in% workshop$session)return(NULL)
  location <- slide_range(pages)
  shiny::p(class='figure-caption','Yee, T. W. (2026, December 16). ',
    shiny::tags$em(workshop$title[match(session,workshop$session)]),
    '. University of Auckland workshop',if(nzchar(location))paste0(', ',location),'.')
}

reading_row <- function(x,i,workshop) {
  session <- match(x$source,workshop$session)
  location <- if(is.na(session)) '—' else
    paste0('Session ',workshop$session[session],', ',slide_range(x$slide_pages))
  shiny::tags$tr(
    shiny::tags$td(shiny::tags$button(type='button',class='math-link',`data-chapter`=i,
      paste(i,chapter_display_title(x),sep=' · '))),
    shiny::tags$td(if(!startsWith(x$id,'ts_'))shiny::p(x$book_ref),
      resource_link(paste0(if(is.null(x$help_package))'VGAM' else x$help_package,' · ',x$help),
                    chapter_help_url(x))),
    shiny::tags$td(location))
}

# Journal records use the final publication year and title.
journal_papers <- list(
  smooth=c('Regression and smoothing','Yee, T. W., & Wild, C. J. (1996)',
    'Vector generalized additive models','Journal of the Royal Statistical Society, Series B, 58(3), 481–493','10.1111/j.2517-6161.1996.tb02095.x'),
  categorical=c('Categorical responses','Yee, T. W. (2010)',
    'The VGAM package for categorical data analysis','Journal of Statistical Software, 32(10), 1–34','10.18637/jss.v032.i10'),
  reducedrank=c('Reduced rank','Yee, T. W. (2014)',
    'Reduced-rank vector generalized linear models with two linear predictors','Computational Statistics & Data Analysis, 71, 889–902','10.1016/j.csda.2013.01.012'),
  rcim=c('Row–column interaction','Yee, T. W., & Hadi, A. F. (2014)',
    'Row-column interaction models, with an R implementation','Computational Statistics, 29(6), 1427–1445','10.1007/s00180-014-0499-9'),
  cqo=c('Quadratic ordination','Yee, T. W. (2004)',
    'A new technique for maximum-likelihood canonical Gaussian ordination','Ecological Monographs, 74(4), 685–701','10.1890/03-0078'),
  cao=c('Additive ordination','Yee, T. W. (2006)',
    'Constrained additive ordination','Ecology, 87(1), 203–213','10.1890/05-0283'),
  case_counts=c('Negative binomial regression','Yee, T. W. (2020)',
    'The VGAM package for negative binomial regression','Australian & New Zealand Journal of Statistics, 62(1), 116–131','10.1111/anzs.12283'),
  capture=c('Capture–recapture','Yee, T. W., Stoklosa, J., & Huggins, R. M. (2015)',
    'The VGAM package for capture-recapture data using the conditional likelihood','Journal of Statistical Software, 65(5), 1–33','10.18637/jss.v065.i05'),
  vfl=c('Count dispersion','Yee, T. W. (2026)',
    'Variance-factorized loglinear models for overdispersed and underdispersed counts','Statistical Modelling, published online 19 February 2026','10.1177/1471082X261419216'),
  gaitd=c('GAITD distributions','Yee, T. W., & Ma, C. (2024)',
    'Generally altered, inflated, truncated and deflated regression','Statistical Science, 39(4), 568–588','10.1214/24-STS925'),
  drr=c('GAITD applications','Yee, T. W., Frigau, L., & Ma, C. (2025)',
    'Heaping and seeping, GAITD regression and doubly constrained reduced-rank vector generalized linear models in smoking studies','The Annals of Applied Statistics, 19(4), 3045–3070','10.1214/25-AOAS2065'),
  boundary=c('Parameter space inference','Yee, T. W. (2022)',
    'On the Hauck–Donner effect in Wald tests: Detection, tipping points, and parameter space characterization','Journal of the American Statistical Association, 117(540), 1763–1774','10.1080/01621459.2021.1886936')
)

paper_entry <- function(id) {
  paper <- journal_papers[[id]]
  chapter <- chapter_index(id)
  shiny::tags$li(
    shiny::tags$button(type='button',class='math-link',`data-chapter`=chapter,
      paste0(paper[1],' · Ch. ',chapter)),
    shiny::div(paper[2],'. ',resource_link(paper[3],paste0('https://doi.org/',paper[5])),
      '. ',shiny::tags$em(paper[4]),'.'))
}

software_entry <- function(pkg,author,title,description) {
  root <- paste0('https://cran.r-project.org/web/packages/',pkg,'/')
  shiny::tags$li(
    shiny::strong(pkg),' · ',author,shiny::div(title,'. ',description),
    shiny::div(class='package-links',
      resource_link('CRAN',paste0(root,'index.html')),
      resource_link('HTML manual',paste0(root,'refman/',pkg,'.html')),
      resource_link('PDF manual',paste0(root,pkg,'.pdf')),
      resource_link('Package DOI',paste0('https://doi.org/10.32614/CRAN.package.',pkg))))
}

software_resources <- function() {
  shiny::tagList(
    shiny::h2('R packages on CRAN'),
    shiny::tags$ul(class='reference-list',
      software_entry('VGAM','Thomas Yee','Vector Generalized Linear and Additive Models',
        'Check model families, link functions, constraints and prediction methods.'),
      software_entry('VGAMdata','Thomas Yee','Data Supporting the VGAM Package',
        'Find the sleep observations in xs.nz and the alaplace1() family for quantile regression.'),
      software_entry('VGAMextra','Victor Miranda','Additions and Extensions of the VGAM Package',
        'Look up time series models and the HKdata and ap.mx datasets.'),
      software_entry('svyVGAM','Thomas Lumley','Design-Based Inference in Vector Generalised Linear Models',
        'Use survey design information to estimate uncertainty for supported parametric VGAM models. This package is optional.')),
    shiny::tags$details(class='resource-requirements',shiny::tags$summary('Citing the software used in an analysis'),
      shiny::p('Run these commands in the R environment used for your analysis. Include the versions you used and follow the citation recommendations for each package.'),
      r_example_block('# Record the version and recommended citation for each package.\nfor (pkg in c("VGAM", "VGAMdata", "VGAMextra")) {\n  print(packageVersion(pkg))\n  print(citation(pkg))\n}')))
}

workshop_resources <- function(workshop) {
  topics <- c('vglm_framework','vfl','gaitd','flation','boundary')
  shiny::tags$details(class='resource-requirements workshop-index',
    shiny::tags$summary('Auckland workshop · 16 December 2026'),
    shiny::p('Thomas W. Yee, University of Auckland. Select a session to open the related course chapter.'),
    shiny::tags$ol(lapply(seq_len(nrow(workshop)),function(i){
      chapter <- chapter_index(topics[i])
      shiny::tags$li(shiny::tags$button(type='button',class='math-link',`data-chapter`=chapter,
        paste0(workshop$title[i],' · Ch. ',chapter)))
    })))
}

references_ui <- function(chapters,workshop) {
  datasets <- c(machinists='Accident counts',lpossums='Leadbeater’s possum counts',
                pneumo='Pneumoconiosis severity',hunua='Plant species occurrence')
  shiny::tagList(
    shiny::div(class='eyebrow','FURTHER READING'),
    shiny::h1('References & resources'),
    shiny::p(class='chapter-intro','Find the R documentation for a model, read the research behind it or look up sources for a particular chapter.'),
    shiny::tags$details(class='chapter-reading-map',shiny::tags$summary('Reading guide by chapter'),
      shiny::p('Book references use the chapter and section numbers in Yee (2015). Session numbers refer to the Auckland workshop below. A dash means no specific slides are cited.'),
      shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Course chapter'),shiny::tags$th('Reading and R help'),shiny::tags$th('Workshop slides'))),
        shiny::tags$tbody(lapply(seq_along(chapters),function(i)reading_row(chapters[[i]],i,workshop)))))),
    software_resources(),
    shiny::h2('Applied studies'),
    shiny::p('Try the R exercises in ',shiny::tags$button(type='button',class='math-link',
      `data-chapter`=chapter_index('companions'),'Companion Packages and Applied Studies'),'.'),
    shiny::tags$ul(lapply(names(applied_studies),function(id){
      s <- applied_studies[[id]]
      shiny::tags$li(resource_link(s$title,paste0('https://doi.org/',s$doi)),' · ',study_button(id))
    })),
    shiny::h2('Journal articles'),
    shiny::p('Select a topic to open its chapter or an article title to visit the publisher.'),
    shiny::tags$ul(class='reference-list journal-list',lapply(names(journal_papers),paper_entry)),
    shiny::h2('Books'),
    shiny::p('Yee, T. W. (2015). ',shiny::tags$em('Vector Generalized Linear and Additive Models: With an Implementation in R.'),' Springer.'),
    shiny::p(resource_link('Book details','https://doi.org/10.1007/978-1-4939-2818-7'),' · ',
      resource_link('Table of contents (PDF)','https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf')),
    shiny::p('Start with Chapters 3 and 4 for vector generalized linear and additive models. Chapters 5–7 cover reduced rank and constrained ordination. Chapter 8 introduces the R package.'),
    shiny::p('For the time series chapters, see Hyndman and Athanasopoulos, ',
      resource_link('Forecasting: Principles and Practice (3rd ed.)','https://otexts.com/fpp3/'),'.'),
    shiny::h2('Interactive GAITD demonstration'),
    shiny::p(resource_link('Explore GAITD distributions','https://frigau-gaitd.share.connect.posit.cloud/'),
      ' — Compare a parent distribution with a modified distribution. Watch what happens to the remaining probabilities when mass is added at a particular count.'),
    shiny::h2('Data and reproducible examples'),
    shiny::p('Four case studies use the following VGAM datasets. Open a dataset’s documentation to check its variables and sampling units.'),
    shiny::tags$ul(lapply(names(datasets),function(dataset)shiny::tags$li(
      resource_link(dataset,paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',dataset,'.html')),
      ' — ',datasets[[dataset]]))),
    shiny::p('Other lessons use datasets supplied with R, VGAMdata and VGAMextra, or simulate observations to illustrate a known model.'),
    shiny::tags$details(class='resource-requirements',shiny::tags$summary('Running the R examples'),
      shiny::p('Download the R script from the lesson and install the packages it uses. The generally-flated Poisson example simulates counts and maximizes the likelihood directly. It runs without the zfpoisson() family function.'),
      shiny::p('Keep the script, random seed and output of ',shiny::tags$code('sessionInfo()'),' together so you can check the R and package versions used in the analysis.')),
    workshop_resources(workshop)
  )
}

# Keep paper metadata in journal_papers, shared with the resource index.
chapter_papers <- list(
  smooth=c('gam_foundations','smooth','penalized','model_review','case_ecology'),
  categorical=c('nominal','case_ordinal'),
  reducedrank=c('reducedrank','rr_fit'),rcim='rcim',cqo='cqo',cao='cao',
  case_counts=c('families','case_counts','case_zeros','vglm_framework','validation'),
  capture='capture',vfl='vfl',gaitd=c('gaitd','flation'),drr=c('drr','gaitd'),
  boundary=c('boundary','inference'))

chapter_sources <- function(x) {
  pkg <- if(is.null(x$help_package))'VGAM' else x$help_package
  links <- setNames(chapter_help_url(x),paste(pkg,'·',x$help))
  if(grepl('Book|Yee [(]2015',x$book_ref))
    links <- c(links,'Yee (2015) · Book contents and section numbers'='https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf')
  for(key in names(chapter_papers))if(x$id %in% chapter_papers[[key]]){
    ref <- journal_papers[[key]]
    links <- c(links,setNames(paste0('https://doi.org/',ref[5]),paste(ref[2],ref[3])))
  }
  extra <- switch(x$id,
    r_basics=c('R · Annual discoveries'='https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/discoveries.html','R · Prediction'='https://stat.ethz.ch/R-manual/R-devel/library/stats/html/predict.lm.html'),
    design=c('R · Model matrices'='https://stat.ethz.ch/R-manual/R-devel/library/stats/html/model.matrix.html'),
    glm=c('R · Generalized linear models'='https://stat.ethz.ch/R-manual/R-devel/library/stats/html/glm.html'),
    flation=c('VGAM release notes · Availability of zfpoisson()'='https://cran.r-project.org/web/packages/VGAM/NEWS'),
    software=c('VGAM release notes'='https://cran.r-project.org/web/packages/VGAM/NEWS'),
    companions=c('VGAMdata'='https://cran.r-project.org/package=VGAMdata','VGAMextra'='https://cran.r-project.org/package=VGAMextra','svyVGAM'='https://cran.r-project.org/package=svyVGAM'))
  links <- c(links,x$reading_links,extra,
    setNames(if(pkg == 'stats') 'https://stat.ethz.ch/R-manual/R-devel/library/stats/html/00Index.html' else
      paste0('https://cran.r-project.org/web/packages/',pkg,'/refman/',pkg,'.html'),paste(pkg,'reference manual')))
  links[!duplicated(links)]
}

chapter_reading_ui <- function(x,workshop) {
  links <- chapter_sources(x)
  shiny::tagList(shiny::h2('Further reading'),shiny::p(x$book_ref),
    if(x$id %in% names(applied_studies)){
      s <- applied_studies[[x$id]]
      shiny::p(resource_link(s$paper,paste0('https://doi.org/',s$doi)),' · ',study_button(x$id))
    },
    workshop_citation(x$source,x$slide_pages,workshop),
    shiny::tags$ul(class='chapter-sources',lapply(seq_along(links),function(i)
      shiny::tags$li(resource_link(names(links)[i],links[i])))))
}

# The examples use public teaching data or stated probabilities, independently of the papers.
applied_studies <- list(
  nominal=list(
    title='Adolescent resilience and the reference group',
    paper='Neural correlates of resilience to trauma during adolescence',
    doi='10.1002/jcv2.70066',
    context='Researchers used multinomial regression in VGAM to compare several outcome groups with a resilient group. A coefficient describes a contrast with that reference. Would changing the reference also change which outcome the model predicts?',
    task='Use sepal width to predict species in the iris data. Fit the same model twice, changing only the reference species. Compare the coefficient headings and the largest difference between fitted probabilities.',
    code='library(VGAM)
# Refit with a different denominator and compare the fitted probabilities.
fit_species <- function(ref) {
  vglm(Species ~ Sepal.Width, multinomial(refLevel = ref), data = iris)
}
a <- fit_species("setosa")
b <- fit_species("virginica")
coef(a, matrix = TRUE)
coef(b, matrix = TRUE)
max(abs(fitted(a) - fitted(b)))',
    answer='The coefficients now compare species with virginica. The largest probability difference is essentially zero. Changing the reference rewrites the same fitted distribution. When reading the study, name both groups before interpreting a coefficient.'),
  zip=list(
    title='Bird surveys and missed detections',
    paper='Addressing widespread detection heterogeneity in avian occupancy modeling using passive acoustic surveys',
    doi='10.1093/ornithapp/duag006',
    context='A silent recorder could mean that birds were absent or that none were detected. The researchers used a zero-inflated beta-binomial model in VGAM. Five visits allow at most five detections, so the count has a fixed upper bound.',
    task='Suppose 80% of sites are occupied. At occupied sites, compare a fixed detection probability of 0.25 per visit with a probability that varies between sites according to a Beta(1, 3) distribution. Its mean is also 0.25. How often would all five visits be silent?',
    code='occupied <- 0.8
# Evaluate zero detections in five visits under two detection models.
fixed <- dbinom(0, size = 5, prob = 0.25)
varying <- VGAM::dbetabinom.ab(0, size = 5, shape1 = 1, shape2 = 3)
round((1 - occupied) + occupied * c(fixed = fixed, varying = varying), 3)',
    answer='The chance of silence rises from 0.390 to 0.500 at unchanged occupancy. Sites with low detection probabilities can produce many zeros. Compare the two routes to zero in the Poisson lesson, keeping in mind that the Poisson count has no upper bound.'),
  gaitd=list(
    title='Smoking duration and rounded reports',
    paper=journal_papers$drr[3],doi=journal_papers$drr[5],
    context='Yee, Frigau and Ma studied how reports can accumulate at preferred values and leave gaps nearby. Before choosing special counts for a regression, inspect the distribution of reported durations.',
    task='Count exact reports of 9, 10 and 11 years in VGAMdata. Repeat at 19, 20 and 21. Does the middle value stand out in both windows?',
    code='data("xs.nz", package = "VGAMdata")
years <- xs.nz$smokeyears
counts <- table(years, useNA = "no")
# Select year labels by name. Numeric indices would select positions.
counts[as.character(c(9:11, 19:21))]',
    answer='The two windows contain 86, 512 and 69 reports, then 62, 508 and 35. A spike at ten years is consistent with rounding, but the table cannot tell us which individuals rounded. Compare the raw and restricted samples in the GAITD lesson before attributing a gap to reporting behaviour.')
)

study_button <- function(id) {
  tags$button(type='button',class='math-link',`data-chapter`=chapter_index('companions'),
    `data-study-case`=id,'Try the R exercise')
}

study_readings <- function(registry) {
  tagList(p('Choose a study and try its R exercise. The examples use teaching data or hypothetical probabilities to isolate one modelling decision. They do not reproduce the published estimates.'),
    lapply(names(applied_studies),function(id){
      s <- applied_studies[[id]]
      index <- match(id,names(registry))
      tags$details(id=paste0('study-',id),class='ex-section study-reading',tags$summary(s$title),
        p(s$context),p(resource_link(s$paper,paste0('https://doi.org/',s$doi))),
        h3('Try it in R'),p(s$task),r_example_block(s$code),
        tags$details(class='explore-review',tags$summary('Check your interpretation'),p(s$answer)),
        tags$button(type='button',class='math-link',`data-chapter`=index,
          paste('Chapter',index,'·',chapter_display_title(registry[[id]]))))
    }))
}

vgam_release_note <- function() {
  div(class='callout',strong('Check which functions are available'),
    p('This session uses VGAM ',as.character(packageVersion('VGAM')),'. ',
      'VGAM 1.1-15 introduced ',tags$code('zfpoisson()'),' for zero-flated counts and randomized quantile residuals for ',
      tags$code('binomialff()'),'. The generally-flated regression lesson computes the likelihood directly, so it also runs with earlier releases.'),
    p('To check your own installation, run ',tags$code('packageVersion("VGAM")'),' and ',
      tags$code('"zfpoisson" %in% getNamespaceExports("VGAM")'),'.'),
    resource_link('VGAM release notes','https://cran.r-project.org/web/packages/VGAM/NEWS'))
}
