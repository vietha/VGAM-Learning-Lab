options(sass.cache = sass::sass_file_cache(tempdir()))
library(shiny)
library(VGAM)
library(bslib)
source('R/content.R', local=TRUE)
source('R/models.R', local=TRUE)
source('R/psi_models.R', local=TRUE)
source('R/foundations.R', local=TRUE)
source('R/model_map.R',local=TRUE)
source('R/conditional_spread.R',local=TRUE)
source('R/z-curriculum.R', local=TRUE)
source('R/zz-applications.R', local=TRUE)
source('R/zzz-workshop.R', local=TRUE)
source('R/public_resources.R', local=TRUE)
source('R/categorical_course.R', local=TRUE)
source('R/course_registry.R', local=TRUE)
source('R/learning_platform.R', local=TRUE)
source('R/model_search.R',local=TRUE)
source('R/editorial.R', local=TRUE)
source('R/chapter_layout.R', local=TRUE)
source('R/applied_labs.R',local=TRUE)
source('R/stopping_lab.R',local=TRUE)
source('R/visual_lessons.R',local=TRUE)
source('R/case_paths.R',local=TRUE)
source('R/explore_guides.R', local=TRUE)
source('R/teaching_visuals.R', local=TRUE)
source('R/reproduced_figures.R', local=TRUE)
source('R/gaitd_lesson.R', local=TRUE)
source('R/teaching_notes.R', local=TRUE)
source('R/terminology.R', local=TRUE)
source('R/series_theory.R',local=TRUE)
source('R/time_series.R',local=TRUE)
source('R/math_library.R',local=TRUE)
source('R/math_guides.R',local=TRUE)
source('R/theory_bridges.R',local=TRUE)
source('R/model_sequence.R',local=TRUE)
bridges <- build_bridges()
course_registry <- expand_theory(deepen_course(build_course_registry(chapters)))
course_registry <- model_sequence(course_registry)
course_registry <- append(course_registry, series_lessons(course_registry$glm),
                          after=match('boundary',names(course_registry)))
source('R/reading_order.R',local=TRUE)
course_registry <- add_model_review(arrange_course(course_registry))
chapters <- unname(course_registry)
course_order <- names(course_registry)
source('R/exercises.R',local=TRUE)
exercise_bank <- prepare_exercises(course_registry)
progress_id <- length(chapters)+3L
resources_id <- length(chapters) + 1L
finder_id <- length(chapters) + 2L
model_catalogue <- build_model_catalogue()
model_index <- finder_index(model_catalogue)
model_catalogue$Category <- vapply(paste(model_catalogue$Title, model_catalogue$Aliases), catalogue_category, character(1))

search_entries <- c(lapply(seq_along(chapters), function(i) {
  x <- chapters[[i]]
  aliases <- switch(x$id, case_counts='NB NB2 negative binomial overdispersion',
    boundary='HDE COPS COPSD WSDM Wald test', ordinal_families='propodds acat cratio sratio cumulative',
    zip='zero inflation ZIP', smooth='VGAM smoothing', ts_vol='ARCH GARCH volatility',
    vglm_framework='VGLM vector generalized linear model', '')
  list(chapter=i,title=chapter_display_title(x),
       keywords=paste(x$id,aliases,paste(x$help,collapse=' '),paste(names(x$stages),collapse=' ')),
       context=paste(c(x$subtitle,x$objectives,names(x$sections),x$code),collapse=' '))
}), lapply(seq_along(math_library), function(i) {
  m <- math_library[[i]]
  list(math=i,title=m$title,keywords='mathematical foundations',context=paste(m$opening,math_guides[[i]]$question,math_guides[[i]]$title))
}))

ui <- page_fluid(
  theme=bs_theme(version=5, bg='#ffffff', fg='#202733', primary='#17634b', base_font=font_collection('Inter','system-ui','sans-serif')),
  tags$head(tags$link(rel='icon',type='image/svg+xml',href='vgam-mark.svg'),
    tags$script(HTML(paste0('window.VGAM_TERMS=',jsonlite::toJSON(course_terms(),auto_unbox=TRUE),';'))),tags$link(rel='stylesheet', href='vendor/katex/katex.min.css'),tags$link(rel='stylesheet', href='style.css'),tags$script(src='vendor/katex/katex.min.js'),tags$script(src='vendor/katex/auto-render.min.js'),tags$script(src='app.js')),
  tags$a(class='skip-reading',href='#reading-main',onclick="event.preventDefault();document.getElementById('reading-main').focus()",'Skip to lesson'),
  tags$header(class='topbar',
    div(class='brand', tags$img(class='brandmark',src='vgam-mark.svg',alt=''),
      span(class='brand-name','VGAM',span(class='brand-light','Learning Lab'))),
    div(class='course-search',role='search',icon('magnifying-glass'),
      tags$input(id='course-query',type='search',role='combobox',autocomplete='off',
        placeholder='Search chapters, models and R functions…',
        `aria-label`='Search chapters, models and mathematical foundations',
        `aria-autocomplete`='list',`aria-controls`='course-results',`aria-expanded`='false'),
      div(id='course-results',role='listbox',hidden=NA,
          `data-index`=as.character(jsonlite::toJSON(search_entries,auto_unbox=TRUE)))),
    tags$nav(class='top-links', `aria-label`='Main navigation',
      tags$details(class='header-menu',
        tags$summary(icon('bars'),' Menu'),
        div(class='menu-items',
          math_button(0,'Mathematical Foundations'),
          actionButton('my_progress','My Progress',class='btn-resource'),
          actionButton('find_model','Find a model',class='btn-resource'),
          actionButton('resources','Resources',class='btn-resource'),
          tags$button(type='button',class='btn-resource',`data-dialog`='reading_settings',`aria-haspopup`='dialog','Settings'),
          tags$button(type='button',class='btn-resource',`data-dialog`='about_lab',`aria-haspopup`='dialog','About'))))),
  tags$dialog(id='reading_settings',class='lab-dialog',`aria-labelledby`='settings_title',
    h2(id='settings_title','Reading settings'),
    div(class='reading-tools',
      tags$label(`for`='reading_size','Text size'),
      tags$select(id='reading_size',tags$option(value='19','Comfortable'),tags$option(value='21','Large'),tags$option(value='23','Extra large')),
      tags$label(`for`='reading_tone','Background'),
      tags$select(id='reading_tone',tags$option(value='white','White'),tags$option(value='cream','Warm paper'))),
    p(class='reading-preview','A link function connects a distribution parameter to its predictor.'),
    p(class='muted','Changes apply immediately and are saved in this browser.'),
    div(class='dialog-actions',tags$button(type='button',id='reset_reading',class='btn-resource','Restore defaults'),
      tags$button(type='button',class='btn btn-primary',`data-close-dialog`='true','Done'))),
  tags$dialog(id='about_lab',class='lab-dialog',`aria-labelledby`='about_title',
    h2(id='about_title','About VGAM Learning Lab'),
    p('An independent guide to vector generalized linear and additive models in R. Explore the theory, fit models and reproduce the analyses with the VGAM package.'),
    tags$dl(tags$dt('Web development and learning content'),tags$dd('Ha Truong'),
      tags$dt('VGAM package author and maintainer'),tags$dd('Thomas W. Yee')),
    a('VGAM package documentation ↗',href='https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html',target='_blank',rel='noopener'),
    div(class='dialog-actions',tags$button(type='button',class='btn btn-primary',`data-close-dialog`='true','Close'))),
  math_dialog(),
  div(class='app-shell',
    tags$nav(class='book-sidebar',`aria-label`='Course chapters', uiOutput('chapter_nav'),
      div(class='sidebar-bottom',span(class='status-dot'), 'Explore, fit and interpret', tags$small('Theory · R examples · datasets'))),
    tags$main(id='reading-main',tabindex='-1',class='reading-main', uiOutput('page')),
    tags$aside(class='right-sidebar',div(class='sidebar-label','IN THIS CHAPTER'),uiOutput('chapter_contents'),tags$hr(),div(class='side-note','LEARN BY DOING',p('Change a parameter. Watch the model respond. Connect the output to the theory.')),uiOutput('source_note'))
  ),
  tags$footer('VGAM Learning Lab',span('An independent learning companion by Ha Truong'))
)

server <- function(input, output, session) {
  math_server(input,output)
  nb_predictors_server(input,output)
  stopping_server(input,output,current)
  trend_download <- trend_server(input,output,current)
  model_map_server(input,output,session)
  fraction_server(input,output)
  spread_server(input,output)
  chapter <- reactiveVal(1L)
  progress <- exercise_server(input,output,session,chapter,exercise_bank)
  observeEvent(input$my_progress,{chapter(progress_id);session$sendCustomMessage('scrollTop',TRUE)})
  observeEvent(input$chapter, { idx <- suppressWarnings(as.integer(input$chapter)); if(length(idx)==1 && !is.na(idx) && idx %in% seq_len(length(chapters)+2L)) {chapter(idx); session$sendCustomMessage('scrollTop',TRUE)} })
  observeEvent(input$previous, {chapter(max(1,chapter()-1)); session$sendCustomMessage('scrollTop',TRUE)})
  observeEvent(input$next_chapter, {chapter(min(length(chapters),chapter()+1)); session$sendCustomMessage('scrollTop',TRUE)})
  observeEvent(input$find_model, {chapter(finder_id); session$sendCustomMessage('scrollTop',TRUE)})
  observeEvent(input$resources, {chapter(resources_id); session$sendCustomMessage('scrollTop',TRUE)})
  observeEvent(input$restore_chapter, {req(length(input$restore_chapter)==1L);i<-match(input$restore_chapter,course_order);if(!is.na(i))chapter(i)}, ignoreInit=FALSE)
  observeEvent(chapter(), {if(chapter()<=length(chapters))session$sendCustomMessage('courseLocation',list(id=chapters[[chapter()]]$id))})
  chapter_key <- reactive({if(chapter()>length(chapters)) 'resources' else chapters[[chapter()]]$id})
  lab_kind <- reactive({if(chapter()>length(chapters)) 'none' else chapters[[chapter()]]$lab})
  current <- reactive({req(chapter()<=length(chapters)); chapters[[chapter()]]})
  output$chapter_nav <- renderUI({
    tagList(lapply(seq_along(chapters),function(i) {
      t <- progress$counts()[[i]]
      tagList(if(i==1L || chapters[[i]]$part!=chapters[[i-1L]]$part) div(class='nav-group',chapters[[i]]$part),
        tags$button(type='button',class=paste('chapter-link',if(chapter()==i)'active'),`data-chapter`=i,title=chapter_display_title(chapters[[i]]),`aria-current`=if(chapter()==i)'page',span(class='chapter-number',sprintf('%02d',i)),span(chapters[[i]]$title),span(class='done-mark',title=sprintf('%d / %d complete',t$n,t$total),if(t$n==t$total)'✓' else if(t$n>0||any(t$mistakes))'◐' else '○')))
    }),tags$button(type='button',class=paste('chapter-link',if(chapter()==finder_id)'active'),`data-chapter`=finder_id,span(class='chapter-number','⌕'),span('Find a model')), tags$button(type='button',class=paste('chapter-link',if(chapter()==resources_id)'active'),`data-chapter`=resources_id,span(class='chapter-number','↗'),span('References & resources')))
  })
  output$chapter_contents <- renderUI({
    if(chapter()>length(chapters))return(NULL)
    if(chapter_key()=='orientation'){
      links <- c(theory='Introduction','regression-questions'='Three questions','model-map'='Modelling map',
        capacity='Worked example',scope='Course scope',audience='Who this is for',outcomes='Learning outcomes',
        guide='Using the course',routes='Reading paths',check='Optional questions')
      return(tagList(lapply(names(links),function(id)a(links[[id]],href=paste0('#',id)))))
    }
    values<-if(chapter_key()=='boundary')c('Background'='background','Test Statistics'='statistics','Hauck–Donner Effect'='hde','HDE Detection'='detection','COPS / COPSD'='cops','WSDM'='wsdm','Examples'='examples','R & Exercises'='practice') else chapter_tab_spec(current())
    tagList(lapply(names(values),function(label)tags$a(href='#',`data-study-tab`=values[[label]],label)))
  })
  output$source_note <- renderUI({if(chapter()>length(chapters))return(NULL); x<-current(); tagList(div(class='sidebar-label','GO DEEPER'),a('Package reference ↗',href=chapter_help_url(x),target='_blank',rel='noopener'),a('VGAM reference manual ↗',href='https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html',target='_blank',rel='noopener'))})
  output$page <- renderUI({
    if(chapter()==progress_id)return(uiOutput('progress_body'))
    if(chapter()==resources_id) return(references_ui(chapters,workshop))
    if(chapter()==finder_id) return(model_finder_ui())
    x <- current()
    if(x$id=='orientation')return(course_cover(x,course_registry))
    content <- chapter_content(x)
    guide <- explore_guides[[x$id]]
    theory_ui <- if(x$id!='boundary') div(id='theory',
      theory_steps_ui(x,content$theory),
      theory_next_step(x))
    explore_ui <- tagList(if(!is.null(x$application))case_study_ui(x),
      if(!is.null(x$experiment))study_lab_ui('course_lab',x$experiment),
      if(chapter_key()=='categorical')categorical_probability_ui('cat_prob'),
      if(chapter_key()=='links')div(id='link-explorer',class='lab-card',tags$span(id='experiment'),span(class='eyebrow','FOLLOW THE TRANSFORMATION'),h2('Explore a link and its inverse'),
        p('The point moves on the curve as you change the predictor. Switch direction to see the same relationship read from the parameter scale or the predictor scale.'),
        div(class='lab-controls',selectInput('link_kind','Link',choices=setNames(names(link_specifications),vapply(link_specifications,`[[`,character(1),'label')),selected='logit'),selectInput('link_direction','Direction',choices=c('Inverse: predictor → parameter'='inverse','Forward: parameter → predictor'='forward')),sliderInput('link_eta','Predictor η',-3,3,0,step=.1)),
        plotOutput('link_plot',height='350px'),uiOutput('link_value'),
        h2('Put two links together'),p('This calculator uses chosen coefficients to evaluate a distribution at x. It does not estimate a model. In ZIP, the first predictor models structural-zero probability. In NB, the first models the mean.'),
        selectInput('linked_model','Two-parameter model',choices=c('ZIP · logit probability + log rate'='zip','NB · log mean + log size'='nb')),
        sliderInput('linked_x','Covariate x',-1,1,0,step=.1),div(class='lab-controls',numericInput('link_a0','Predictor 1 · intercept',-1,min=-2,max=2,step=.1),numericInput('link_a1','Predictor 1 · slope',-2,min=-2,max=2,step=.1),numericInput('link_b0','Predictor 2 · intercept',1,min=-2,max=2,step=.1),numericInput('link_b1','Predictor 2 · slope',2,min=-2,max=2,step=.1)),
        uiOutput('linked_steps'),plotOutput('linked_pmf',height='240px'),tags$details(tags$summary('R calculation for these controls'),r_example_block(textOutput('linked_code',inline=TRUE)))),
      if(lab_kind()!='none' && chapter_key()!='gaitd')div(id='experiment',class='lab-card',div(class='lab-heading',span(class='lab-icon','↗'),div(span(class='eyebrow','THE INTERACTIVE LAB'),h2(if(lab_kind()=='likelihood')'Locate the likelihood maximum' else if(lab_kind()=='irls')'Inspect the IRLS iterations' else if(chapter_key()=='smooth')'Let the relationship bend' else if(chapter_key()=='boundary')'Watch the Wald statistic turn' else if(chapter_key()=='vfl')'Mean and variance, side by side' else if(lab_kind() %in% c('gaitd','flation'))'Reshape a count distribution' else 'One dataset. Two ways to model it.'))),
        p(class='muted',if(lab_kind()=='likelihood')'Four fixed observations: 1, 3, 2 and 6. Change the candidate rate.' else if(lab_kind()=='irls')'Each step updates the intercept and slope using the same Poisson counts. The dot marks the selected step.' else if(chapter_key()=='smooth')'Compare 2, 4 and 8 degrees of freedom on the same simulated counts. Where does the smooth follow the dotted generating mean more closely than the Poisson GLM? Where does it start to follow noise?' else if(chapter_key()=='boundary')'Move the sample size to explore an intercept-only binomial model.' else if(chapter_key()=='vfl')'Hold the mean at 4 and reduce NB2 size from 2 to 1. Watch the zero probability. Switch to Mean–variance relationships and vary δ to see how a constant variance-to-mean ratio differs from constant size.' else if(lab_kind() %in% c('gaitd','flation'))'Hold the parent rate at 3. Start at δ = 0, then try 0.5 and −0.5. Compare the probability at zero with the parent distribution and look for compensating changes at positive counts.' else 'Hold the slope and sample size fixed. Compare structural-zero probabilities of 0.1 and 0.5. Check the observed zero percentage and which model has the lower AIC within each sample. Similar mean curves can hide different probabilities of zero.'),
        if(lab_kind()=='zip')tagList(div(class='lab-controls',sliderInput('pi','Structural-zero probability π',min=0.05,max=0.7,value=0.3,step=0.05),sliderInput('slope','Log-rate slope β₁',min=-1.5,max=1.5,value=0.8,step=0.1),selectInput('n','Observations',choices=c(200,600,1500),selected=600)),actionButton('resample','Generate another sample',class='btn-sm')),
        if(lab_kind()=='likelihood')sliderInput('likelihood_rate','Candidate Poisson rate λ',.2,8,3,step=.1),
        if(lab_kind()=='irls')tagList(sliderInput('irls_iteration','Inspect iteration',0,8,1,step=1),
          div(class='download-row',actionButton('irls_back','Previous step'),actionButton('irls_forward','Next step'),actionButton('irls_reset','Reset'))),
        if(chapter_key()=='smooth')sliderInput('smooth_df','Smooth degrees of freedom',2,10,4,step=1),
        if(chapter_key()=='vfl')tagList(selectInput('nb_view','Explore',choices=c('Same mean, different distributions'='distribution','Mean–variance relationships'='variance')), div(class='lab-controls',sliderInput('dispersion','VFL extra dispersion δ',0.1,6,2,step=0.1),sliderInput('mu','Mean μ',1,12,4,step=0.5),sliderInput('size','NB2 size κ',0.3,15,2,step=0.1))),
        if(chapter_key()=='gaitd')tagList(selectInput('gaitd_mode','Distribution experiment',choices=c('Zero modifications'='basic','Parametric inflation at 0, 5, 10'='parametric','Nonparametric inflation at 0, 5, 10'='nonparametric')),conditionalPanel("input.gaitd_mode == 'parametric'",sliderInput('component_rate','Inflation-component rate λᵢ',0.5,12,5,step=0.5)),conditionalPanel("input.gaitd_mode == 'nonparametric'",sliderInput('special_share','Share of added mass assigned to zero',0,1,0.5,step=0.05))),
        if(lab_kind() %in% c('gaitd','flation'))div(class='lab-controls',sliderInput('lambda','Parent rate λ',0.5,8,3,step=0.25),if(chapter_key()=='gaitd')sliderInput('mix','Total added probability ω',0,0.7,0.3,step=0.05) else sliderInput('delta','Flation δ',-1.5,1.5,0.3,step=0.1)),
        if(chapter_key()=='boundary')sliderInput('trials','Binomial trials n',20,500,100,step=10),
        plotOutput('lab_plot',height='370px'),if(lab_kind()=='irls')div(class='table-wrap',tableOutput('irls_table')),uiOutput('lab_numbers'),if(lab_kind()=='irls')uiOutput('irls_detail'),uiOutput('lab_warning'),
        if(lab_kind()=='zip')tags$details(tags$summary('Inspect the fitted coefficients and constraints'),verbatimTextOutput('model_output'))),
      if(chapter_key()=='gaitd')div(class='callout',strong('Explore the full distribution toolkit'),p('Continue through Thomas’s six examples, then return here to connect probability shapes to regression and inference.'),a('Open Thomas’s GAITD demo ↗',href='https://frigau-gaitd.share.connect.posit.cloud/',target='_blank',rel='noopener')),
      if(x$id=="vglm_framework")stopping_ui() else if(x$id %in% setdiff(trend_ids,"r_basics"))trend_ui(x$id) else if(!is.null(guide) && lab_kind()=='none' && !x$id %in% c('links','categorical'))core_explore_ui(x$id),
      applied_ui(x$id),visual_ui(x$id))
    examples_ui <- tagList(
      div(id='code',class='download-row',downloadButton('download_code',
        if(lab_kind()=='zip')'Chapter example · R script' else 'Download R script',class='btn-sm')),
      if(x$id %in% trend_ids)r_example_block(textOutput('trend_script',inline=TRUE)) else r_example_block(x$code),
      if(lab_kind()=='zip')div(class='download-row',downloadButton('download_data','Lab dataset · CSV'),downloadButton('download_lab','Current lab · R script'),tags$details(tags$summary('Dataset dictionary'),p('Simulated teaching data; not an observational study. x: covariate on [−1, 1]. lambda: generating Poisson component rate. y: observed ZIP count. Structural-zero probability is set by the lab control.'))))
    extra_practice <- if(chapter_key()=='glm')tagList(h2('Practice with warpbreaks'),p('The built-in warpbreaks data record the number of breaks in yarn during weaving, by wool type and tension. Fit a Poisson GLM, then inspect Pearson dispersion rather than assuming the Poisson variance is adequate. This is an observational comparison of recorded conditions; the formula alone does not establish causality.'),r_example_block('data(warpbreaks, package = "datasets")\nm <- glm(breaks ~ wool + tension, poisson(), data = warpbreaks)\nsummary(m)\n# A rough dispersion diagnostic (not a definitive test):\nsum(residuals(m, type = "pearson")^2) / df.residual(m)', label='R · built-in dataset'),downloadButton('download_real','warpbreaks · CSV'))
    if(!is.null(x$experiment))examples_ui <- study_code_ui('course_lab')
    else if(!is.null(x$application))examples_ui <- case_code_ui()
    reading_ui <- chapter_reading_ui(x,workshop)
    practice_ui <- div(id='check',uiOutput('course_exercise'),challenge_ui(x$id),path_ui(x$id),
      tags$details(class='ex-section',tags$summary('Optional practice · ungraded'),
        if(length(content$practice))chapter_sections_ui(content$practice) else chapter_tasks_ui(x),
        extra_practice))
    tagList(div(class='breadcrumb','THE FIELD GUIDE',span(' / '), x$part),
      div(class='chapter-meta',span(class='eyebrow',paste('CHAPTER',sprintf('%02d',chapter()))),span(paste('◷',x$time)),span(class='coverage-badge',if(x$id %in% c('vglm_framework','gam_foundations'))'Interactive lesson' else x$coverage)),
      h1(chapter_display_title(x)),
      div(class='chapter-introduction',p(class='chapter-intro',x$subtitle),p(x$introduction)),
      div(class='objectives',span(class='sidebar-label','WHAT YOU’LL LEARN'),tags$ul(lapply(x$objectives,tags$li))),
      prerequisite_ui(x,course_registry),
      div(class='study-tabs',
        if(x$id=='boundary')psi_ui(x,practice_ui)
        else bslib::navset_tab(id='study_tabs',selected='theory',
          bslib::nav_panel(names(chapter_tab_spec(x))[1],value='theory',theory_ui),
          if('application' %in% chapter_tab_spec(x))bslib::nav_panel('Application',value='application',chapter_application_ui(x,explore_ui,content$application,if(length(x$worked_sections))NULL else if(!is.null(x$experiment)||!is.null(x$application))examples_ui else application_code_panel(examples_ui)))
          else if('explore' %in% chapter_tab_spec(x))bslib::nav_panel('Explore',value='explore',explore_intro(guide),explore_ui,explore_review(x,guide),application_code_panel(examples_ui)),
          bslib::nav_panel('Exercises',value='practice',
            if(!any(c('application','explore') %in% chapter_tab_spec(x)))application_code_panel(examples_ui),practice_ui),
          bslib::nav_panel('References',value='reading',reading_ui))),
      div(class='chapter-footer',actionButton('previous','← Previous',disabled=if(chapter()==1)'disabled' else NULL),span(paste(chapter(),'of',length(chapters),'chapters')),actionButton('next_chapter',if(chapter()==length(chapters))'Review this chapter' else 'Next chapter →')))
  })
  seed <- reactiveVal(123L)
  observeEvent(input$resample,{seed(seed()+1L)})
  dataset <- reactive({req(input$n,input$pi,input$slope);simulate_counts(as.integer(input$n),input$pi,input$slope,seed())})
  fits <- reactive({fit_counts(dataset())})
  smoothed <- reactive({req(input$smooth_df); smoothing_example(input$smooth_df)})
  link_choice <- reactive({req(input$link_kind);link_specifications[[input$link_kind]]})
  output$link_plot <- renderPlot({
    req(input$link_eta,input$link_direction);spec<-link_choice();theta<-spec$inverse(input$link_eta)
    par(mar=c(4.5,4.5,1,1),bty='l',cex=1.1,col.axis='#303b48',col.lab='#303b48')
    if(input$link_direction=='inverse') {eta<-seq(-3,3,length.out=200);plot(eta,spec$inverse(eta),type='l',lwd=3,col='#175c48',xlab='Predictor η',ylab='Parameter θ');points(input$link_eta,theta,pch=19,col='#a45416',cex=1.4);abline(v=input$link_eta,h=theta,lty=3,col='#8894a3')}
    else {t<-sort(unique(c(seq(min(spec$range[1],theta),max(spec$range[2],theta),length.out=400),theta)));plot(t,spec$forward(t),type='l',lwd=3,col='#175c48',xlim=range(c(t,theta)),xlab='Parameter θ',ylab='Predictor η');points(theta,input$link_eta,pch=19,col='#a45416',cex=1.4);abline(v=theta,h=input$link_eta,lty=3,col='#8894a3')}
  },bg='white',res=110)
  output$link_value <- renderUI({req(input$link_eta);spec<-link_choice();theta<-spec$inverse(input$link_eta);tagList(math_block(spec$tex),div(class='callout',sprintf('η = %.3f maps back to θ = %.5f. Parameter domain: %s.',input$link_eta,theta,spec$domain)),r_example_block(sprintf('%s(%.3f, inverse = TRUE)  # %.5f\n%s(%.5f)  # %.3f',spec$r,input$link_eta,theta,spec$r,theta,input$link_eta)))})
  linked <- reactive({req(input$linked_model,input$linked_x,input$link_a0,input$link_a1,input$link_b0,input$link_b1);validate(need(all(abs(c(input$link_a0,input$link_a1,input$link_b0,input$link_b1))<=2),'Choose coefficients between −2 and 2.'));vglm_link_calculation(input$linked_model,input$linked_x,input$link_a0,input$link_a1,input$link_b0,input$link_b1)})
  output$linked_steps <- renderUI({
    v<-linked();first<-if(input$linked_model=='zip')'Structural-zero probability π' else 'Mean μ';second<-if(input$linked_model=='zip')'Poisson component rate λ' else 'Size κ'
    tagList(div(class='table-wrap',tags$table(class='learning-table',tags$thead(tags$tr(tags$th('Step'),tags$th('Predictor 1'),tags$th('Predictor 2'))),tags$tbody(
      tags$tr(tags$th('Linear predictor'),tags$td(sprintf('%.2f + (%.2f) × %.2f = %.3f',input$link_a0,input$link_a1,input$linked_x,v$eta1)),tags$td(sprintf('%.2f + (%.2f) × %.2f = %.3f',input$link_b0,input$link_b1,input$linked_x,v$eta2))),
      tags$tr(tags$th('Inverse link'),tags$td(if(input$linked_model=='zip')'plogis(η₁)' else 'exp(η₁)'),tags$td('exp(η₂)')),
      tags$tr(tags$th('Parameter value'),tags$td(sprintf('%s = %.4f',first,v$first)),tags$td(sprintf('%s = %.4f',second,v$second)))
    ))),math_block(if(input$linked_model=='zip')sprintf('\\operatorname{E}(Y\\mid x)=(1-%.4f)\\times %.4f=%.4f',v$first,v$second,v$mean) else sprintf('\\operatorname{E}(Y\\mid x)=\\mu=%.4f,\\qquad\\operatorname{Var}(Y\\mid x)=%.4f',v$mean,v$variance)),p(sprintf('Predicted zero probability: %.4f. These are distribution-level quantities; an individual observed count need not equal the mean.',v$pzero)))
  })
  output$linked_code <- renderText({
    v<-linked()
    lines<-c(sprintf('x <- %.2f',input$linked_x),sprintf('eta1 <- %.2f + (%.2f)*x',input$link_a0,input$link_a1),sprintf('eta2 <- %.2f + (%.2f)*x',input$link_b0,input$link_b1),
      if(input$linked_model=='zip')c('pi <- plogis(eta1)','lambda <- exp(eta2)','(1 - pi)*lambda') else c('mu <- exp(eta1)','kappa <- exp(eta2)','mu + mu^2/kappa'))
    paste(lines,collapse='\n')
  })
  output$lab_plot <- renderPlot({
    par(mar=c(4.8,4.8,1.5,1),fg='#303b48',col.axis='#303b48',col.lab='#303b48',family='sans',bty='l',cex=1.15)
    green <- '#17634b'; gold <- '#d39543'
    if(lab_kind()=='likelihood') {
      req(input$likelihood_rate);y<-c(1,3,2,6);rate<-seq(.2,8,length.out=200);ll<-vapply(rate,function(r)sum(dpois(y,r,log=TRUE)),numeric(1));plot(rate,ll,type='l',lwd=3,col=green,xlab='Candidate rate λ',ylab='Log likelihood');abline(v=mean(y),lty=2,col='#607084');points(input$likelihood_rate,sum(dpois(y,input$likelihood_rate,log=TRUE)),pch=19,col=gold,cex=1.5)
    } else if(lab_kind()=='irls') {
      req(input$irls_iteration);trace<-poisson_irls_trace();plot(trace$iteration,trace$loglik,type='b',pch=16,col=green,lwd=2,xlab='IRLS iteration',ylab='Log likelihood');points(trace$iteration[input$irls_iteration+1L],trace$loglik[input$irls_iteration+1L],pch=19,col=gold,cex=1.8)
    } else if(lab_kind()=='zip'){
      d<-dataset(); f<-fits();plot(d$x,d$y,pch=16,col=adjustcolor(green,alpha.f=0.19),xlab='Predictor x',ylab='Observed count / expected count');lines(f$grid$x,f$zip_mean,col=green,lwd=3);lines(f$grid$x,f$poisson_mean,col=gold,lwd=3,lty=2);legend('topleft',c('VGLM · ZIP mean','GLM · Poisson mean'),col=c(green,gold),lty=c(1,2),lwd=3,bty='n')
    } else if(chapter_key()=='smooth'){
      f<-smoothed();plot(f$data$x,f$data$y,pch=16,col=adjustcolor(green,.15),xlab='Predictor x',ylab='Observed / expected count');lines(f$grid$x,f$smooth,col=green,lwd=3);lines(f$grid$x,f$straight,col=gold,lwd=2,lty=2);lines(f$grid$x,f$truth,col='#7486a2',lty=3,lwd=2);legend('topleft',c('VGAM smooth','GLM straight effect','Generating mean'),col=c(green,gold,'#7486a2'),lty=c(1,2,3),lwd=2,bty='n')
    } else if(chapter_key()=='vfl'){
      req(input$mu,input$size);if(identical(input$nb_view,'variance')) { req(input$dispersion);m<-seq(0,12,length.out=150);matplot(m,cbind(m,m+m^2/input$size,m*(1+input$dispersion)),type='l',lwd=3,lty=c(3,2,1),col=c('#607084',gold,green),xlab='Conditional mean μ',ylab='Conditional variance');legend('topleft',c('Poisson','NB · constant size κ','VFL · constant δ'),col=c('#607084',gold,green),lty=c(3,2,1),lwd=2,bty='n');return(invisible(NULL)) };y<-0:ceiling(qnbinom(.995,mu=input$mu,size=input$size));matplot(y,cbind(dpois(y,input$mu),dnbinom(y,mu=input$mu,size=input$size)),type='l',lty=c(2,1),lwd=3,col=c(gold,green),xlab='Count y',ylab='Probability');legend('topright',c('Poisson','Negative binomial'),lty=c(2,1),col=c(gold,green),lwd=3,bty='n')
    } else if(lab_kind() %in% c('gaitd','flation')){
      req(input$lambda);
      if(chapter_key()=='gaitd' && !is.null(input$gaitd_mode) && input$gaitd_mode!='basic') {
        req(input$mix,input$component_rate,input$special_share)
        g<-gaitd_inflation(input$lambda,input$mix,input$component_rate,input$special_share,input$gaitd_mode)
        matplot(g$y,cbind(g$parent,g$modified),type='b',pch=c(1,16),lty=c(2,1),col=c(gold,green),lwd=2,xlab='Count y',ylab='Probability');legend('topright',c('Parent Poisson','Inflated at {0, 5, 10}'),col=c(gold,green),lty=c(2,1),bty='n');return(invisible(NULL))
      }; y<-0:ceiling(qpois(.999,input$lambda));p<-dpois(y,input$lambda)
      if(chapter_key()=='gaitd'){req(input$mix);altered<-VGAM::dzipois(y,lambda=input$lambda,pstr0=input$mix);other<-ifelse(y==0,0,p/(1-p[1]));labels<-c('Parent Poisson','Zero-inflated','Zero-truncated');m<-cbind(p,altered,other)}else{req(input$delta);p0<-exp(-input$lambda*exp(-input$delta));altered<-ifelse(y==0,p0,(1-p0)*p/(1-p[1]));labels<-c('Parent Poisson','Zero-altered');m<-cbind(p,altered)}
      matplot(y,m,type='b',pch=c(1,16,2),lty=c(2,1,3),col=c(gold,green,'#6f82a4'),lwd=2,xlab='Count y',ylab='Probability');legend('topright',labels,col=c(gold,green,'#6f82a4')[seq_along(labels)],lty=seq_along(labels),bty='n')
    } else if(chapter_key()=='boundary'){req(input$trials);d<-wald_curve(input$trials);plot(d$beta,d$z,type='l',lwd=3,col=green,xlab='Estimated log odds',ylab='Wald z statistic');abline(h=0,v=0,col='#ccd7ce',lty=2)}
  },bg='#ffffff',res=110)
  output$lab_numbers <- renderUI({
    metric<-function(label,value)div(class='metric',span(label),strong(value))
    if(lab_kind()=='likelihood') {req(input$likelihood_rate);div(class='callout',sprintf('At λ = %.2f: log likelihood = %.4f, score U(λ) = %.4f. The maximum occurs at λ = 3.',input$likelihood_rate,sum(dpois(c(1,3,2,6),input$likelihood_rate,log=TRUE)),12/input$likelihood_rate-4))}
    else if(lab_kind()=='irls') {req(input$irls_iteration);r<-poisson_irls_trace()[input$irls_iteration+1L,];div(class='callout',sprintf('Iteration %d: intercept %.5f, slope %.5f. Maximum absolute score component: %.6f.',r$iteration,r$intercept,r$slope,r$score_max))}
    else if(lab_kind()=='zip'){d<-dataset();f<-fits();div(class='metrics',metric('Observed zeros',sprintf('%.1f%%',100*mean(d$y==0))),metric('Poisson AIC',round(AIC(f$pois),1)),metric('ZIP AIC',round(AIC(f$zip),1)))}
    else if(chapter_key()=='smooth')div(class='callout','The dotted blue curve is the known generating mean. Increasing degrees of freedom adds flexibility; agreement with training data alone does not demonstrate better prediction.')
    else if(chapter_key()=='vfl'){req(input$mu,input$size);tagList(if(identical(input$nb_view,'variance')) {req(input$dispersion);div(class='callout',sprintf('At μ = %.1f: constant-κ NB variance = %.2f; constant-δ VFL variance = %.2f. The VFL implied size is κ = μ/δ = %.2f.',input$mu,input$mu+input$mu^2/input$size,input$mu*(1+input$dispersion),input$mu/input$dispersion))},div(class='metrics',metric('Mean',input$mu),metric('Poisson variance',input$mu),metric('NB2 variance',round(input$mu+input$mu^2/input$size,2))))}
    else if(lab_kind() %in% c('gaitd','flation')){req(input$lambda);
      if(chapter_key()=='gaitd' && !is.null(input$gaitd_mode) && input$gaitd_mode!='basic') {
        req(input$mix,input$component_rate,input$special_share);g<-gaitd_inflation(input$lambda,input$mix,input$component_rate,input$special_share,input$gaitd_mode)
        return(tagList(div(class='callout',sprintf('Total added mass ω = %.2f. The remaining %.2f stays with the parent distribution. These are selected probabilities, not fitted estimates.',input$mix,1-input$mix)),div(class='table-wrap',tags$table(class='learning-table',tags$thead(tags$tr(tags$th('Special value'),tags$th('Share within component'),tags$th('Added probability'))),tags$tbody(lapply(seq_along(g$special),function(i)tags$tr(tags$td(g$special[i]),tags$td(round(g$weights[i],4)),tags$td(round(input$mix*g$weights[i],4)))))))))
      };div(class='metrics',metric('Parent P(Y = 0)',round(exp(-input$lambda),3)),metric('Modified P(Y = 0)',round(if(chapter_key()=='gaitd'){req(input$mix);input$mix+(1-input$mix)*exp(-input$lambda)}else{req(input$delta);exp(-input$lambda*exp(-input$delta))},3)))}
    else if(chapter_key()=='boundary')div(class='callout','Notice the turnover: the absolute Wald statistic eventually decreases near the extremes, even as the estimated log odds move farther from zero. Endpoints are excluded because their MLE is infinite.')
  })
  output$lab_warning <- renderUI({if(lab_kind()!='zip')return(NULL); f<-fits(); if(length(f$warnings))div(class='callout',strong('Fit messages'),tags$ul(lapply(f$warnings,tags$li)),p('Inspect these messages before interpreting the fit.'))})
  output$irls_table <- renderTable({req(input$irls_iteration);head(poisson_irls_trace(),input$irls_iteration+1L)},digits=5)
  output$model_output <- renderPrint({f<-fits();cat('ZIP coefficients (columns identify linked parameters)\n');print(coef(f$zip,matrix=TRUE));cat('\nZIP constraints\n');print(VGAM::constraints(f$zip));cat('\nPoisson GLM coefficients\n');print(coef(f$pois))})
  reproduced_figures_server()
  gaitd_teaching_server('gaitd_teach')
  categorical_probability_server('cat_prob')
  series_demo_server(input,output)
  study_lab_server('course_lab',current)
  model_finder_server(input,output,session,course_registry)
  application_server(input, output, session, current)
  psi_server(input, output, session, current)
  visual_server(input,output,chapter_key)
  path_server(input,output,chapter_key)
  foundation_server(input,output,session)
  applied_server(input,output,session,chapter_key)
  core_explore_server(input, output, session, current)
  output$download_real <- downloadHandler(filename=function()'warpbreaks.csv',content=function(file)write.csv(datasets::warpbreaks,file,row.names=FALSE))
  output$download_code <- downloadHandler(filename=function()paste0('vgam-chapter-',chapter(),'.R'),content=function(file)writeLines(if(current()$id %in% trend_ids)trend_download() else current()$code,file))
  output$download_data <- downloadHandler(filename=function()'vgam-lab-data.csv',content=function(file)write.csv(dataset(),file,row.names=FALSE))
  output$download_lab <- downloadHandler(filename=function()'vgam-live-lab.R',content=function(file)writeLines(c('library(VGAM)',sprintf('set.seed(%d)',seed()),sprintf('d <- data.frame(x = runif(%d, -1, 1))',as.integer(input$n)),sprintf('d$lambda <- exp(1 + (%s) * d$x)',input$slope),sprintf('d$y <- rzipois(nrow(d), lambda = d$lambda, pstr0 = %s)',input$pi),'pois <- glm(y ~ x, poisson(), data = d)','zip <- vglm(y ~ x, zipoisson(), data = d)','coef(zip, matrix = TRUE)','AIC(pois); AIC(zip)'),file))
}
shinyApp(ui, server)
