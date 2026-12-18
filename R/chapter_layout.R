# Give each piece of chapter content one home; tabs represent different learner tasks.
chapter_content <- function(x) {
  names_all<-names(x$sections)
  application<-as.character(x$worked_sections);practice<-grep('Practice the reasoning',names_all,value=TRUE)
  if(!is.null(x$experiment))application<-intersect(c('Application and interpretation','Diagnostics and limitations'),names_all)
  legacy_theory<-switch(x$id,
    case_counts='3 · Specify and fit two complete distributions',
    case_zeros='3 · Fit competing explanations',
    case_ordinal='2 · Translate order into cumulative probabilities',
    case_ecology=c('2 · Start with a linear effect on the log-odds scale','3 · Allow a smooth predictor'),NULL)
  if(!is.null(x$application))application<-setdiff(names_all,c(legacy_theory,practice,x$teaching_section_names))
  list(theory=x$sections[setdiff(names_all,c(application,practice))],
       application=x$sections[application],practice=x$sections[practice])
}
chapter_tab_spec <- function(x) {
  if(x$id=='r_basics')return(c('Guided lesson'='theory','Exercises'='practice','References'='reading'))
  fitted<-length(x$worked_sections)>0||!is.null(x$experiment)||!is.null(x$application)||x$lab %in% c('zip','smooth')
  explorer<-x$lab!='none'||x$id %in% c(trend_ids,'links','constraints','design','inference','reducedrank','software','families','categorical')
  c('Theory'='theory',if(fitted)c('Application'='application') else if(explorer)c('Explore'='explore'),
    'Exercises'='practice','References'='reading')
}
chapter_sections_ui <- function(sections) shiny::tagList(lapply(names(sections),function(title)
  shiny::tagList(shiny::h2(public_section_title(title)),render_lesson_section(sections[[title]]))))
chapter_application_ui <- function(x,lab,sections,code=NULL) {
  before<-sections[setdiff(names(sections),c('Diagnostics and limitations'))]
  after<-sections[intersect('Diagnostics and limitations',names(sections))]
  shiny::tagList(chapter_sections_ui(before),lab,chapter_sections_ui(after),code)
}
# Lessons without a separate lab keep the script beside the exercises.
theory_next_step <- function(x) {
  tabs <- chapter_tab_spec(x)
  if ('explore' %in% tabs)
    return(tags$button(type='button',class='btn btn-primary',`data-study-tab`='explore','Try the experiment →'))
  if ('application' %in% tabs)
    return(tags$button(type='button',class='btn btn-primary',`data-study-tab`='application','Open application →'))
  task <- switch(x$id,
    vglm_framework='Apply the two-equation model to stopping distance. In the cars example, match each column of eta to the mean or log standard deviation. Why does only one column need exp()?',
    drr='Inspect the nonzero rows of H_C1 and H_C2. Predict the result of crossprod(H_C1, H_C2) before running it.',
    companions='Check which packages are available with requireNamespace(). Choose one of the published studies above and identify the package it needs.')
  tagList(p(task),tags$button(type='button',class='btn btn-primary',
    `data-study-tab`='practice',`data-open-code`='true','Open R code and exercises →'))
}

application_code_panel <- function(code) shiny::tags$details(class='application-code',
  shiny::tags$summary('View R code'),code)
study_code_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::tagList(
    shiny::downloadButton(ns('script'),'Download R script'),
    application_code_panel(r_example_block(shiny::textOutput(ns('code'),inline=TRUE))),shiny::uiOutput(ns('extra_examples')))
}
case_code_ui <- function() shiny::tagList(
  shiny::downloadButton('download_case_script','Download R script'),
  application_code_panel(r_example_block(shiny::textOutput('case_script_code',inline=TRUE))))

r_example_block <- function(content,label='R') {
  shiny::div(class='code-block',
    shiny::div(class='code-toolbar',shiny::span(label),
      shiny::tags$button(type='button',class='copy-code','Copy code')),
    shiny::tags$pre(.noWS='inside',shiny::tags$code(.noWS='inside',content)))
}
