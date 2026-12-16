# Figures are rendered from package data or VGAM probability functions, never slide pixels.
figure_script <- function(key) {
  stopifnot(key %in% c('empirical','operators','mixtures','sleep','smoking'))
  code<-readLines('www/examples/figures/gaitd-figures.R',warn=FALSE)
  code[grepl('^figure <- ',code)]<-paste0('figure <- "',key,'"')
  paste(code,collapse='\n')
}
figure_computation <- function(key,draw=FALSE) {
  code<-figure_script(key)
  if(!draw)code<-sub('draw\\(\\)\\s*$','',code)
  env<-new.env(parent=globalenv());invisible(capture.output(eval(parse(text=code),env)))
  list(data=env$figure_data,note=env$note,draw=env$draw,fit=env$fit,script=code)
}
reproduced_figure_ui <- function(key) {
  ns<-shiny::NS(paste0('figure_',key))
  shiny::tagList(shiny::tags$figure(class='reproduced-figure',
    shiny::plotOutput(ns('plot'),height=if(key %in% c('operators','mixtures'))'580px' else '400px'),
    shiny::tags$figcaption(shiny::uiOutput(ns('provenance')))),
    shiny::div(class='download-row',shiny::downloadButton(ns('script'),'Figure code · R'),shiny::downloadButton(ns('data'),'Plotted data · CSV')))
}
reproduced_figures_server <- function() {
  for(key in c('empirical','operators','mixtures','sleep','smoking'))local({
    selected<-key
    shiny::moduleServer(paste0('figure_',selected),function(input,output,session){
      computed<-shiny::reactive(figure_computation(selected))
      output$plot<-shiny::renderPlot({computed()$draw()},res=120)
      output$provenance<-shiny::renderUI(shiny::p(computed()$note))
      output$script<-shiny::downloadHandler(filename=function()paste0('gaitd-',selected,'.R'),content=function(file)writeLines(figure_script(selected),file))
      output$data<-shiny::downloadHandler(filename=function()paste0('gaitd-',selected,'.csv'),content=function(file)write.csv(computed()$data,file,row.names=FALSE))
    })
  })
}
