# Explanatory probability construction, source-led real example and reading flow.
source('app.R')
stopifnot(setequal(names(teaching_profiles()),setdiff(course_order,c('gaitd','model_review',names(series_specs())))))
for(id in names(teaching_profiles())) {
  x<-course_registry[[id]];parts<-chapter_content(x)
  stopifnot(all(x$teaching_section_names %in% names(parts$theory)))
  p<-teaching_profiles()[[id]]
  if(!is.null(p$figure))stopifnot(file.exists(file.path('www','teaching-figures',paste0(p$figure,'.svg'))))
}
for(parent in c('NB','Poisson'))for(mu in c(6,10,14))for(size in c(2,20))
  for(op in c('parent','inflation','deflation','alteration','truncation','combined'))for(intensity in c(.05,1)){
    r<-gaitd_lesson_distribution(parent,mu,size,op,intensity)
    stopifnot(min(r$probability)>=0,abs(sum(r$probability)-1)<1e-7)
    if(length(r$T))stopifnot(all(r$probability[r$y %in% r$T]==0))
    if(length(r$A))stopifnot(abs(sum(r$probability[r$y %in% r$A])-r$alpha)<1e-12)
    if(length(r$I))stopifnot(abs(sum(r$probability[r$y %in% r$I]-r$baseline[r$y %in% r$I])-r$phi)<1e-12)
    if(length(r$D))stopifnot(abs(sum(r$baseline[r$y %in% r$D]-r$probability[r$y %in% r$D])-r$psi)<1e-12)
  }
# Exact finite table published in the workshop, with independent-observation frequency weights.
d<-read.csv('www/data/workshop-sleep.csv')
stopifnot(sum(d$frequency)==10264,abs(weighted.mean(d$hours,d$frequency)-7.29696)<1e-5)
r<-run_study('gaitd_sleep','5');stopifnot(is.null(r$error))
stopifnot(which.max(r$comparison$Log_likelihood)==5L,
  abs(r$comparison$Log_likelihood[5]+15711.94)<.02,
  abs(r$parameter_summary$Value[4]-.1568049)<1e-5,
  abs(sum(r$predicted)-1)<1e-10)
# Verify the grouped-frequency fit is the same likelihood as the expanded source observations.
sleep<-data.frame(hours=rep(d$hours,d$frequency));m<-5L
truncated<-c(0:(3*m-1),setdiff((3*m):(12*m),(3:12)*m))
f<-vglm(I(m*hours)~1,gaitdpoisson(truncate=truncated,max.support=12*m,i.mlm=8*m),
  offset=rep(log(m),nrow(sleep)),data=sleep)
stopifnot(abs(as.numeric(logLik(f))-as.numeric(logLik(r$fit)))<1e-5)
budget<-gaitd_budget_example()
stopifnot(budget$Final_probability[budget$Count==0]==0,
  budget$Final_probability[budget$Count==1]==.1)
shiny::testServer(gaitd_teaching_server,{
  session$setInputs(parent='NB',mu=10,size=10,operation='combined',intensity=.6)
  stopifnot(abs(sum(law()$probability)-1)<1e-10,grepl('sets are disjoint',output$explanation$html,fixed=TRUE))
})
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('gaitd'))
  html<-output$page$html
  stopifnot(grepl('gaitd_teach-operation',html,fixed=TRUE),grepl('gaitd-heaping.svg',html,fixed=TRUE),
    grepl('figure_sleep-plot',html,fixed=TRUE),!grepl('id="gaitd_mode"',html,fixed=TRUE))
})
cat('Teaching plots, GAITD probability identities and the reproduced workshop sleep analysis passed.\n')

stopifnot(length(math_library)==12, length(math_guides)==length(math_library), length(bridges)==48)
shiny::testServer(server,{
  for(i in seq_along(math_library)){
    session$setInputs(math_topic=i)
    lesson <- xml2::read_html(output$math_content$html)
    links <- xml2::xml_find_all(lesson,"//ul[@class='math-sources']/li/a")
    stopifnot(length(links)==2,all(startsWith(xml2::xml_attr(links,'href'),'https://')),
              xml2::xml_attr(links[1],'href')==math_guides[[i]]$url,
              length(xml2::xml_find_all(lesson,'//*[@data-tex]'))==2,
              tail(xml2::xml_text(xml2::xml_find_all(lesson,'//h3')),1)=='Further reading')
  }
})
for(x in chapters) {
  stopifnot(grepl('data-math=',as.character(math_links(x$id)),fixed=TRUE))
  if(x$id %in% names(bridges)){
    theory <- chapter_content(x)$theory
    if(x$id %in% c('glm','gam_foundations')){
      html <- paste(as.character(chapter_sections_ui(theory)),collapse='')
      panel <- paste(as.character(trend_ui(x$id)),collapse='')
      stopifnot(!grepl('id="trend_plot"',html,fixed=TRUE),grepl('id="trend_plot"',panel,fixed=TRUE),grepl('id="trend_table"',panel,fixed=TRUE),
        grepl(if(x$id=='glm')'Linear model (LM)' else 'Generalized additive model (GAM)',names(theory),fixed=TRUE) |> any())
    }
    else stopifnot(bridges[[x$id]]$title %in% names(theory))
  }
}
pdf(NULL)
set.seed(385)
initial_seed <- .Random.seed
for(lesson in math_library)for(a in lesson$limits[1:3])
  stopifnot(all(is.finite(math_calculate(lesson,a))),identical(initial_seed,.Random.seed))
dev.off()
