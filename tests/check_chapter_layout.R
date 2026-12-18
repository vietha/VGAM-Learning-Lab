# Every section has exactly one home; code and fitted analysis each render once.
source('app.R')
stopifnot(setequal(names(explore_guides),names(Filter(function(x)'explore' %in% chapter_tab_spec(x),course_registry))))
for(x in chapters){
  stopifnot(is.character(x$introduction),nchar(x$introduction)>100)
  if(x$id!='orientation') stopifnot(endsWith(x$subtitle,'?'))
  content<-chapter_content(x)
  stopifnot(all(match(x$prerequisite_ids,course_order)<match(x$id,course_order)))
  if(x$id!='boundary'){
    stopifnot(identical(unlist(x$stages,use.names=FALSE),setdiff(names(content$theory),'Review question')))
    rendered <- paste(as.character(theory_steps_ui(x,content$theory)),collapse='')
    for(i in seq_along(x$stages)){
      anchor <- paste0('lesson-',x$id,'-',i)
      stopifnot(grepl(paste0('id="',anchor,'"'),rendered,fixed=TRUE),
                grepl(paste0('data-lesson-target="',anchor,'"'),rendered,fixed=TRUE))
    }
  }
  assigned<-unlist(lapply(content,names),use.names=FALSE)
  stopifnot(!anyDuplicated(assigned),setequal(assigned,names(x$sections)))
  spec<-chapter_tab_spec(x)
  stopifnot(!all(c('application','explore') %in% spec))
  stopifnot(!'examples' %in% spec)
  if(is.null(x$experiment)&&is.null(x$application)&&x$lab=='none'&&!x$id %in% c('glm','gam_foundations','links','vglm_framework','constraints','design','inference','reducedrank','software','families','categorical'))stopifnot(!'explore' %in% spec)
}
x<-course_registry$nominal;parts<-chapter_content(x)
stopifnot(all(c('Model and assumptions','Mathematical formulation','Numerical example') %in% names(parts$theory)),
  setequal(names(parts$application),c('Application and interpretation','Diagnostics and limitations')))
shiny::testServer(server,{
  for(id in names(explore_guides)){
    session$setInputs(chapter=chapter_index(id))
    guide <- explore_guides[[id]]
    doc <- xml2::read_html(output$page$html)
    panel <- xml2::xml_find_first(doc,'//div[@data-value="explore"]')
    anchor <- xml2::xml_attr(xml2::xml_find_first(panel,'.//button[@data-lesson-target]'),'data-lesson-target')
    stopifnot(length(xml2::xml_find_all(panel,'.//section[@class="explore-guide"]//li'))==2,
      grepl(guide$interpretation,xml2::xml_text(panel),fixed=TRUE),
      identical(anchor,paste0('lesson-',id,'-',guide$stage)),
      anchor %in% xml2::xml_attr(xml2::xml_find_all(doc,'//div[@id="theory"]//h2'),'id'),
      !grepl('Open R example',xml2::xml_text(panel)))
  }
  session$setInputs(chapter=chapter_index('nominal'))
  html<-output$page$html
  positions<-vapply(c('class="chapter-introduction"','WHAT YOU’LL LEARN','class="source-context"'),function(text)regexpr(text,html,fixed=TRUE)[1],integer(1))
  stopifnot(!grepl("chapter-terminology",html,fixed=TRUE),all(positions>0),all(diff(positions)>0))
  stopifnot(!grepl('data-value="examples"',html,fixed=TRUE),grepl('View R code',html,fixed=TRUE),!grepl('Worked Application',html,fixed=TRUE),
    !grepl('data-value="explore"',html,fixed=TRUE),
    length(gregexpr('Use all 150 iris flowers',html,fixed=TRUE)[[1]])==1,
    length(gregexpr('id="course_lab-run"',html,fixed=TRUE)[[1]])==1,
    length(gregexpr('id="course_lab-code"',html,fixed=TRUE)[[1]])==1,
    length(gregexpr('id="course_lab-script"',html,fixed=TRUE)[[1]])==1)
  for (id in c('r_basics','links','glm','gam_foundations','likelihood','irls','vglm_framework','constraints','design','inference','reducedrank','drr','companions','families','categorical','software')) {
    session$setInputs(chapter=chapter_index(id))
    html <- output$page$html
    if(id=='r_basics'){
      stopifnot(grepl('Guided lesson',html),!grepl('data-value="explore"',html,fixed=TRUE))
      placements <- c(trend_raw=2,trend_coef=4,trend_year=5,trend_plot=5,trend_residuals=6)
      lesson <- xml2::read_html(html)
      for(control in names(placements)){
        node <- xml2::xml_find_all(lesson,sprintf('//*[@id="%s"]',control))
        stage <- placements[[control]]
        stopifnot(length(node)==1,xml2::xml_attr(xml2::xml_find_first(node,'ancestor::section[@class="lesson-step"][1]/h2'),'id')==paste0('lesson-r_basics-',stage))
      }
    }
    expected <- if ('explore' %in% chapter_tab_spec(course_registry[[id]])) 'explore' else 'practice'
    doc <- xml2::read_html(html)
    next_step <- xml2::xml_find_first(doc, '//*[@id="theory"]//button[@data-study-tab]')
    stopifnot(xml2::xml_attr(next_step,'data-study-tab')==expected)
    if(expected=='practice') stopifnot(
      xml2::xml_attr(next_step,'data-open-code')=='true',
      length(xml2::xml_find_all(doc,'//div[@data-value="practice"]//details[@class="application-code"]'))==1)
    node <- xml2::xml_find_all(doc, '//*[@id="download_code"]')
    stopifnot(length(node)==1, !grepl('data-value="examples"',html,fixed=TRUE),
      xml2::xml_attr(xml2::xml_find_first(node,'ancestor::div[@data-value][1]'),'data-value')==expected,
      grepl('View R code',html,fixed=TRUE),grepl('Copy code',html,fixed=TRUE))
  }
})
shiny::testServer(study_lab_server,args=list(current=shiny::reactive(course_registry$partial_po)),{
  session$setInputs(setting='partial',run=0)
  stopifnot(identical(output$code,study_script('partial_po','partial')))
  session$setInputs(setting='nonparallel')
  stopifnot(identical(output$code,study_script('partial_po','nonparallel')))
  session$setInputs(run=1,view='probability')
  stopifnot(grepl('sum to one',output$plot_guide))
  session$setInputs(view='residual')
  stopifnot(grepl('raw differences',output$plot_guide))
  stopifnot(identical(output$code,valid()$code))
})
cat('Chapter content is partitioned once; application and code controls passed.\n')

# The same year must give the same baseline prediction in consecutive chapters.
pdf(NULL)
for(year in c(1860,1862,1900,1959)){
  lm_demo <- run_applied(trend_script('r_basics',year))
  glm_demo <- run_applied(trend_script('glm',year))
  stopifnot(is.null(lm_demo$error),is.null(glm_demo$error),
            abs(lm_demo$data$lm_mean-glm_demo$data$lm_mean)<1e-8,
            abs(diff(diff(glm_demo$data$a)))<1e-8,
            abs(diff(diff(log(glm_demo$data$g))))<1e-8)
  for(df in c(3,4,8)){
    gam_demo <- run_applied(trend_script('gam_foundations',year,df))
    e <- gam_demo$data
    stopifnot(is.null(gam_demo$error),abs(e$glm_mean-glm_demo$data$glm_mean)<1e-8,
              abs(e$gam_mean-as.numeric(fitted(e$additive))[year-1859])<1e-4)
  }
}
dev.off()
shiny::testServer(server,{
  for(id in trend_ids){
    session$setInputs(chapter=chapter_index(id),trend_year=1862,trend_df=8,trend_view='means')
    stopifnot(identical(trend_download(),trend_script(id,1862,8)),
              identical(output$trend_script,trend_download()),
              grepl('1862',output$trend_prediction$html))
    session$setInputs(trend_year=1900,trend_df=4)
    stopifnot(identical(trend_download(),course_registry[[id]]$code))
    if(id == 'r_basics'){
      stopifnot(length(course_registry[[id]]$stages) == 7L,
                grepl('1.743',output$trend_prediction$html,fixed=TRUE),
                grepl('-1.212',output$residual_periods$html,fixed=TRUE),
                length(output$trend_raw)>0, length(output$trend_residuals)>0)
    }
  }
})
cat('Introductory regression scripts and predictions passed.\n')
