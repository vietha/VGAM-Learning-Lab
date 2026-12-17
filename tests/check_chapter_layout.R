# Every section has exactly one home; code and fitted analysis each render once.
source('app.R')
stopifnot(setequal(names(explore_guides),names(Filter(function(x)'explore' %in% chapter_tab_spec(x),course_registry))))
for(x in chapters){
  stopifnot(is.character(x$introduction),nchar(x$introduction)>100)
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
  if(is.null(x$experiment)&&is.null(x$application)&&x$lab=='none'&&!x$id %in% c('glm','links','constraints','design','inference','reducedrank','software','families','categorical'))stopifnot(!'explore' %in% spec)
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
    expected <- if ('explore' %in% chapter_tab_spec(course_registry[[id]])) 'explore' else 'practice'
    doc <- xml2::read_html(html)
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
