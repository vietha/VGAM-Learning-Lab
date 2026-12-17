source('app.R')
flat <- unlist(exercise_bank,recursive=FALSE)
ids <- exercise_ids(flat)
stopifnot(length(ids)==528,!anyDuplicated(ids),sum(lengths(exercise_bank[course_order]))==456,
          all(lengths(exercise_bank[paste0('m',1:12)])==6),
          all(lengths(exercise_bank[c('vglm_framework','links','smooth','case_counts','ordinal_families','gaitd')])==12),
          !anyDuplicated(vapply(flat,'[[',character(1),'prompt')))
for(q in flat){
  stopifnot(nzchar(q$prompt),nzchar(q$hint),nzchar(q$solution),!anyDuplicated(q$choices),
            isTRUE(grade_exercise(q,as.character(q$answer))),is.na(grade_exercise(q,NULL)))
  if(q$type=='number'){
    stopifnot(grade_exercise(q,round(q$answer,3)),!grade_exercise(q,q$answer+.002),
      is.na(grade_exercise(q,'')),is.na(grade_exercise(q,'Inf')),is.na(grade_exercise(q,'1+2')))
  } else {
    stopifnot(!grade_exercise(q,setdiff(seq_along(q$choices),q$answer)[1]))
    if(q$type=='multiple')stopifnot(!grade_exercise(q,q$answer[1]),grade_exercise(q,rev(q$answer)))
  }
}
for(items in exercise_bank)for(i in seq_along(items)){
  html <- as.character(exercise_card(items,i,list()))
  stopifnot(grepl('Get a hint',html),!grepl('worked solution',html),grepl(items[[i]]$id,html,fixed=TRUE))
}
items <- exercise_bank$links
record <- function(ok) list(links.purpose=list(last=ok,correct=ok,value=if(ok)3 else 1,attempts=1))
invalid <- as.character(exercise_card(items,1,list(),'Choose an answer first.'))
wrong <- as.character(exercise_card(items,1,record(FALSE)))
right <- as.character(exercise_card(items,1,record(TRUE)))
stopifnot(!grepl('worked solution',invalid),grepl('View worked solution',wrong),
          grepl('Try again',wrong),grepl('Correct.',right,fixed=TRUE),
          !grepl('Check answer|Retry unanswered',right),
          grepl('Retry unanswered',as.character(exercise_dashboard(exercise_bank,record(TRUE),'links'))))
# Independent numerical checks for transformations, dispersion and forecasting.
checks <- c(links.odds=qlogis(.8),links.probability=plogis(.8),links.rate=exp(1),
  links.zero=.2+.8*dpois(0,3),case_counts.size=2^2/(6-2),extremes.decade=1-.99^10,
  ts_vol.garch=.1+.2*4+.7*2,ts_ecm.decay=5*.8^2,m2.tail=ppois(2,2,lower.tail=FALSE),
  m8.information=20/(.5*.5),m11.bic=log(100)-4)
for(k in names(checks))stopifnot(grade_exercise(flat[[match(k,ids)]],checks[[k]]))
shiny::testServer(server,{
  session$setInputs(exercise_restore=list(legacy=c('links','glm','bogus')),chapter=7)
  stopifnot(progress$counts()$links$n==1,progress$counts()$glm$n==1,
    length(progress$records())==2,grepl('links.purpose',output$course_exercise$html))
  act <- function(action,key,value=NULL) session$setInputs(exercise_action=list(action=action,key=key,value=value))
  act('submit','links.purpose','')
  stopifnot(length(progress$records())==2)
  act('submit','links.purpose','1')
  stopifnot(any(progress$counts()$links$mistakes))
  act('submit','links.purpose',exercise_bank$links[[1]]$answer)
  stopifnot(progress$counts()$links$n==2,progress$records()$links.purpose$attempts==2)
  act('jump','links.probability')
  act('submit','links.probability','0.690')
  act('submit','links.probability','1')
  stopifnot(progress$counts()$links$n==3,progress$records()$links.probability$attempts==2)
  session$setInputs(math_topic=1)
  act('submit','m1.event',exercise_bank$m1[[1]]$answer)
  stopifnot(progress$counts()$m1$n==1)
  session$setInputs(my_progress=1)
  stopifnot(grepl('5 / 528',output$progress_body$html,fixed=TRUE))
  act('reset','links')
  stopifnot(progress$counts()$links$n==0,progress$counts()$glm$n==1)
  act('reset','all')
  stopifnot(!length(progress$records()))
})
shiny::testServer(server,{
  session$setInputs(chapter=7,exercise_restore=list(version=2,last='links',positions=list(links='links.odds'),
    records=list(links.odds=list(value='1.386',correct=TRUE,attempts=2),obsolete=list(),bad=NA)))
  stopifnot(progress$counts()$links$n==1,grepl('Attempts 2',output$course_exercise$html))
  for(item in exercise_bank$links){
    session$setInputs(exercise_action=list(action='jump',key=item$id))
    session$setInputs(exercise_action=list(action='submit',key=item$id,value=as.character(item$answer)))
  }
  stopifnot(progress$counts()$links$n==12,grepl('All exercises completed',output$course_exercise$html))
})
cat('All 528 exercises, grading, migration, progress and resets passed.\n')
