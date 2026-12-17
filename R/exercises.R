# The bank is authored in UTF-8. Lines are separated by |, with a stable
# lesson and question key independent of display order. Numeric keys are
# precomputed constants. No learner or author expressions are evaluated.
read_exercises <- function(path,registry) {
  bank <- list()
  for(line in readLines(path,encoding='UTF-8')){
    if(!nzchar(line)||startsWith(line,'#'))next
    f <- strsplit(line,'|',fixed=TRUE)[[1]]
    if(startsWith(line,'@')){
      lesson <- substring(f[1],2)
      stopifnot(is.null(bank[[lesson]]))
      bank[[lesson]] <- list()
      if(lesson %in% names(registry)){
        x <- registry[[lesson]]
        bank[[lesson]] <- list(list(key='original',prompt=x$question,choices=as.character(x$choices),
          answer=as.integer(x$answer),hint=f[2],solution=x$explanation,type='single'))
      }
      next
    }
    stopifnot(length(f) %in% c(5,7,8), all(nzchar(f)))
    type <- switch(as.character(length(f)), '5'='number','7'='single','8'='multiple')
    choices <- if(type!='number') f[3:(length(f)-2)]
    answer <- switch(type,number=as.numeric(f[3]),single=1L,multiple=1:2)
    bank[[lesson]] <- c(bank[[lesson]],list(list(key=f[1],prompt=f[2],choices=choices,
      answer=answer,hint=f[length(f)-1],solution=tail(f,1),type=type)))
  }
  bank
}

prepare_exercises <- function(registry) {
  bank <- do.call(c,lapply(list.files('R/exercises',pattern='[.]txt$',full.names=TRUE),read_exercises,registry=registry))
  ids <- c(names(registry),paste0('m',seq_along(math_library)))
  stopifnot(!anyDuplicated(names(bank)),setequal(ids,names(bank)))
  bank <- bank[ids]
  for(id in ids){
    items <- bank[[id]]
    if(id=='links')items <- items[c(2:12,1)]
    groups <- switch(as.character(length(items)),
      '5'=c(2,1,1,1),'6'=c(2,2,1,1),'8'=c(2,3,2,1),'12'=c(4,3,3,2))
    labels <- rep(c('Concepts','Mathematical reasoning','Interpretation','Application'),groups)
    for(i in seq_along(items)){
      z <- items[[i]]
      z$id <- paste(id,z$key,sep='.')
      z$group <- labels[i]
      z$lesson <- id
      # Stable presentation order without disturbing the simulation RNG.
      if(z$type!='number'){
        k <- seq_along(z$choices)
        seed <- sum(utf8ToInt(z$id)*seq_len(nchar(z$id)))
        order <- order(sin(seed+k*1.71))
        z$choices <- z$choices[order]
        z$answer <- sort(match(z$answer,order))
      }
      items[[i]] <- z
    }
    bank[[id]] <- items
  }
  bank
}

grade_exercise <- function(q,value) {
  if(!is.atomic(value)||!length(value)||anyNA(value))return(NA)
  if(q$type=='number'){
    if(length(value)!=1||nchar(value)>64||!nzchar(trimws(value)))return(NA)
    x <- suppressWarnings(as.numeric(trimws(value)))
    if(!is.finite(x))return(NA)
    return(abs(x-q$answer)<=0.0005000001)
  }
  if(!all(value %in% seq_along(q$choices))||anyDuplicated(value)||
     (q$type=='single'&&length(value)!=1))return(NA)
  setequal(as.integer(value),q$answer)
}

exercise_ids <- function(items)vapply(items,'[[',character(1),'id',USE.NAMES=FALSE)
exercise_button <- function(label,action,key,...)tags$button(type='button',class='ex-btn',
  `data-ex-action`=action,`data-ex-key`=key,label,...)
exercise_totals <- function(items,records){
  keys <- exercise_ids(items)
  done <- vapply(keys,function(k)isTRUE(records[[k]]$correct),logical(1))
  attempted <- keys %in% names(records)
  list(done=done,mistakes=attempted & !done,unanswered=!attempted,n=sum(done),total=length(keys))
}
exercise_meter <- function(stats,label){
  div(class='ex-meter',div(strong(label),span(sprintf('%d / %d  ·  %d%%',stats$n,stats$total,round(100*stats$n/stats$total)))),
    tags$progress(value=stats$n,max=stats$total,`aria-label`=label))
}
exercise_card <- function(items,i,records,notice=NULL){
  q <- items[[i]]; key <- q$id
  state <- exercise_totals(items,records)
  old <- records[[key]]
  selected <- old$value
  correct <- if(q$type=='number')format(round(q$answer,3),trim=TRUE,scientific=FALSE) else paste(q$choices[q$answer],collapse=' · ')
  groups <- unique(vapply(items,'[[',character(1),'group'))
  div(class='exercise-card',`data-current`=key,
    exercise_meter(state,'Exercises'),
    div(class='ex-groups',lapply(groups,function(g){
      indices <- which(vapply(items,function(item)item$group==g,logical(1)))
      div(span(paste(g,sum(state$done[indices]),'/',length(indices))),
        div(lapply(indices,function(j){
          status <- if(state$done[j])'Correct' else if(state$mistakes[j])'Retry' else 'Unanswered'
          exercise_button(paste0(j,switch(status,Correct=' ✓',Retry=' ↻','')),'jump',items[[j]]$id,
            `data-status`=status,`aria-current`=if(i==j)'step',`aria-label`=paste('Question',j,status))
        })))
    })),
    if(any(state$mistakes))div(class='ex-actions',exercise_button('Review mistakes','mistakes',key)),
    tags$fieldset(disabled=if(length(old) && is.null(notice))NA,
      tags$legend(tabindex='-1',sprintf('Question %d of %d · %s',i,length(items),q$group)),
      exercise_plot(q$id),
      div(class='math-prose ex-prompt',q$prompt),
      if(q$type=='number')tags$label('Your answer (round to three decimal places if needed)',
        tags$input(type='text',inputmode='text',autocomplete='off',maxlength=64,value=if(length(selected))selected else ''))
      else tagList(if(q$type=='multiple')p('Select all that apply.'),
        lapply(seq_along(q$choices),function(j)tags$label(class='ex-choice',
          tags$input(type=if(q$type=='single')'radio' else 'checkbox',name=key,
            value=j,checked=if(j %in% selected)NA),span(class='math-prose',q$choices[j]))))),
    div(role='status',class='ex-feedback',
      if(!is.null(notice))notice else if(length(old)){
        if(isTRUE(old$last))tagList(strong('Correct. '),span(class='math-prose',q$solution),div(class='ex-attempts',paste('Attempts',old$attempts)))
        else tagList(strong('Not quite. '),span(class='math-prose',q$hint),if(old$correct)' Earlier credit is retained.')
      }),
    if(!isTRUE(old$last))tagList(
      div(class='ex-actions',
        exercise_button('Check answer','submit',key,hidden=if(length(old) && is.null(notice))NA),
        if(!length(old))exercise_button(tagList(icon('lightbulb'),' Get a hint'),'hint',key,
          `aria-expanded`='false',`aria-controls`=paste0('hint-',key))
        else tagList(
          exercise_button('Try again','retry',key,hidden=if(!is.null(notice))NA),
          exercise_button('View worked solution','solution',key,`aria-expanded`='false',
            `aria-controls`=paste0('solution-',key)),
          span(class='ex-attempts',paste('Attempts',old$attempts)))),
      if(!length(old))div(id=paste0('hint-',key),hidden=NA,class='ex-help math-prose',q$hint)
      else div(id=paste0('solution-',key),hidden=NA,class='ex-help',
        strong(class='math-prose',correct),p(class='math-prose',q$solution),
        if(q$type=='multiple')p('Select every correct statement for full credit.'))),
    div(class=if(isTRUE(old$last))'ex-actions ex-nav ex-success' else 'ex-actions ex-nav',if(i>1)exercise_button('← Previous','jump',items[[i-1]]$id),
        exercise_button(if(items[[i]]$lesson=='model_review')'Review summary' else 'Review theory','theory',key),
        if(i<length(items))exercise_button('Next question →','jump',items[[i+1]]$id)
        else if(any(!state$done))exercise_button('First unfinished','jump',items[[which(!state$done)[1]]]$id)
        else exercise_button('My Progress','dashboard',key)),
    if(all(state$done))p(class='ex-complete','All exercises completed.'))
}

exercise_dashboard <- function(bank,records,last){
  course <- bank[course_order]; maths <- bank[setdiff(names(bank),course_order)]
  totals <- lapply(bank,exercise_totals,records=records)
  allstats <- exercise_totals(unlist(bank,recursive=FALSE),records)
  finished <- sum(vapply(totals[course_order],function(t)t$n==t$total,logical(1)))
  rows <- function(ids) lapply(ids,function(id){
    title <- if(id %in% course_order)paste(chapter_index(id),chapter_display_title(course_registry[[id]]),sep=' · ')
      else paste(toupper(id),math_library[[as.integer(substring(id,2))]]$title,sep=' · ')
    t <- totals[[id]]
    div(class='ex-row',exercise_button(title,'resume',id),span(paste(t$n,'/',t$total)),
      if(t$n || any(t$mistakes))exercise_button('Reset','reset',id,`aria-label`=paste('Reset',title)))
  })
  sections <- vapply(course_registry,'[[',character(1),'part')
  tagList(h1('My Progress'),p('Progress is saved in this browser on this device. Clearing site data removes it. Only correct answers count. Optional practice is ungraded.'),
    exercise_meter(allstats,'Overall'),
    exercise_meter(exercise_totals(unlist(course,recursive=FALSE),records),'Course exercises'),
    exercise_meter(exercise_totals(unlist(maths,recursive=FALSE),records),'Mathematical Foundations'),
    p(sprintf('%d of %d chapters completed · %d questions to revisit',finished,length(course),sum(allstats$mistakes))),
    div(class='ex-actions',exercise_button('Continue learning','continue',last),
      if(any(allstats$unanswered))exercise_button('Retry unanswered','unanswered','all'),
      if(any(allstats$mistakes))exercise_button('Review mistakes','review','all')),
    h2('Course chapters'),
    lapply(unique(sections),function(part){
      ids <- names(course)[sections==part]
      t <- exercise_totals(unlist(course[ids],recursive=FALSE),records)
      tags$details(class='ex-section',tags$summary(part,sprintf(' · %d / %d',t$n,t$total)),rows(ids))
    }),
    tags$details(class='ex-section',tags$summary('Mathematical Foundations'),rows(names(maths))),
    exercise_button('Reset all progress','reset','all'))
}

exercise_server <- function(input,output,session,chapter,bank){
  flat <- unlist(bank,recursive=FALSE)
  names(flat) <- exercise_ids(flat)
  records <- reactiveVal(list())
  positions <- reactiveVal(list())
  last <- reactiveVal(names(bank)[1])
  notice <- reactiveVal(NULL)
  counts <- reactive(lapply(bank,exercise_totals,records=records()))
  valid <- function(id,keys) is.character(id)&&length(id)==1&&id %in% keys
  pack <- function()list(version=2L,records=records(),positions=positions(),last=last())
  save <- function()session$sendCustomMessage('exerciseSave',pack())
  observeEvent(input$exercise_restore,{
    saved <- input$exercise_restore; r <- pos <- list()
    if(is.list(saved)&&is.numeric(saved$version)&&isTRUE(saved$version==2)){
      if(is.list(saved$records))for(k in intersect(names(saved$records),names(flat))){
        v <- saved$records[[k]]
        if(!is.list(v)||!is.numeric(v$attempts)||length(v$attempts)!=1||!is.finite(v$attempts)||v$attempts<1)next
        value <- unlist(v$value,use.names=FALSE)
        ok <- grade_exercise(flat[[k]],value)
        if(!is.na(ok))r[[k]] <- list(value=value,last=ok,correct=ok||isTRUE(v$correct),attempts=v$attempts)
      }
      if(is.list(saved$positions))for(id in intersect(names(saved$positions),names(bank))){
        key <- saved$positions[[id]]
        if(valid(key,exercise_ids(bank[[id]])))pos[[id]] <- key
      }
      if(valid(saved$last,names(bank)))last(saved$last)
    } else if(is.list(saved)){
      for(id in intersect(as.character(unlist(saved$legacy)),course_order)){
        k <- paste0(id,'.original')
        r[[k]] <- list(value=flat[[k]]$answer,last=TRUE,correct=TRUE,attempts=1)
      }
    }
    records(r);positions(pos)
  },once=TRUE,priority=100)
  where <- function(id){
    keys <- exercise_ids(bank[[id]])
    i <- match(positions()[[id]],keys)
    if(length(i)&&!is.na(i))return(i)
    match(FALSE,counts()[[id]]$done,nomatch=1)
  }
  card <- function(id){
    req(valid(id,names(bank)))
    i <- where(id)
    exercise_card(bank[[id]],i,records(),notice()[[bank[[id]][[i]]$id]])
  }
  output$course_exercise <- renderUI({req(chapter()<=length(course_order));card(course_order[chapter()])})
  output$math_exercise <- renderUI({req(input$math_topic %in% seq_along(math_library));card(paste0('m',input$math_topic))})
  output$progress_body <- renderUI(exercise_dashboard(bank,records(),last()))
  navigate <- function(id,i){
    key <- bank[[id]][[i]]$id
    pos <- positions();pos[[id]] <- key;positions(pos);last(id);save()
    if(id %in% course_order)chapter(match(id,course_order))
    session$sendCustomMessage('exerciseGo',list(key=key,lesson=id,math=if(!id %in% course_order)as.integer(substring(id,2))))
  }
  observeEvent(input$exercise_action,{
    e <- input$exercise_action; k <- e$key; action <- e$action
    if(action=='visit'){
      req(valid(k,names(bank)))
      if(!identical(last(),k)){last(k);save()}
      return()
    }
    notice(NULL)
    if(action=='dashboard'){chapter(progress_id);return()}
    if(action=='reset'){
      req(valid(k,c('all',names(bank))))
      ids <- if(k=='all')names(bank) else k
      r <- records();r[exercise_ids(unlist(bank[ids],recursive=FALSE))] <- NULL
      pos <- positions();pos[ids] <- NULL
      records(r);positions(pos)
      if(last() %in% ids)last(names(bank)[1])
      save();return()
    }
    if(action %in% c('review','unanswered')){
      stats <- exercise_totals(flat,records())
      pending <- which(if(action=='review')stats$mistakes else stats$unanswered)
      req(length(pending));q <- flat[[pending[1]]]
      navigate(q$lesson,match(q$id,exercise_ids(bank[[q$lesson]])));return()
    }
    if(action %in% c('continue','resume')){
      req(valid(k,names(bank)))
      if(action=='continue' && all(counts()[[k]]$done)){
        unfinished <- which(vapply(counts(),function(s)s$n<s$total,logical(1)))
        if(length(unfinished))k <- names(bank)[unfinished[1]]
      }
      i <- where(k);t <- counts()[[k]]
      if(t$done[i] && any(!t$done))i <- which(!t$done)[1]
      navigate(k,i);return()
    }
    req(valid(k,names(flat)))
    q <- flat[[k]];id <- q$lesson
    if(id %in% course_order)req(identical(course_order[chapter()],id))
    else req(identical(paste0('m',input$math_topic),id))
    items <- bank[[id]];i <- match(k,exercise_ids(items))
    if(action=='jump'){navigate(id,i);return()}
    req(i==where(id))
    if(action=='mistakes'){
      subset <- which(counts()[[id]][[action]])
      req(length(subset));navigate(id,if(any(subset>i))min(subset[subset>i]) else subset[1]);return()
    }
    req(action=='submit')
    value <- unlist(e$value,use.names=FALSE)
    ok <- grade_exercise(q,value)
    if(is.na(ok)){notice(setNames(list(if(q$type=='number')'Enter a finite number.' else 'Choose an answer first.'),k));return()}
    r <- records();old <- r[[k]]
    r[[k]] <- list(value=value,last=ok,correct=ok||isTRUE(old$correct),
      attempts=if(length(old))old$attempts+1 else 1)
    records(r);pos <- positions();pos[[id]] <- k;positions(pos);last(id);save()
  })
  list(counts=counts,records=records)
}

# Small inline plots are built from the same functions and points as the questions.
exercise_plot <- function(id){
  x <- seq(-4,4,length.out=81)
  spec <- switch(id,
    links.curve=list(x,plogis(x),'Predictor','Probability','An increasing S-curve from nearly zero to nearly one, passing through (0, 0.5).'),
    glm.curve=list(x,exp(x/2),'Covariate','Mean','The mean increases slowly at first, then steeply.'),
    smooth.turn=list(x,1-x^2/6,'Covariate','Smooth contribution','The smooth increases to one at zero then decreases.'),
    partial_po.crossing=list(c(0,1,2),c(0,1,2),'Covariate','Lower-tail logits','A rising line from 0 to 2 intersects a falling line from 2 to 0.',c(2,1,0)),
    cao.peaks=list(1:5,c(1,4,2,5,1),'Site score','Fitted response','The five ordered fitted values are 1, 4, 2, 5 and 1.'),
    validation.gap=list(1:6,c(6,4,3,2,1.5,1),'Complexity','Loss','Training loss falls while validation loss first falls and then rises.',c(7,5,4,4.5,5.5,7)),
    m12.tie=list(c(0,1),c(12,14),'Penalty λ','Objective','The two objectives rise from 12 to 14 and from 8 to 18 respectively.',c(8,18)),
    NULL)
  if(is.null(spec))return(NULL)
  x<-spec[[1]];y<-spec[[2]];other<-if(length(spec)>5)spec[[6]]
  yr<-range(y,other)
  sx<-function(v)54+364*(v-min(x))/diff(range(x))
  sy<-function(v)169-135*(v-yr[1])/diff(yr)
  curve<-function(v,col,dash)tags$polyline(points=paste(round(sx(x),2),round(sy(v),2),sep=',',collapse=' '),
    fill='none',stroke=col,`stroke-width`=3,`stroke-dasharray`=dash)
  label<-function(x,y,t,align='middle')tags$text(x=x,y=y,`text-anchor`=align,fill='currentColor',t)
  xt <- if(length(x)<=5)x else pretty(range(x),4)
  yt <- pretty(yr,4);yt <- yt[yt>=yr[1]&yt<=yr[2]]
  tagList(tags$svg(class='ex-plot',viewBox='0 0 450 218',role='img',`aria-label`=spec[[5]],
    label(54,19,spec[[4]],'start'),label(236,211,spec[[3]]),
    lapply(xt,function(v)label(sx(v),189,as.character(v))),
    lapply(yt,function(v)tagList(tags$line(x1=54,x2=418,y1=sy(v),y2=sy(v),stroke='currentColor',opacity=.16),
      label(44,sy(v)+5,as.character(v),'end'))),
    curve(y,'#17634b','none'),if(length(other))curve(other,'#a34217','7 4')),
    if(length(other))p(class='muted',switch(id,validation.gap='Solid line · Training. Dashed line · Validation.',
      partial_po.crossing='Solid line · First threshold. Dashed line · Second threshold.',
      'Solid line · Smooth fit. Dashed line · Flexible fit.')))
}
