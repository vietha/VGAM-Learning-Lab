# Common ways learners describe a response, alongside VGAM help topics.
finder_terms <- c(
  poissonff='poisson count counts count data frequency event rate',
  negbinomial='negative binomial nb nb2 negbin overdispersion overdispersed count counts variance larger than mean',
  zipoisson='zip zero inflation inflated poisson count counts excess zeros many zeros lots of zeros structural zeros',
  zinegbinomial='zinb zero inflation inflated negative binomial excess zeros many zeros lots of zeros overdispersed counts',
  zapoisson='hurdle zero altered poisson counts excess zeros many zeros lots of zeros',
  pospoisson='zero truncated poisson positive counts capture recapture',
  binomialff='binary logistic regression yes no success failure binary response proportions',
  multinomial='nominal unordered categorical categories multiclass logistic regression',
  cumulative='ordinal logistic regression ordered categorical categories ratings likert cumulative logit proportional odds',
  propodds='ordinal logistic regression ordered categories proportional odds pom',
  acat='adjacent category ordinal regression',cratio='ordinal continuation ratio',
  sratio='ordinal stopping ratio',gaitdpoisson='gaitd spikes heaping seeping special counts',
  logitlink='logit link logistic transformation',weibullR='survival time to event censored duration',
  uninormal='gaussian normal continuous response location scale linear regression',
  gamma2='gamma positive continuous skewed',tobit='censored regression detection limits',
  gev='extreme values maxima',vglm='vector generalized linear model',
  vgam='vector generalized additive model smoothing splines gam',
  rrvglm='reduced rank regression',grc='rcim row column interaction',
  cqo='quadratic ordination',cao='additive ordination')
finder_normalize <- function(x) trimws(gsub('[^a-z0-9]+',' ',tolower(x)))

finder_index <- function(d) {
  key <- unname(finder_terms[d$Topic])
  key[is.na(key)] <- ''
  aliases <- strsplit(tolower(d$Aliases),', ',fixed=TRUE)
  title <- finder_normalize(d$Title)
  primary <- finder_normalize(paste(d$Topic,d$Aliases,key,d$Title))
  full <- finder_normalize(paste(primary,d$Description,d$Type))
  list(aliases=aliases,title=title,primary=primary,full=full,
       terms=key,topic=tolower(d$Topic),
       vocab=unique(c(unlist(aliases),unlist(strsplit(finder_normalize(c(title,key)),' ')))))
}

finder_search <- function(query,index) {
  raw <- sub('^vgam::','',trimws(query),ignore.case=TRUE)
  raw <- trimws(sub('\\(\\s*\\)$','',raw))
  typed <- raw
  raw <- tolower(raw)
  q <- finder_normalize(raw)
  q <- switch(q,datasets='dataset',links='link',families='family',q)
  if(!nzchar(q)){
    popular <- match(names(finder_terms),index$topic,nomatch=0L)
    return(list(rows=unique(c(popular[popular>0],seq_along(index$topic))),suggestion=NULL))
  }
  words <- unique(strsplit(q,' ',fixed=TRUE)[[1]])
  keep <- setdiff(words,c('a','an','the','for','i','have','with','my','to','and','of',
                             'outcome','outcomes','response','responses','variable','variables','model','models','data','regression','function','family'))
  if(length(keep))words <- keep
  preferred <- c('many zeros'='zipoisson','lots of zeros'='zipoisson',counts='poissonff',count='poissonff',ordinal='cumulative',
      categorical='multinomial',logit='logitlink',rcim='grc',survival='weibullR',
      'overdispersed counts'='negbinomial','zero inflation'='zipoisson')
  score <- 1000*(index$topic==raw)+500*vapply(index$aliases,function(x)raw %in% x,logical(1))+
    90*startsWith(index$title,q)+60*grepl(q,index$terms,fixed=TRUE)+
    10*(index$terms!='')-600*(index$topic=='notdocumentedyet')
  if(q %in% names(preferred) && typed!='Rcim')
    score <- score+2000*(index$topic==preferred[[q]])
  matches <- rep(TRUE,length(score))
  suggestion <- NULL
  for(word in words){
    found <- grepl(word,index$full,fixed=TRUE)
    if(!any(found)&&nchar(word)>=4&&nchar(word)<=40){
      distance <- as.vector(adist(word,index$vocab))
      if(min(distance)<=if(nchar(word)>7)2 else 1)
        suggestion <- paste(ifelse(words==word,index$vocab[which.min(distance)],words),collapse=' ')
    }
    matches <- matches & found
    score <- score+30*grepl(word,index$primary,fixed=TRUE)+
      40*grepl(paste0(' ',word,' '),paste('',index$terms,''),fixed=TRUE)+
      20*startsWith(index$topic,word)
  }
  rows <- which(matches)
  list(rows=rows[order(-score[rows],index$topic[rows])],suggestion=suggestion)
}

finder_examples <- function() {
  examples <- c('Counts'='counts','Overdispersion'='overdispersion',
    'Many zeros'='many zeros','Binary'='binary','Ordered categories'='ordered categories',
    'Logit link'='logitlink','Datasets'='datasets')
  shiny::div(class='finder-examples',lapply(names(examples),function(label)
    shiny::tags$button(type='button',class='btn-resource',`data-model-query`=examples[[label]],label)))
}

finder_controls <- function() {
  shiny::tagList(
    shiny::textInput('model_query','Search by response, model or R function',
      placeholder='Try negative binomial, ZIP or cumulative()',width='100%'),
    finder_examples(),
    shiny::div(class='finder-actions',
      shiny::actionButton('model_reset','Reset search',class='btn-sm')),
    shiny::tags$details(class='finder-filters',shiny::tags$summary('Filters'),
      shiny::div(class='lab-controls',
        shiny::selectInput('model_type','Entry type',c('All','Families'='Family','Links'='Link','Datasets'='datasets','Methods and references'='Method or reference')),
        shiny::selectInput('model_category','Application area',c('All',sort(unique(model_catalogue$Category)))),
        shiny::selectInput('model_engine','Fitting function',c('All','vglm','vgam','rrvglm','rcim','cqo','cao')),
        shiny::selectInput('model_parameters','Parameter structure',c('All',sort(unique(model_catalogue$Parameter_structure))))),
      shiny::p(class='muted','Fitting function and parameter filters cover selected families. Other families may also support your analysis.')))
}

finder_results <- function(input,output,session,registry) {
  ids <- c('model_type','model_category','model_engine','model_parameters')
  reset <- function(query=NULL){
    for(id in ids)shiny::updateSelectInput(session,id,selected='All')
    if(!is.null(query))shiny::updateTextInput(session,'model_query',value=query)
  }
  shiny::observeEvent(input$model_reset,reset(''),ignoreInit=TRUE)
  shiny::observeEvent(input$model_clear,reset(),ignoreInit=TRUE)
  shiny::observeEvent(input$model_example,{
    reset(input$model_example)
  },ignoreInit=TRUE)
  output$model_results <- shiny::renderUI({
    q <- if(is.null(input$model_query))'' else trimws(input$model_query)
    result <- finder_search(q,model_index)
    d <- model_catalogue[result$rows,,drop=FALSE]
    filters <- vapply(ids,function(id)if(is.null(input[[id]]))'All' else input[[id]],character(1))
    active <- filters[filters!='All']
    if(filters[1]!='All')d<-d[d$Type==filters[1],,drop=FALSE]
    if(filters[2]!='All')d<-d[d$Category==filters[2],,drop=FALSE]
    if(filters[3]!='All')d<-d[vapply(strsplit(d$Reviewed_fitting_functions,', ',fixed=TRUE),function(x)filters[3] %in% x,logical(1)),,drop=FALSE]
    if(filters[4]!='All')d<-d[d$Parameter_structure==filters[4],,drop=FALSE]
    controls <- if(length(active))shiny::div(class='finder-actions',
      shiny::span(paste('Filtered by',paste(active,collapse=' · '))),
      shiny::actionButton('model_clear','Clear filters',class='btn-sm'))
    # Course chapters can also cover packages outside the VGAM help index.
    related_lessons <- if(nchar(q)>=3 && !length(active)){
      hits <- which(vapply(registry,function(x)
        grepl(finder_normalize(q),finder_normalize(paste(x$title,x$help,x$subtitle)),fixed=TRUE),logical(1)))
      if(length(hits))shiny::div(class='finder-examples',shiny::strong('Related lessons'),
        lapply(head(hits,3),function(i)shiny::tags$button(type='button',class='btn-resource',
          `data-chapter`=i,chapter_display_title(registry[[i]]))))
    }
    if(!nrow(d))return(shiny::div(class='finder-empty',role='status',
      if(length(result$rows))shiny::p(if(length(result$rows)==1)
        'The filters hide one matching topic. Clear filters to keep your search.'
        else sprintf('The filters hide all %d results. Clear filters to keep your search.',length(result$rows)))
      else shiny::p('No VGAM help topic matches this search. Try fewer words or choose a response above.'),
      controls,related_lessons,
      if(!is.null(result$suggestion))shiny::tags$button(type='button',class='btn-resource',
        `data-model-query`=result$suggestion,paste('Try',result$suggestion))))
    shiny::tagList(controls,related_lessons,shiny::p(role='status',paste(nrow(d),if(nrow(d)==1)'matching help topic.' else 'matching help topics.',
      if(nrow(d)>40)'Showing the first 40. Type more to narrow the list.' else '')),
      lapply(seq_len(min(40,nrow(d))),function(i){
        r<-d[i,]
        aliases <- strsplit(r$Aliases,', ',fixed=TRUE)[[1]]
        related<-Filter(function(x)x$help %in% aliases,registry)
        shiny::div(class='resource-card',
          shiny::span(class='eyebrow',paste(r$Type,'·',r$Category)),
          shiny::h3(r$Title),shiny::tags$code(r$Aliases),
          shiny::p(r$Description),
          if(r$Parameter_structure!='Consult family documentation')
            shiny::p(r$Parameter_structure,' · Reviewed fitting functions include ',r$Reviewed_fitting_functions),
          shiny::a('VGAM documentation ↗',href=paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',utils::URLencode(r$Topic,reserved=TRUE),'.html'),target='_blank',rel='noopener'),
          lapply(related,function(x)shiny::tags$button(type='button',class='btn btn-outline-primary',`data-chapter`=chapter_index(x$id),chapter_display_title(x))))
      }))
  })
}
