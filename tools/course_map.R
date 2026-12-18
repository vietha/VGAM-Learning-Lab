# Run from the project root after changing the teaching sequence.
source('app.R')
explain <- c(orientation='Orientation only',gam_foundations='One smooth and an illustrative penalty',
  likelihood='Simple Poisson likelihood',vglm_framework='Independent observations',
  irls='Scalar updates and a block-weight introduction',design='Two-parameter model and paired binary example',
  inference='Nominal Poisson inference subject to dispersion checks',smooth='Additive effects without interactions',
  drr='Constraint construction only. No full doubly constrained fit',reducedrank='Illustrative factorization',
  case_ecology='Recorded presence only',capture='Homogeneous encounter rates',
  gaitd='Selected operations and sleep example',flation='Explicit likelihood implementation',
  validation='One held-out split',software='Curated VGAM families only',
  companions='Selected published examples',boundary='Selected workshop diagnostics')
audit <- readLines('docs/course-audit.md')
prompts <- strsplit(grep('^\\|[0-9]+\\|',audit,value=TRUE),'|',fixed=TRUE)
stopifnot(length(prompts)==length(chapters)+length(math_library))
join <- function(s)paste(s,collapse=' · ')
rows <- lapply(seq_along(prompts),function(i){
  task <- prompts[[i]][4]
  if(i>length(chapters)){
    j <- i-length(chapters)
    m <- math_library[[j]]
    g <- math_guides[[j]]
    id <- paste0('m',j)
    return(c(id,m$title,'Mathematical background',g$url,'See notation in the guide',
      g$question,g$notation,g$manual,m$control,task,'Numerical illustration',length(exercise_bank[[id]])))
  }
  x <- chapters[[i]]
  id <- x$id
  refs <- chapter_sources(x)
  source_type <- if(startsWith(id,'ts_'))'VGAMextra' else if(id %in% c('vfl','gaitd','flation','boundary'))'Workshop' else 'Course'
  level <- if(id %in% names(explain))explain[[id]] else x$coverage
  activity <- c(if(id %in% names(lab_titles))lab_titles[[id]],if(id %in% names(visual_lessons))visual_lessons[[id]][1],
    if(id %in% names(case_challenges))'Transfer challenge',x$experiment,if(!is.null(x$application))x$application[[1]])
  if(!length(activity))activity <- if(id=='orientation')'Hospital demand' else if(id=='boundary')'Separation trajectories' else names(x$stages)[length(x$stages)]
  c(id,chapter_display_title(x),paste(source_type,x$book_ref),join(refs),join(x$prerequisite_ids),
    x$subtitle,join(x$objectives),x$help,join(activity),task,level,length(exercise_bank[[id]]))
})
map <- as.data.frame(do.call(rbind,rows))
names(map) <- c('ID','Lesson','Source context','Reference links','Prior chapters','Problem','Concepts','R help topic','Activity','Interpretation task','Coverage','Graded items')
stopifnot(nrow(map)==67,!anyDuplicated(map$ID))
write.csv(map,'docs/course-map.csv',row.names=FALSE,fileEncoding='UTF-8')
