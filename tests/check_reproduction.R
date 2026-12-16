source('app.R')
terms<-course_terms()
for(x in chapters)stopifnot(length(chapter_primary_terms(x))>0,all(chapter_primary_terms(x)%in%names(terms)))
for(key in c('empirical','operators','mixtures','sleep','smoking')){
 f<-figure_computation(key)
 if(key=='empirical')stopifnot(identical(as.numeric(tapply(f$data$count,f$data$sample,sum)),c(4871,5525)))
 if(key=='smoking')stopifnot(identical(as.numeric(tapply(f$data$count,f$data$sample,sum)),c(10263,5492)))
 if(key=='sleep')stopifnot(abs(sum(f$data$fitted)-1)<1e-8,abs(as.numeric(logLik(f$fit))+15711.94038)<1e-4)
 stopifnot(nrow(f$data)>0,nchar(f$note)>30,!grepl('workshop-figures',f$script,fixed=TRUE))
 pdf(tempfile(fileext='.pdf'));f$draw();dev.off()
}
stopifnot(!dir.exists('www/workshop-figures'))
cat('All chapter terminology and five data-generated figure computations passed.\n')
