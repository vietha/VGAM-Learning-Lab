source('app.R')
pdf(NULL)
a <- run_applied(course_registry$likelihood$code)
stopifnot(is.null(a$error),abs(as.numeric(logLik(a$data$constant))-a$data$loglik(3))<1e-7)
b <- run_applied(course_registry$vglm_framework$code)
z <- b$data$curves
stopifnot(is.null(b$error),length(z)==3,max(abs(z$LM-z$Constant))<1e-4,all(diff(z$Varying$SD)>0))
dev.off()
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('vglm_framework'),stop_speed=10,stop_model='Constant')
  stopifnot(grepl('10 mph',output$stop_values$html),length(output$stop_band)>0)
  session$setInputs(stop_speed=20,stop_model='Varying')
  stopifnot(grepl('20 mph',output$stop_values$html),length(output$stop_curves)>0)
})
