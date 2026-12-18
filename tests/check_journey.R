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
for(key in slope_choices){
  r <- run_applied(nb_script(key))
  e <- r$data
  stopifnot(is.null(r$error),all(e$H_x==slope_matrix(key)),ncol(e$D)==2+ncol(e$H_x),
    max(abs(e$parameters-exp(predict(e$fit,type='link')[e$idx,])))<1e-7)
}
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('constraints'),core_constraint='shared',applied_run=0)
  session$setInputs(applied_run=1,design_obs=600)
  stopifnot(grepl('1200 rows and 3 columns',output$applied_results$html),
    grepl('1199 and 1200',output$design_selected$html),length(output$nb_parameters)>0)
})
