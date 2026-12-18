source('app.R')
for(k in slope_choices){
 r <- run_applied(nb_script(k))
 first_block <- cbind(diag(2),r$data$d$x[1]*slope_matrix(k))
 stopifnot(max(abs(r$data$D[1:2,]-first_block))<1e-8)
 stopifnot(is.null(r$error),isTRUE(all.equal(unname(constraints(r$data$fit)$x),slope_matrix(k))))
}
for(i in 0:7)stopifnot(max(abs(irls_step(i)$next_beta-irls_step(i+1)$beta))<1e-8)
e <- run_applied(xij_script)$data
stopifnot(max(abs(model.matrix(e$fit)[1:3,3]-c(e$d$left[1],e$d$right[1],0)))<1e-7)
r <- run_applied(count_comparison_script)
stopifnot(is.null(r$error),max(abs(colSums(r$data$frequency)-200))<1e-6,all(is.finite(r$data$comparison$Mean_log_score)))
for(dataset in builder_data){
 s <- builder_choices(dataset)
 for(response in s$response)for(term in s$term)for(family in s$family)for(link in s$link)
 for(restriction in if(family=='nb' && term!='constant')c('first','free') else 'first'){
  r <- run_applied(builder_script(dataset,response,term,family,link,restriction))
  if(length(r$warnings)||!is.null(r$error))cat(dataset,response,term,family,link,restriction,r$error,r$warnings,'\n')
  stopifnot(is.null(r$error),all(is.finite(fitted(r$data$fit))))
 }
}
stopifnot(inherits(try(builder_script('plant','system()','linear','bin','logit'),silent=TRUE),'try-error'))
for(k in diagnostic_cases)for(l in c('baseline','stress')){
 r <- run_applied(diagnostic_script(k,l))
 stopifnot(is.null(r$error),all(is.finite(r$data$check)))
}
shiny::testServer(server,{
 session$setInputs(chapter=chapter_index('constraints'),core_constraint='second',core_gamma1=1,core_gamma2=0)
 session$setInputs(applied_run=1)
 stopifnot(grepl('Observation',output$applied_results$html),grepl('0.00 and 1.00',output$core_note$html))
 session$setInputs(design_obs=14)
 stopifnot(grepl('Observation 14',output$design_selected$html))
 session$setInputs(core_constraint='shared')
 stopifnot(grepl('Settings changed',output$applied_status$html))
})
shiny::testServer(server,{
 session$setInputs(chapter=chapter_index('zip'),applied_run=0)
 session$setInputs(applied_run=1,comparison_family='NB')
 stopifnot(grepl('Mean_log_score',output$applied_results$html),length(output$frequency_plot)>0)
 session$setInputs(chapter=chapter_index('design'),design_task='xij',core_design='shared')
 session$setInputs(applied_run=2)
 stopifnot(grepl('Right logit',output$applied_results$html))
 session$setInputs(chapter=chapter_index('inference'),problem_kind='separation',problem_level='stress',core_residual_model='full',residual_kind='cook')
 session$setInputs(applied_run=3)
 stopifnot(grepl('convergence',output$applied_status$html),grepl('Wald',output$contrast_demo$html))
})
cat('Applied labs and generated scripts passed.\n')
stopifnot(abs(sum(visual_example('ordinal_families',1.3)$table$Probability)-1)<1e-8,
          visual_example('penalized',-4)$table$Effective_df>visual_example('penalized',4)$table$Effective_df)
gumbel <- 30-2*log(-log(1-1/c(2,10,50,100)))
stopifnot(max(abs(visual_example('extremes',0)$table$Selected-gumbel))<1e-8)
pdf(NULL)
for(id in names(visual_lessons))for(a in as.numeric(visual_lessons[[id]][3:5])){
  v <- visual_example(id,a)
  v$draw()
  stopifnot(all(is.finite(as.matrix(v$table[vapply(v$table,is.numeric,logical(1))]))))
}
for(k in names(case_paths)){
  print(k)
  code <- case_script(k,course_registry)
  r <- run_applied(code)
  if(!is.null(r$error))stop(r$error)
  stopifnot(nzchar(r$transcript),all(names(case_paths[[k]]$steps) %in% course_order))
}
dev.off()
stopifnot(all(names(case_challenges)%in%course_order))
cat('Visual calculations and case studies passed.\n')
