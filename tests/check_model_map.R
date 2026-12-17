source('app.R')
stopifnot(identical(course_order[13:15],c('penalized','model_review','reducedrank')),
          length(exercise_bank$model_review)==6)
set.seed(23)
before <- .Random.seed
r <- fit_model_map()
stopifnot(identical(before,.Random.seed),identical(names(r$curves),names(model_names)),
          nrow(r$d)==600, length(r$temperature)==81)
for(k in names(r$curves)){
  z <- r$curves[[k]]
  stopifnot(all(is.finite(as.matrix(z))),all(z$sd>0),
    max(abs(z$above4-(1-pnorm(4,z$mean,z$sd))))<1e-12,
    (sd(z$sd)<1e-8)==(k %in% c('LM','GLM','GAM')))
  linked <- if(k=='LM')z$mean else log(z$mean)
  stopifnot((max(abs(diff(linked,differences=2)))<1e-8)==(k %in% c('LM','GLM','VGLM')))
}
idx <- match(85,r$temperature)
stopifnot(abs(r$curves$GAM$mean[idx]-r$curves$VGAM$mean[idx])<.05,
          abs(r$curves$GAM$above4[idx]-.164)<.005,abs(r$curves$VGAM$above4[idx]-.214)<.005)
local({
  eval(parse(text=beta_fit_code))
  stopifnot(coef(fixed,matrix=TRUE)[2,2]==0,coef(varying,matrix=TRUE)[2,2]>.5)
})
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('orientation'))
  for(beds in 1:5){
    session$setInputs(intro_beds=as.character(beds))
    for(temp in c(10,20,30)){
      session$setInputs(intro_temp=temp)
      mu <- exp(log(2)+.05*(temp-20))
      label <- sprintf('%.1f%%',100*(1-sum(dpois(0:beds,mu))))
      stopifnot(grepl(label,output$intro_forecast,fixed=TRUE))
    }
    expected <- c(as.numeric(beds<2),1-sum(dpois(0:beds,2)),.5*(beds<4))
    stopifnot(max(abs(capacity_risks(beds)-expected))<1e-12)
    bars <- xml2::read_html(output$intro_risk$html)
    stopifnot(identical(xml2::xml_text(xml2::xml_find_all(bars,'//strong')),sprintf('%.1f%%',100*expected)))
  }
  page <- xml2::read_html(output$page$html)
  stopifnot(length(xml2::xml_find_all(page,'//input[@name="intro_model"]'))==5,
            length(xml2::xml_find_all(page,'//section[@class="cover-question"][h3 and p/strong and p[@class="cover-example"]]'))==3,
            grepl('#regression-questions',output$chapter_contents$html,fixed=TRUE),
            !grepl('map_plot|download_code|Chapter 14|lesson-outline|<pre',output$page$html),
            !grepl('R example|#code',output$chapter_contents$html),
            length(xml2::xml_find_all(page,'//details[@id="check" and not(@open)]'))==1,
            length(xml2::xml_find_all(page,'//*[@data-chapter="2"]'))>=1,
            length(xml2::xml_find_all(page,'//*[@id="model-map" or @id="routes"]'))==2)
  headings <- xml2::xml_attr(xml2::xml_find_all(page,'//h2[@id]'),'id')
  stopifnot(identical(headings[1:3],c('regression-questions','model-map','capacity')),
            !grepl('ward|hospital|bed',xml2::xml_text(xml2::xml_find_first(page,'//p[@class="chapter-intro"]'))))
  keys <- c('VGLM','VGAM','LM','GLM','GAM','OLS','MLE','IRLS','SE','CI','HDE','WSDM','COPS','COPSD')
  terms <- xml2::xml_find_all(page,'//strong/span[@class="cover-acronym"]')
  stopifnot(identical(xml2::xml_text(terms),keys))
  for(i in seq_along(keys)) stopifnot(grepl(course_terms()[[keys[i]]]$full,
    xml2::xml_text(xml2::xml_parent(terms[[i]])),fixed=TRUE))
  steps <- xml2::xml_find_all(page,'//div[@class="workflow"]/details')
  stopifnot(identical(xml2::xml_attr(steps,'id'),paste0('workflow-',1:4)),
            length(xml2::xml_find_all(steps[[3]],'.//details'))==0L,
            identical(xml2::xml_text(xml2::xml_find_all(steps[[3]],'.//h3')),
                      c('Parameter inference','Predictive inference')),
            identical(which(!is.na(xml2::xml_attr(steps,'open'))),1L),
            grepl('Check convergence',xml2::xml_text(steps[[2]])),
            grepl('Check predictions',xml2::xml_text(steps[[4]])),
            length(xml2::xml_find_all(steps,'.//div[@data-tex]'))==3L,
            length(xml2::xml_find_all(steps,'.//button[@class="math-link workflow-return"]'))==1L,
            round(ppois(3,2,lower.tail=FALSE),3)==.143)
  for(step in steps){
    targets <- as.integer(xml2::xml_attr(xml2::xml_find_all(step,'.//button[@data-chapter]'),'data-chapter'))
    stopifnot(length(targets)>=2,all(targets %in% seq_along(chapters)),all(targets>1))
  }
  nav <- xml2::read_html(output$chapter_contents$html)
  anchors <- sub('^#','',xml2::xml_attr(xml2::xml_find_all(nav,'//a'),'href'))
  stopifnot(all(c('scope','audience','outcomes','guide','routes') %in% anchors),
            all(anchors %in% xml2::xml_attr(xml2::xml_find_all(page,'//*[@id]'),'id')))
  for(k in names(model_names)){
    session$setInputs(intro_model=k)
    stopifnot(grepl(intro_examples[[k]],output$intro_example,fixed=TRUE))
  }
  for(id in names(model_lessons)){
    session$setInputs(chapter=chapter_index(id))
    page <- xml2::read_html(output$page$html)
    stopifnot(!grepl('map_model|data-value="compare"|map-invite',output$page$html))
  }
  session$setInputs(chapter=chapter_index('model_review'))
  page <- xml2::read_html(output$page$html)
  stopifnot(length(xml2::xml_find_all(page,'//input[@name="map_model"]'))==5,
            length(xml2::xml_find_all(page,'//*[@id="map_plot"]'))==1,
            length(xml2::xml_find_all(page,'//a[@download="five-models.R"]'))==1)
  for(k in names(model_names)){
    session$setInputs(map_model=k,map_base='GAM',map_temp=85,map_view='mean')
    stopifnot(grepl(k,output$map_equation$html),grepl(k,output$map_reading),grepl(k,output$map_values))
  }
  session$setInputs(map_base='VGLM',map_temp=70)
  stopifnot(grepl('VGLM',output$map_reading),grepl('70°C',output$map_reading))
  for(v in c('mean','sd','density','above4')){
    session$setInputs(map_view=v)
    stopifnot(nzchar(output$map_plot$src))
  }
  session$setInputs(chapter=chapter_index('vglm_framework'),fraction_mu=.3,fraction_phi=50)
  stopifnot(grepl('0.00412',output$fraction_result,fixed=TRUE),nzchar(output$fraction_plot$src))
  for(m in c(.15,.3,.6,.75)) for(phi in c(10,150)){
    session$setInputs(fraction_mu=m,fraction_phi=phi)
    stopifnot(abs(eval(parse(text=output$fraction_code))-pbeta(.4,m*phi,(1-m)*phi,lower.tail=FALSE))<1e-10)
  }
})
cat('Five-model fits, linked effects, comparison controls and beta probabilities passed.\n')
