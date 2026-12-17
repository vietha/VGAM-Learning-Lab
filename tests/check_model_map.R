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
  keys <- c('LM','GLM','VGLM','VGAM','GAM','OLS','MLE','IRLS','SE','CI','HDE','WSDM','COPS','COPSD')
  terms <- xml2::xml_find_all(page,'//strong/span[@class="cover-acronym"]')
  stopifnot(identical(xml2::xml_text(terms),keys))
  for(i in seq_along(keys)) stopifnot(grepl(course_terms()[[keys[i]]]$full,
    xml2::xml_text(xml2::xml_parent(terms[[i]])),fixed=TRUE))
  stopifnot(!grepl('cap-table|dispersion-example',output$page$html))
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
    example <- xml2::xml_text(xml2::read_html(output$intro_example$html))
    stopifnot(all(vapply(intro_examples[[k]],grepl,logical(1),x=example,fixed=TRUE)),
              grepl('variance',example,fixed=TRUE))
  }
  for(id in names(model_lessons)){
    session$setInputs(chapter=chapter_index(id))
    page <- xml2::read_html(output$page$html)
    stopifnot(!grepl('map_model|data-value="compare"|map-invite',output$page$html))
  }
  session$setInputs(chapter=chapter_index('model_review'))
  page <- xml2::read_html(output$page$html)
  stopifnot(length(xml2::xml_find_all(page,'//table[@class="cap-table"]'))==1L,
    !grepl('model-overview|map-equations|Five regression frameworks at a glance',output$page$html),
    !grepl('#model-overview',output$chapter_contents$html,fixed=TRUE))
  theory <- xml2::xml_find_first(page,'//div[@data-value="theory"]')
  application <- xml2::xml_find_first(page,'//div[@data-value="application"]')
  general <- xml2::xml_find_all(page,'//*[@class="chapter-introduction" or @class="objectives" or @id="theory"]')
  stopifnot(!any(grepl('moisture|drying|batch|temperature|4%',xml2::xml_text(general),ignore.case=TRUE)),
            grepl('4% moisture',xml2::xml_text(application),fixed=TRUE),
            !grepl('[[:cntrl:]]',paste(xml2::xml_attr(xml2::xml_find_all(application,'//*[@data-tex]'),'data-tex'),collapse='')))
  snippets <- xml2::xml_text(xml2::xml_find_all(application,'.//pre/code'))
  stopifnot(length(snippets)==5L,
    length(xml2::xml_find_all(theory,'.//section[@class="lesson-step"]'))==6L,
    length(xml2::xml_find_all(theory,'.//pre|.//*[@id="map_plot"]'))==0L,
    length(xml2::xml_find_all(application,'.//*[@id="map_plot"]'))==1L)
  example <- new.env()
  withr::with_preserve_seed(for(snippet in snippets)eval(parse(text=snippet),example))
  stopifnot(isTRUE(all.equal(example$curves,r$curves)),
    abs(example$results['GAM','above4']-.164)<.005,
    abs(example$results['VGAM','above4']-.214)<.005)
  table <- xml2::xml_find_first(theory,'.//table[@class="cap-table"]')
  stopifnot(identical(xml2::xml_text(xml2::xml_find_all(table,'.//thead//th'))[-1],names(model_names)),
            length(xml2::xml_find_all(table,'.//button'))==0L)
  fit_rows <- xml2::xml_find_all(table,'.//tbody[@class="cap-fits"]/tr[td]')
  observed <- do.call(rbind,lapply(fit_rows,function(row)xml2::xml_text(xml2::xml_find_all(row,'./td'))))
  stopifnot(nrow(observed)==3L,ncol(observed)==5L)
  linear <- function(y)max(abs(diff(y,differences=2))) < 1e-8
  for(i in seq_along(model_names)){
    curve <- example$curves[[i]]
    eta <- if(observed[1,i]=='Identity')curve$mean else log(curve$mean)
    spread <- if(sd(curve$sd)<1e-8)'Constant' else if(linear(log(curve$sd)))'Linear' else 'Smooth'
    stopifnot(observed[1,i]==if(i==1)'Identity' else 'Log',
              observed[2,i]==if(linear(eta))'Linear' else 'Smooth',
              observed[3,i]==spread)
  }
  stopifnot(all(round((4-example$results[c('GAM','VGAM'),'mean'])/
    example$results[c('GAM','VGAM'),'sd'],2)==c(.98,.79)))
  rows <- xml2::xml_find_all(table,'.//tbody[@class="cap-options"]/tr[td]')
  capability <- vapply(rows,function(row)paste(as.integer(xml2::xml_text(
    xml2::xml_find_all(row,'./td/span[@aria-hidden]'))=='✓'),collapse=''),character(1))
  stopifnot(identical(capability,c('01111','01111','01111','00101','00011','00001')),
            length(xml2::xml_find_all(page,'//details[contains(@class,"dispersion-example") and not(@open)]//div[@data-tex]'))==3L)
  for(k in c(4,1)){
    y <- 0:500
    stopifnot(abs(sum((y-2)^2*dnbinom(y,size=k,mu=2))-(2+4/k))<1e-10)
  }
  keys <- names(model_names)
  stopifnot(!grepl('map_base|map_model|Compare VGAM with',output$page$html),
    length(xml2::xml_find_all(page,'//input[@name="map_lines" and @checked]'))==5,
    length(xml2::xml_find_all(page,'//*[@id="map_plot"]'))==1,
    length(xml2::xml_find_all(page,'//a[@download="five-models.R"]'))==1)
  for(v in c('mean','sd','density','above4')){
    for(visible_keys in list(keys,'LM',c('GAM','VGAM'))){
      session$setInputs(map_lines=visible_keys,map_temp=85,map_view=v)
      values <- xml2::read_html(output$map_values)
      stopifnot(nzchar(output$map_plot$src),grepl('85°C',output$map_reading),
        identical(trimws(xml2::xml_text(xml2::xml_find_all(values,'//tbody/tr/td[1]'))),visible_keys))
    }
  }
  session$setInputs(map_lines=character())
  stopifnot(grepl('Show all models',output$map_reading),is.null(output$map_values))
  session$setInputs(chapter=chapter_index('vglm_framework'),fraction_mu=.3,fraction_phi=50)
  stopifnot(grepl('0.00412',output$fraction_result,fixed=TRUE),nzchar(output$fraction_plot$src))
  for(m in c(.15,.3,.6,.75)) for(phi in c(10,150)){
    session$setInputs(fraction_mu=m,fraction_phi=phi)
    stopifnot(abs(eval(parse(text=output$fraction_code))-pbeta(.4,m*phi,(1-m)*phi,lower.tail=FALSE))<1e-10)
  }
})
cat('Five-model fits, linked effects, comparison controls and beta probabilities passed.\n')

# Chapter 6 illustrates population spread, independently of the fitted curves.
for(b in c(-2,0,2)){
  lm_curve <- spread_curves('lm',b,0)
  stopifnot(identical(lm_curve,spread_curves('vglm',b,0)),
    all(lm_curve$sigma==1),all(lm_curve$mu==6+b*lm_curve$x))
}
for(b in c(-.4,0,.4)){
  z <- spread_curves('poisson',b,0)
  stopifnot(max(abs(z$sigma^2-z$mu))<1e-12,
    all(spread_observations('poisson',b,0)$y %% 1 == 0))
}
for(d in c(-1,0,1)){
  z <- spread_curves('vglm',0,d)
  stopifnot(all(z$mu==6), max(abs(z$upper-z$lower-4*exp(d*z$x)))<1e-12)
}
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('vglm_framework'),spread_lm_b=1.5,
    spread_pois_b=.35,spread_vglm_b=0,spread_vglm_d=.75,spread_points=FALSE)
  for(key in spread_keys){
    stopifnot(nzchar(output[[paste0('spread_plot_',key)]]$src),
      grepl('data-tex',output[[paste0('spread_eq_',key)]]$html))
  }
  before <- output$spread_plot_vglm$src
  session$setInputs(spread_points=TRUE)
  stopifnot(!identical(before,output$spread_plot_vglm$src))
  session$setInputs(spread_vglm_b=1.5,spread_vglm_d=0,spread_pois_b=0)
  stopifnot(identical(output$spread_change_lm,output$spread_change_vglm),
    grepl('6.00 → 6.00',output$spread_change_poisson,fixed=TRUE))
})
cat('Chapter 6 conditional spread, simulated points and slider updates passed.\n')
