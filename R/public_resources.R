# Public-facing reference page. Keep environment and maintenance notes in README.
references_ui <- function(chapters,workshop) {
  shiny::tagList(
    shiny::div(class='eyebrow','FURTHER READING'),
    shiny::h1('References & resources'),
    shiny::p(class='chapter-intro','Books, documentation and examples to support further study.'),
    shiny::h2('The VGAM framework'),
    shiny::p('Yee, T. W. (2015). ',shiny::tags$em('Vector Generalized Linear and Additive Models: With an Implementation in R.'),' Springer.'),
    shiny::p(shiny::a('Book and publication details ↗',href='https://doi.org/10.1007/978-1-4939-2818-7',target='_blank',rel='noopener'),' · ',shiny::a('Table of contents ↗',href='https://www.stat.auckland.ac.nz/~yee/VGLAM/toc.pdf',target='_blank',rel='noopener')),
    shiny::p('The book develops the statistical framework, estimation methods and applications of VGLMs, VGAMs and related models. The chapters in this course provide a guided introduction with worked examples and references for deeper reading.'),
    shiny::h2('Package documentation'),
    shiny::p('Use the reference manual to check the parameters, links, constraints and prediction methods for a particular family.'),
    shiny::tags$ul(
      shiny::tags$li(shiny::a('VGAM on CRAN ↗',href='https://cran.r-project.org/package=VGAM',target='_blank',rel='noopener')),
      shiny::tags$li(shiny::a('VGAM reference manual ↗',href='https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html',target='_blank',rel='noopener')),
      shiny::tags$li(shiny::a('Thomas Yee’s VGAM website ↗',href='https://www.stat.auckland.ac.nz/~yee/VGAM/',target='_blank',rel='noopener'))
    ),
    shiny::h2('Auckland workshop references'),
    shiny::p('Thomas Yee, University of Auckland, 16 December 2026. These sessions develop the VGLM framework and its extensions. Follow the related chapters for explanations, visual experiments and reproducible R examples.'),
    lapply(seq_len(nrow(workshop)),function(i)shiny::div(class='resource-card',shiny::span(class='eyebrow',paste('SESSION',i)),shiny::h3(workshop$title[i]),
      shiny::p('Yee, T. W. (2026). ',shiny::tags$em(workshop$title[i]),'. Auckland workshop, 16 December.'),
      shiny::tags$button(type='button',class='btn btn-outline-primary',`data-chapter`=chapter_index(c('links','vfl','gaitd','flation','boundary')[i]),'Explore the chapter →'))),
    shiny::tags$details(class='resource-requirements',shiny::tags$summary('Running the R examples'),
      shiny::p('Install the packages named at the start of each example. The worked applications use datasets included with VGAM. Generally-flated regression examples require VGAM 1.1-15 or later; additional packages may be needed for advanced analyses.'),
      shiny::p('Record sessionInfo() with an analysis so its package versions and numerical results can be reproduced.')),
    shiny::h2('Explore GAITD distributions'),
    shiny::p(shiny::a('Thomas Yee’s interactive GAITD companion ↗',href='https://frigau-gaitd.share.connect.posit.cloud/',target='_blank',rel='noopener')),
    shiny::p('Explore zero truncation, inflation and deflation, then more general Poisson and negative binomial modifications. Changing the probability allocation helps develop intuition for model structure and suitable starting values for estimation.'),
    shiny::h2('Real-data examples'),
    shiny::p('The application chapters use datasets distributed with VGAM. Each includes a data dictionary, fitted models, graphical checks and downloadable R code.'),
    shiny::tags$ul(lapply(c('machinists','lpossums','pneumo','hunua'),function(dataset)shiny::tags$li(shiny::a(dataset,href=paste0('https://search.r-project.org/CRAN/refmans/VGAM/html/',dataset,'.html'),target='_blank',rel='noopener')))),
    shiny::tags$details(class='chapter-reading-map',shiny::tags$summary('Reading references by chapter'),
      shiny::div(class='table-wrap',shiny::tags$table(class='learning-table',shiny::tags$thead(shiny::tags$tr(shiny::tags$th('Chapter'),shiny::tags$th('Book or documentation'),shiny::tags$th('Related workshop slides'))),
        shiny::tags$tbody(lapply(chapters,function(z)shiny::tags$tr(shiny::tags$td(z$title),shiny::tags$td(z$book_ref),shiny::tags$td(paste(z$source,'·',z$slide_pages))))))))
  )
}

workshop_citation <- function(session,pages=NULL,workshop) {
  shiny::p(class='figure-caption','Yee, T. W. (2026). ',shiny::tags$em(workshop$title[session]),'. Auckland workshop, 16 December',if(!is.null(pages))paste0(', source pages ',pages),'.')
}
chapter_reading_ui <- function(x,workshop) {
  shiny::tagList(shiny::h2('Further Reading'),shiny::p(x$book_ref),
    workshop_citation(x$source,x$slide_pages,workshop),
    shiny::p(shiny::a('VGAM family documentation ↗',href=paste0('https://cran.r-project.org/web/packages/VGAM/refman/VGAM.html#',x$help),target='_blank',rel='noopener')),
    shiny::p(shiny::a('Thomas Yee’s VGAM resources ↗',href='https://www.stat.auckland.ac.nz/~yee/VGAM/',target='_blank',rel='noopener')))
}
