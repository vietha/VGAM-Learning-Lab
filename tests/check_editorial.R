# Public-facing headings and attributed source figures remain part of the reading experience.
source('app.R')
for(x in chapters){
  headings<-vapply(names(x$sections),public_section_title,character(1))
  stopifnot(!any(grepl('^(Why |What |How |Read |Start |Begin |Build |Learn |Ask |Which |When )',headings)))
}
x<-course_registry$gaitd
stopifnot('Parent Distributions and Special Values' %in% names(x$sections),
  'The GT–Expansion Method' %in% names(x$sections))
for(page in c(7,12,15,36,38)){
  html<-paste(as.character(gaitd_source_figure(page,'Source plot')),collapse='')
  stopifnot(grepl('Generated in R',html,fixed=TRUE),
    grepl(paste0('slide ',page),html,fixed=TRUE),grepl('Interpretation.',html,fixed=TRUE),
    !grepl('<details',html,fixed=TRUE))
}
shiny::testServer(server,{
  session$setInputs(chapter=chapter_index('gaitd'))
  html<-output$page$html
  for(key in c('empirical','operators','mixtures','sleep','smoking'))stopifnot(grepl(paste0('figure_',key,'-plot'),html,fixed=TRUE))
  stopifnot(!grepl('Why a parent distribution is only a starting point',html,fixed=TRUE),
    !grepl('pinned VGAM version',html,fixed=TRUE),!grepl('Original workshop evidence',html,fixed=TRUE))
})
cat('Formal section titles and inline, interpreted source figures passed.\n')

# The reading guide must cover every chapter, including those without slides.
guide <- xml2::read_html(paste(as.character(references_ui(chapters,workshop)),collapse=''))
rows <- xml2::xml_find_all(guide,'//tbody/tr')
stopifnot(length(rows)==length(chapters),slide_range('6:6')=='slide 6',
          slide_range('3:9')=='slides 3–9',
          !grepl('NA ·|1.1-15',xml2::xml_text(guide)))
for(i in seq_along(chapters)){
  row <- rows[[i]]
  x <- chapters[[i]]
  stopifnot(as.integer(xml2::xml_attr(xml2::xml_find_first(row,'.//button'),'data-chapter'))==i,
            xml2::xml_attr(xml2::xml_find_first(row,'.//a'),'href')==chapter_help_url(x),
            (xml2::xml_text(xml2::xml_find_first(row,'./td[3]'))=='—')==is.na(x$source))
}
cat('Reading guide links and workshop citations passed.\n')
papers <- xml2::xml_find_all(guide,"//ul[contains(@class,'journal-list')]/li")
paper_urls <- xml2::xml_attr(xml2::xml_find_all(papers,'.//a'),'href')
packages <- xml2::xml_find_all(guide,"//div[@class='package-links']")
sessions <- xml2::xml_find_all(guide,"//details[contains(@class,'workshop-index') and not(@open)]//button")
stopifnot(length(papers)==length(journal_papers), length(unique(paper_urls))==length(papers),
          all(startsWith(paper_urls,'https://doi.org/')),
          identical(as.integer(xml2::xml_attr(xml2::xml_find_all(papers,'.//button'),'data-chapter')),
                    match(names(journal_papers),course_order)),
          length(packages)==3, length(xml2::xml_find_all(packages,'.//a'))==12,
          length(sessions)==nrow(workshop))
cat('Article links, software resources and compact workshop index passed.\n')
