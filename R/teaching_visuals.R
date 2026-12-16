# Original instructional visuals. Parameter calculations are independent of the workshop files.
teaching_figure <- function(name,alt,caption) shiny::tags$figure(class='teaching-figure',
  shiny::tags$img(src=paste0('teaching-figures/',name,'.svg'),alt=alt,loading='lazy',width=1000,height=if(name=='gaitd-heaping')480 else if(name=='gaitd-operators')700 else 550),
  shiny::tags$figcaption(caption))

gaitd_lesson_distribution <- function(parent='NB',mu=10,size=10,operation='inflation',intensity=.6) {
  stopifnot(parent %in% c('NB','Poisson'),mu>=6,mu<=14,size>=2,size<=20,
    operation %in% c('parent','inflation','deflation','alteration','truncation','combined'),intensity>=.05,intensity<=1)
  y<-0:160;f<-if(parent=='NB')dnbinom(y,mu=mu,size=size) else dpois(y,mu)
  A<-if(operation %in% c('alteration','combined'))3 else numeric()
  I<-if(operation %in% c('inflation','combined'))c(5,10,15,20) else numeric()
  D<-if(operation %in% c('deflation','combined'))c(4,6,9,11,14,16,19,21) else numeric()
  T<-if(operation %in% c('truncation','combined'))0 else numeric()
  alpha<-if(length(A)).12*intensity else 0
  phi<-if(length(I)).20*intensity else 0
  denom<-1-sum(f[match(c(A,T),y)])
  sd<-sum(f[match(D,y)])
  psi<-if(length(D)) .5*intensity*sd*(1-alpha-phi)/(denom-sd) else 0
  delta<-(1-alpha-phi+psi)/denom
  g<-delta*f;g[y %in% T]<-0
  if(length(A))g[y %in% A]<-alpha
  if(length(I))g[y %in% I]<-g[y %in% I]+phi*f[y %in% I]/sum(f[y %in% I])
  if(length(D))g[y %in% D]<-g[y %in% D]-psi*f[y %in% D]/sd
  # Check the hand-constructed law against the documented VGAM implementation.
  args<-list(x=y,a.mlm=if(length(A))A else NULL,i.mix=if(length(I))I else NULL,
    d.mix=if(length(D))D else NULL,truncate=if(length(T))T else NULL,
    pobs.mlm=alpha,pstr.mix=phi,pdip.mix=psi,byrow.aid=TRUE)
  native<-if(parent=='NB')do.call(VGAM::dgaitdnbinom,c(args,list(munb.p=mu,size.p=size))) else do.call(VGAM::dgaitdpois,c(args,list(lambda.p=mu)))
  stopifnot(min(g)>-1e-12,abs(sum(g)-1)<1e-7,max(abs(g-native))<1e-10)
  list(y=y,parent=f,probability=g,baseline=delta*f,A=A,I=I,D=D,T=T,
    alpha=alpha,phi=phi,psi=psi,delta=delta,denominator=denom,
    mean=sum(y*g),variance=sum((y-sum(y*g))^2*g))
}
gaitd_teaching_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::div(class='lab-card',shiny::h3('Parent and Modified Distributions'),
    shiny::p('The explorer compares the selected parent with a modified probability law. Gray stems represent the original parent; coloured stems and points identify the retained contribution and special-value modifications.'),
    shiny::div(class='lab-controls',shiny::selectInput(ns('parent'),'Parent distribution',c('Negative binomial'='NB','Poisson'='Poisson')),
      shiny::selectInput(ns('operation'),'Operation',c('Parent only'='parent','Inflation'='inflation','Deflation'='deflation','Alteration'='alteration','Truncation'='truncation','Combined'='combined')),
      shiny::sliderInput(ns('mu'),'Parent mean',6,14,10,step=.5),shiny::sliderInput(ns('size'),'NB size (NB parent only)',2,20,10,step=1),
      shiny::sliderInput(ns('intensity'),'Modification intensity',.05,1,.6,step=.05)),
    shiny::plotOutput(ns('plot'),height='400px'),shiny::uiOutput(ns('explanation')),
    shiny::div(class='table-wrap',shiny::tableOutput(ns('budget'))),
    shiny::p(class='figure-caption','This is a probability construction, not a fitted model. Added/subtracted components are weighted restrictions of the selected parent. Deflation is scaled to stay feasible; its absolute mass is reported in the table.'))
}
gaitd_teaching_server <- function(id) shiny::moduleServer(id,function(input,output,session){
  law<-shiny::reactive({shiny::req(input$parent,input$mu,input$size,input$operation,input$intensity);gaitd_lesson_distribution(input$parent,input$mu,input$size,input$operation,input$intensity)})
  output$plot<-shiny::renderPlot({r<-law();j<-r$y<=32;y<-r$y[j];f<-r$parent[j];g<-r$probability[j]
    par(mar=c(4.5,4.5,1,1),bty='l',cex=1.1)
    plot(y,f,type='h',lwd=6,col='#cdd3da',ylim=c(0,max(f,g)*1.15),xlab='Reported count y',ylab='Probability')
    colors<-rep('#17634b',length(y));colors[y %in% r$I]<-'#5944a2';colors[y %in% r$D]<-'#af4f35';colors[y %in% r$A]<-'#7c872b';colors[y %in% r$T]<-'#138b92'
    segments(y,0,y,g,col=colors,lwd=2);points(y,g,col=colors,pch=ifelse(y %in% r$T,1,16))
    labels<-c('Original parent','Retained/scaled parent',if(length(r$A))'Altered',if(length(r$I))'Inflated',if(length(r$D))'Deflated',if(length(r$T))'Truncated')
    cols<-c('#cdd3da','#17634b',if(length(r$A))'#7c872b',if(length(r$I))'#5944a2',if(length(r$D))'#af4f35',if(length(r$T))'#138b92')
    legend('topright',labels,col=cols,lwd=c(6,2,rep(2,length(labels)-2)),bty='n',cex=.8)
  },res=110)
  output$explanation<-shiny::renderUI({r<-law();text<-switch(input$operation,
    parent='A parent supplies a complete baseline law. Changing mean or NB size changes its broad shape; no special reporting values have yet been named.',
    inflation='Added probability is concentrated at 5, 10, 15 and 20. Parent probability still contributes there; the remaining parent contribution is rescaled so the whole law sums to one.',
    deflation='Probability is subtracted at values next to the multiples of five. Subtraction is limited by the available baseline mass. Every resulting probability must remain nonnegative.',
    alteration='The probability at 3 is replaced by an assigned mass. It is not an added component on top of the parent at 3. Depending on the parent and assigned mass, this can produce a heap or a deficit.',
    truncation='Zero is removed from the support and positive counts are conditioned on being observable. All retained probabilities increase proportionally; zero was not merely absent in one sample.',
    combined='Zero is truncated, 3 is altered, multiples of five are inflated, and neighboring values are deflated. The sets are disjoint. One shared normalizer connects all four changes.')
    shiny::div(class='callout',shiny::p(text),shiny::p(sprintf('Modified mean %.3f; variance %.3f. Displayed counts 0–32 contain %.5f probability; the remaining tail is retained in the calculations.',r$mean,r$variance,sum(r$probability[r$y<=32]))))})
  output$budget<-shiny::renderTable({r<-law();data.frame(Quantity=c('Altered mass α','Added mass φ','Subtracted mass ψ','Retained parent denominator','Parent multiplier Δ','Total probability'),Value=c(r$alpha,r$phi,r$psi,r$denominator,r$delta,sum(r$probability)))},digits=5)
})
