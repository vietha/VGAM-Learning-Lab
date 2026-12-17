# Population curves, not fitted confidence limits. All three share a mean of 6 at x = 0.
spread_keys <- c('lm','poisson','vglm')
spread_colours <- c(lm='#546980',poisson='#275dcc',vglm='#00796d')

spread_curves <- function(key,b,d,x=seq(-1,1,length.out=201)) {
  stopifnot(key %in% spread_keys)
  mu <- if(key=='poisson') 6*exp(b*x) else 6+b*x
  sigma <- switch(key,lm=rep(1,length(x)),poisson=sqrt(mu),vglm=exp(d*x))
  data.frame(x=x,mu=mu,sigma=sigma,lower=mu-2*sigma,upper=mu+2*sigma)
}

# Reuse the same probability ranks so changes reflect the controls alone.
spread_observations <- function(key,b,d) {
  u <- withr::with_seed(625L,runif(120))
  z <- spread_curves(key,b,d,seq(-1,1,length.out=length(u)))
  data.frame(x=z$x,y=if(key=='poisson')qpois(u,z$mu) else qnorm(u,z$mu,z$sigma))
}

spread_equation <- function(key,b,d) {
  linear <- function(a,slope) {
    if(slope==0)return(a)
    term <- paste0(format(abs(slope),trim=TRUE),'x')
    if(!nzchar(a))return(paste0(if(slope<0)'-',term))
    paste0(a,if(slope<0)'-' else '+',term)
  }
  eq <- switch(key,
    lm=c(paste0('\\mu(x)&=',linear('6',b)),'\\sigma(x)&=1'),
    poisson=c(paste0('\\log\\mu(x)&=',linear('\\log 6',b)),'\\sigma^2(x)&=\\mu(x)'),
    vglm=c(paste0('\\mu(x)&=',linear('6',b)),paste0('\\log\\sigma(x)&=',if(d==0)'0' else linear('',d))))
  math_block(paste0('\\begin{aligned}',paste(eq,collapse='\\\\'),'\\end{aligned}'))
}

spread_lesson_ui <- function() {
  panel <- function(key,model,title,task,...) {
    tags$section(class='spread-row',style=paste0('--curve:',spread_colours[[key]]),
      h3(span(model),title),
      p(class='spread-task',task),
      div(class='spread-workspace',
        div(class='spread-graph',
          plotOutput(paste0('spread_plot_',key),height='245px'),
          textOutput(paste0('spread_change_',key))),
        div(class='spread-controls',...,uiOutput(paste0('spread_eq_',key)))))
  }
  div(class='lab-card spread-lab',
    p('In a Poisson GLM, the conditional variance equals the mean. A Gaussian VGLM can model the ',strong('standard deviation (SD) separately'),', so two groups can have the same mean but different spreads.'),
    p('The solid line shows the mean. The band extends two SDs on either side.'),
    checkboxInput('spread_points','Show simulated observations',FALSE),
    panel('vglm','VGLM','A separate equation for spread',
      'Keep the mean slope at zero and reverse the sign of the log SD slope. The wider end switches sides while the mean stays at 6.',
      sliderInput('spread_vglm_b','Mean slope',-2,2,0,step=.25,width='100%'),
      sliderInput('spread_vglm_d','Log SD slope',-1,1,.75,step=.05,width='100%')),
    tags$details(tags$summary('Compare with a Gaussian LM and a Poisson GLM'),
      panel('lm','LM','Constant variance',
        'Changing the mean slope leaves the SD fixed at 1.',
        sliderInput('spread_lm_b','Mean slope',-2,2,1.5,step=.25,width='100%')),
      panel('poisson','GLM','Variance follows the mean',
        'The band widens wherever the Poisson mean increases. Its edges illustrate spread, not possible count limits.',
        sliderInput('spread_pois_b','Log-mean slope',-.4,.4,.35,step=.05,width='100%'))))
}

spread_server <- function(input,output) {
  lapply(spread_keys,function(key){
    force(key)
    settings <- reactive({
      b <- req(switch(key,lm=input$spread_lm_b,poisson=input$spread_pois_b,vglm=input$spread_vglm_b))
      d <- if(key=='vglm')req(input$spread_vglm_d) else 0
      list(key=key,b=b,d=d)
    })
    curve <- reactive(do.call(spread_curves,settings()))
    output[[paste0('spread_eq_',key)]] <- renderUI(do.call(spread_equation,settings()))
    output[[paste0('spread_change_',key)]] <- renderText({
      z <- curve()
      sprintf('From x = −1 to 1\nMean   %.2f → %.2f\nSD   %.2f → %.2f',
              z$mu[1],tail(z$mu,1),z$sigma[1],tail(z$sigma,1))
    })
    output[[paste0('spread_plot_',key)]] <- renderPlot({
      z <- curve()
      colour <- spread_colours[[key]]
      par(mar=c(3.3,3.4,.6,.5),mgp=c(2,.55,0),bty='l',las=1,fg='#526071',col.axis='#374755',col.lab='#374755')
      plot(z$x,z$mu,type='n',ylim=c(-2,16),xlab='x',ylab='Response',yaxt='n')
      axis(2,at=seq(0,16,4))
      abline(h=seq(0,16,4),col='#dce1e7')
      polygon(c(z$x,rev(z$x)),c(z$lower,rev(z$upper)),col=adjustcolor(colour,.14),border=NA)
      if(isTRUE(input$spread_points)){
        obs <- do.call(spread_observations,settings())
        points(obs$x,obs$y,col=adjustcolor(colour,.55),pch=16,cex=.65)
      }
      lines(z$x,z$lower,col=colour,lty=2,lwd=1.6)
      lines(z$x,z$upper,col=colour,lty=2,lwd=1.6)
      lines(z$x,z$mu,col=colour,lwd=3)
    },bg='transparent',res=105,alt=paste(switch(key,lm='Gaussian LM',poisson='Poisson GLM',vglm='Gaussian VGLM'),
      'conditional mean and two-standard-deviation band. Endpoint values follow the plot.'))
  })
  invisible(NULL)
}
