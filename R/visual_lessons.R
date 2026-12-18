# Small calculations, separate from estimation on the application dataset.
visual_lessons <- list(
  likelihood=c('A likelihood surface','Intercept',-1,2,0.8,.1,
    'For two independent Poisson counts of 2 and 6 at x = 0 and 1, move the candidate intercept. Follow the best slope along the dotted line.'),
  smooth=c('One component at a time','Component updates',0,10,1,1,
    'In a Gaussian additive example, remove the other component before each update. Odd steps update the first curve and even steps update the second.'),
  penalized=c('Basis weights and roughness','Log base 10 of penalty',-4,4,0,.25,
    'Increase the penalty. The dashed lines are individual weighted basis functions. Their sum is the solid curve. Check the effective degrees of freedom.'),
  reducedrank=c('Projecting onto one dimension','Axis angle in degrees',-90,90,30,5,
    'Rotate the axis. Each segment joins a site to its rank-one reconstruction. Find an angle with small reconstruction error.'),
  cqo=c('An optimum along a gradient','Location of peak',-3,3,.5,.1,
    'Move the optimum outside the sampled range from −2 to 2. Can the observed part of the curve still show a peak?'),
  cao=c('Departures from symmetry','Right-side spread',.35,2,1,.05,
    'Change the right side of an illustrative response. Compare abundance one unit either side of the optimum with the symmetric reference.'),
  ordinal_families=c('Two cutoffs, three probabilities','Common shift on logit scale',-4,4,0,.1,
    'Shift both cumulative logits. Adjacent differences give category probabilities. Watch how the middle probability changes direction.'),
  quantiles=c('Cost of a prediction error','Target quantile',.05,.95,.5,.05,
    'Errors are observed minus predicted. Compare the loss at errors of −2 and +2 as the target changes.'),
  expectiles=c('Cost of a large miss','Weight on positive errors',.1,5,1,.1,
    'Compare the cost of errors of 1 and 2. A weight of one gives ordinary squared error.'),
  extremes=c('Tail sensitivity','GEV shape',-.4,.4,0,.02,
    'Hold location at 30 and scale at 2. Compare return levels under nearby shapes. These curves show sensitivity, not a confidence interval.'))
visual_ui <- function(id) {
  v <- visual_lessons[[id]]
  if(is.null(v))return(NULL)
  tags$details(class='ex-section applied-lab',tags$summary(v[1]),
    p('Mathematical illustration. ',v[7]),
    sliderInput(paste0('illustrate_',id),v[2],as.numeric(v[3]),as.numeric(v[4]),as.numeric(v[5]),step=as.numeric(v[6])),
    plotOutput('illustration_plot',height='310px'),uiOutput('illustration_table'))
}
visual_example <- function(id,a) {
  v <- visual_lessons[[id]]
  stopifnot(length(a)==1,is.finite(a),a>=as.numeric(v[3]),a<=as.numeric(v[4]))
  green <- '#17634b'
  blue <- '#535483'
  curves <- function(x,y,xlab,ylab) {
    matplot(x,y,type='l',col=c(green,blue,'#ab591f'),lty=1:3,lwd=2,xlab=xlab,ylab=ylab)
    if(ncol(y)>1)legend('topright',colnames(y),lty=1:ncol(y),col=c(green,blue,'#ab591f'),bty='n',cex=.8)
  }
  if(id=='likelihood'){
    b <- seq(-1,2,length.out=80)
    s <- seq(-1,3,length.out=80)
    ll <- function(b,s)dpois(2,exp(b),log=TRUE)+dpois(6,exp(b+s),log=TRUE)
    best <- log(6)-a
    return(list(draw=function(){
      contour(b,s,outer(b,s,ll),nlevels=20,xlab='Intercept',ylab='Slope')
      abline(v=a,lty=3);points(a,best,pch=19,col=green);points(log(2),log(3),pch=4,cex=1.5)
    },table=data.frame(Candidate=c('Selected','Joint maximum'),Intercept=c(a,log(2)),Slope=c(best,log(3)),Log_likelihood=c(ll(a,best),ll(log(2),log(3))))))
  }
  if(id=='smooth'){
    x <- seq(-1,1,length.out=60)
    z <- .6*x+.4*sin(9*x)
    y <- sin(3*x)+z^2
    f <- g <- rep(0,60)
    for(i in seq_len(a)){
      if(i%%2==1) f <- predict(smooth.spline(x,y-mean(y)-g,df=5),x)$y
      else g <- predict(smooth.spline(z,y-mean(y)-f,df=5),z)$y
    }
    # Order by x to show both contributions to each observation.
    return(list(draw=function()curves(x,cbind('f(x)'=f,'g(z(x))'=g),'x in observation order','Centered contribution'),
      table=data.frame(Step=a,First_RMS=sqrt(mean(f^2)),Second_RMS=sqrt(mean(g^2)),Residual_RMS=sqrt(mean((y-mean(y)-f-g)^2)))))
  }
  if(id=='penalized'){
    x <- seq(0,1,length.out=60)
    y <- sin(6*x)+.3*cos(38*x)
    B <- splines::bs(x,df=14,intercept=TRUE)
    D <- diff(diag(ncol(B)),differences=2)
    A <- solve(crossprod(B)+10^a*crossprod(D),t(B))
    b <- drop(A%*%y)
    return(list(draw=function(){
      plot(x,y,pch=16,col='grey60',ylab='Response')
      matlines(x,sweep(B,2,b,'*'),lty=2,col=blue)
      lines(x,B%*%b,col=green,lwd=3)
    },table=data.frame(Penalty=10^a,Effective_df=sum(diag(B%*%A)),Roughness=sum((D%*%b)^2))))
  }
  if(id=='reducedrank'){
    X <- cbind(c(-2,-1,-1,1,1,2),c(-1,-1,0,0,1,1))
    u <- c(cos(a*pi/180),sin(a*pi/180))
    score <- drop(X%*%u)
    P <- outer(score,u)
    return(list(draw=function(){
      plot(X,asp=1,xlim=c(-2.5,2.5),ylim=c(-2,2),xlab='Habitat variable 1',ylab='Habitat variable 2',pch=16)
      lines(outer(c(-4,4),u),col=green)
      segments(X[,1],X[,2],P[,1],P[,2],lty=2)
      points(P,pch=4,col=blue)
    },table=data.frame(Site=1:6,Score=score,Squared_error=rowSums((X-P)^2))))
  }
  if(id %in% c('cqo','cao')){
    x <- seq(-2,2,length.out=101)
    peak <- if(id=='cqo')a else 0
    spread <- if(id=='cao')a else 1
    y <- cbind(Selected=5*exp(-.5*((x-peak)/ifelse(x>peak,spread,1))^2),Reference=5*exp(-.5*x^2))
    return(list(draw=function()curves(x,y,'Site score','Expected abundance'),
      table=data.frame(Score=x,y)[seq(1,101,25),]))
  }
  if(id=='ordinal_families'){
    F <- plogis(c(-1,1)+a)
    p <- diff(c(0,F,1))
    return(list(draw=function()barplot(p,names.arg=c('Normal','Mild','Severe'),ylim=c(0,1),col=green,ylab='Probability'),
      table=data.frame(Category=c('Normal','Mild','Severe'),Cumulative=c(F,1),Probability=p)))
  }
  if(id=='extremes'){
    t <- 2:100
    z <- -log1p(-1/t)
    level <- function(k)30+2*if(abs(k)<1e-9)-log(z) else expm1(-k*log(z))/k
    y <- cbind(Selected=level(a),Lower_shape=level(a-.05),Higher_shape=level(a+.05))
    return(list(draw=function()curves(t,y,'Return period in years','Return level'),
      table=data.frame(Years=t,y)[c(1,9,49,99),],note='Dashed and dotted curves use shape minus and plus 0.05. A T-year level has annual exceedance probability 1/T under a stationary model.'))
  }
  e <- seq(-3,3,length.out=121)
  loss <- if(id=='quantiles')e*(a-(e<0)) else ifelse(e>0,a,1)*e^2
  list(draw=function()curves(e,cbind(Loss=loss),'Observed minus predicted','Loss'),
    table=data.frame(Error=e,Loss=loss)[seq(1,121,20),])
}
visual_server <- function(input,output,chapter_key) {
  scene <- reactive({
    id <- chapter_key()
    req(id %in% names(visual_lessons))
    visual_example(id,req(input[[paste0('illustrate_',id)]]))
  })
  output$illustration_plot <- renderPlot({
    par(mar=c(4,4,1,1),mgp=c(2.4,.7,0),bty='l')
    scene()$draw()
  },res=110)
  output$illustration_table <- renderUI(tagList(lab_table(scene()$table),if(!is.null(scene()$note))p(scene()$note)))
}
