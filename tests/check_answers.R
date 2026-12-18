# Independent calculations for all numeric items. Order within a lesson follows
# its numeric prompts. No response keys or displayed rounded answers are inputs.
source('app.R')
expected <- list(
  orientation=4*2, r_basics=5-3.257, glm=c(2+3*4,exp(log(6)),sqrt(9)),
  gam_foundations=c(1+.8-.3,exp(log(2)),12+2*5),
  likelihood=c(6/.5-4/.5,2*(-21+25),1/sqrt(25)),
  vglm_framework=c(-1+.1*3,exp(log(4))^2,2*3-1),
  links=c(qlogis(.8),plogis(.8),exp(.5+.25*2),.2+.8*dpois(0,3)),
  irls=c(exp(log(5)),(3-1)/1,(6-4)/4),constraints=c(3-2,-1*.6,3+2),
  design=c(20*3,-1+5*.4,2*3),inference=c(.6/.2,1+qnorm(.025)*.2,2*(44-40)),
  smooth=c(-1+.7+.8,.6+.4,exp(.4)),penalized=c(diff(c(1,4,5),differences=2),3*(-2)^2,sum(.5,.7,.6)),
  model_review=c(exp(log(1.25)),exp(2*log(2))),reducedrank=c(min(5,3),2*3-4,1-2*.6),
  rr_fit=c(2*.5-.2,exp(log(1.5)),121-116),drr=c(6*4,2+3*.5,-2*.4),
  rcim=c(30*40/120,(16-9)/sqrt(9),.5*(-2)),cqo=c(4/2,1+4*2-2^2,-2*2),
  cao=c(exp(.5-.5),sum(diff(sign(diff(c(1,4,2,5,1))))<0),.9-.2),
  location_scale=c(3+2*2,exp(-.5),2*1.96*2),families=c(dpois(0,2),4+4^2/2,6/3),
  case_counts=c(sum(6,3,1),weighted.mean(0:2,c(6,3,1)),2^2/(6-2),sqrt(9)-sqrt(16)),
  zip=c(.4+.6*.2,.2/.5,.8*.1),case_zeros=c(12/40,40*.25,mean(c(.1,.7))),
  continuous=c(6/2,4^2/2,100*expm1(log(1.2))),bivariate=c(2*5*.3,4+9-2*2,2*3/2),
  copula=c(80/100,.4*.7,1-.6-.7+.5),categorical=c(5-1,1-.3-.45,.2+.5),
  factor_predictors=c(6-1,-.7,1/4),nominal=c(3/(2+3+1),1/(1+3*exp(0)),log(.4/.2),.6-.2),
  case_ordinal=c(sum(18,9,3),3/30,.85-.55),ordinal_families=c(6-1,.3/.8,.5/.8,2^2),
  partial_po=c(1+3,3*3,5-1,2/2),smooth_ordinal=c(.5+1.2-(-2+1.2),exp(log(1.8)),1-.8),
  quantiles=c(.75*4,.25*4,19-8),expectiles=c(2*3^2,.5*4^2,mean(c(1,2,9))),
  extremes=c(1/50,1-1/20,1-.99^10),censored=c(.15,1-.7,.65-.2),
  survival=c(1-.35,.6/.8,8*1.25),capture=c(1-dpois(0,1),80/.8,150-105),
  case_ecology=c(.75/.25,plogis(-1),-log(.8)),vfl=c(6/3,5*1.4,.8-.3),
  gaitd=c(1-.15-.25,.24/(1-.2),.8*.1+.2,.9*4+.1*9),
  flation=c(dpois(0,1),exp(-2*exp(-log(2))),4*(1-.3)),boundary=c(2/.5,3/1.5,2*(18-13)),
  ts_start=c(c(5,8,6,9)[4-2],30-3,100*(46/40-1)),ts_ar=c(2+.6*10,2/(1-.6),4+.5*(-2)),
  ts_integrated=c(9-12,diff(c(3,6,11),differences=2),100+sum(2,-1,4)),
  ts_var=c(3^2,1+.5*6-.2*5,max(abs(c(-.6,.8)))),
  ts_vol=c(.2+.5*(-2)^2,.1+.2*4+.7*2,.12+.83),ts_ecm=c(15-2*6,-.4*3,5*.8^2),
  software=c(12*3,4-1,exp(1.5)),validation=c(250*.2,mean(abs(c(-2,1,3))),sqrt(mean(c(3,4)^2))),
  companions=3-2,m1=c(.2^2,dbinom(1,2,.2),4/36),m2=c(.9-.4,ppois(2,2,lower.tail=FALSE)),
  m3=c(.75*2+.25*6,12-3^2,5+2,100^2),m4=c(-3/(2*3),4+9+2*3,sqrt(4*9)),
  m5=c(.25/.75,4/5,plogis(qlogis(.2)+log(2)),.9*5),m6=c(6*2,2*.2*.8,.3*.02),
  m7=c(sum(c(1,2,-1)*3:5),det(matrix(c(1,2,2,4),2)),3/1),m8=c(9/12,20/(.5*.5),1/sqrt(4)),
  m9=c(6/3,exp(log(2)+(4-2)/2),1.6/4),m10=c(.4/.16,.4+.15*qnorm(.975),exp(.4)),
  m11=c(2*40+2*4,log(100)-2*2,2*(25-21)),m12=c(diff(c(1,5,5),differences=2)^2,4/(10-2),10^-2))
stopifnot(setequal(names(expected),names(exercise_bank)))
for(id in names(exercise_bank)){
  i <- 0
  for(q in exercise_bank[[id]]){
    if(q$type=='number'){
      i <- i+1
      if(!isTRUE(grade_exercise(q,expected[[id]][i])))stop(q$id)
    } else {
      # Check every possible combination, including incomplete and extra selections.
      n <- length(q$choices)
      subsets <- unlist(lapply(seq_len(n),function(k)combn(n,k,simplify=FALSE)),recursive=FALSE)
      hits <- Filter(function(s)isTRUE(grade_exercise(q,s)),subsets)
      stopifnot(length(hits)==1,setequal(hits[[1]],q$answer),!anyDuplicated(tolower(trimws(q$choices))))
    }
  }
  stopifnot(i==length(expected[[id]]))
}
cat(length(unlist(expected)),'independent calculations and all choice combinations passed.\n')
