# VGAM Learning Lab: probability targets for one four-category distribution.
p <- c(none=.2,mild=.3,moderate=.35,severe=.15)
stopifnot(abs(sum(p)-1)<1e-12)
F <- cumsum(p)[1:3]
continue <- vapply(1:3,function(j)sum(p[(j+1):4])/sum(p[j:4]),numeric(1))
stop <- 1-continue
print(data.frame(Threshold=1:3,Cumulative=F,
  Cumulative_logit=qlogis(F),Adjacent_log_ratio=log(p[2:4]/p[1:3]),
  Continuation_logit=qlogis(continue),Stopping_logit=qlogis(stop)))
recovered <- c(F[1],diff(F),1-F[3])
stopifnot(max(abs(recovered-p))<1e-12,
  max(abs(qlogis(continue)+qlogis(stop)))<1e-12)
# The same p vector gives several different linked quantities.
