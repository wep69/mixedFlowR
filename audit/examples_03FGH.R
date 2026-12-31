# Candidate examples for local R validation, not executed in the build environment.
library(mixedFlowR)
d <- mixed_data("longitudinal")
design <- list(subject="subject",time="time",axis_types=c(time="time"),randomization=list(treatment="subject"))
a <- do.call(mixed_design_audit,c(list(data=d,response="height"),design))
print(a$multidimensional)
if(requireNamespace("nlme",quietly=TRUE)) {
  m <- mixed_ar1(d,"height","treatment*time","time","subject",design=design,design_action="error")
  t <- mixed_table(m,"fixed",ddf="backend",language="pt",design_check="error")
  print(t); print(attr(t,"interpretation"))
  d$day <- d$time^2/3
  m2 <- mixed_car1(d,"height","treatment*day","day","subject",REML=FALSE)
  print(m2$specification)
}
# Split-plot, repeated subplots: explicit unique identifiers, not independent rows.
set.seed(2026)
s <- expand.grid(block=factor(1:5),A=factor(1:2),B=factor(1:3),time=0:4)
s$wp <- interaction(s$block,s$A); s$sp <- interaction(s$wp,s$B)
s$y <- 10 + as.integer(s$A) + .2*s$time + rnorm(nlevels(s$block))[s$block] +
  rnorm(nlevels(s$wp))[s$wp] + rnorm(nlevels(s$sp))[s$sp] + rnorm(nrow(s))
a <- mixed_design_audit(s,"y",block="block",whole="A",sub="B",subject="sp",time="time",
  randomization=list(A="wp",B="sp"),unit_strata=list(block="block",whole="wp",sub="sp"))
print(a$replication_by_treatment); print(a$multidimensional$stratum_relations)
if(requireNamespace("nlme",quietly=TRUE)) {
  m <- mixed_ar1(s,"y","A*B*time","time","sp",random=~1|block/wp/sp,
    correlation_group=c("block","wp","sp"),design=list(block="block",whole="A",sub="B",
    subject="sp",time="time",randomization=list(A="wp",B="sp"),unit_strata=list(block="block",whole="wp",sub="sp")),design_action="error")
  print(m$audit$stratum_check)
}
# Three-dimensional audit only, no separable covariance fit claimed.
z <- expand.grid(plot=1:4,day=1:3,depth=c(10,30),position=1:2)
z$y<-rnorm(nrow(z)); z$A<-factor(z$plot%%2)
print(mixed_design_audit(z,"y",subject="plot",repeat_axes=c("day","depth","position"),axis_types=c(day="time",depth="space",position="space"),randomization=list(A="plot"))$multidimensional)
