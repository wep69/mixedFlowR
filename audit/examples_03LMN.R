# Local examples, not executed in the source construction environment.
library(mixedFlowR)
set.seed(4321)
d <- expand.grid(time=0:2,row=1:2,column=1:2,B=factor(0:1),A=factor(0:1),block=factor(1:8))
d$whole <- interaction(d$block,d$A,drop=TRUE); d$plot <- interaction(d$whole,d$B,drop=TRUE)
d$yield <- 10+as.integer(d$A)+.2*d$time+rnorm(8)[d$block]+rnorm(16)[d$whole]+rnorm(nrow(d))
design <- list(block="block",whole="A",sub="B",subject="plot",repeat_axes=c("time","row","column"),axis_types=c(time="time",row="space",column="space"),randomization=list(A="whole",B="plot"),unit_strata=list(block="block",whole="whole"))
print(do.call(mixed_design_audit,c(list(data=d,response="yield"),design))$replication_by_treatment)
if(requireNamespace("sommer",quietly=TRUE)&&utils::packageVersion("sommer")>="4.5.32") {
  m <- mixed_spatiotemporal(d,"yield","A*B+time+row+column","time","plot",second_axis="row",third_axis="column",axis_structures=c("ar1","ar1","ar1"),random_groups=c("block","whole"),design=design)
  print(m$specification$axis_support); print(m$specification$rcov)
  dg <- mixed_diagnose(m,covariance=TRUE)$covariance; print(dg$screen); print(dg$matrix)
  # Strict mixedFlowR fixed inference remains unavailable for this unverified pairing adapter.
}
if(requireNamespace("nlme",quietly=TRUE)) {
  v <- expand.grid(time=0:5,A=factor(0:1),block=factor(1:10)); v$id<-interaction(v$block,v$A,drop=TRUE)
  v$y <- 10+.2*v$time+.6*(v$A=="1")+rnorm(20)[v$id]+rnorm(nrow(v))
  des <- list(whole="A",subject="id",repeat_axes="time",randomization=list(A="id"),unit_strata=list(id="id"))
  a <- mixed_fit(y~A+time,v,engine="nlme",random=~1|id,design=des)
  b <- mixed_fit(y~A+time,v,engine="nlme",random=~1|id,correlation=nlme::corAR1(form=~time|id),design=des)
  print(mixed_compare(iid=a,AR1=b,method="covariance-information"))
  print(mixed_diagnose(b,covariance=TRUE)$covariance$acf)
}
# Run from package source only after installing candidate into isolated library.
# source("data-raw/simulations/run_repeated_simulations.R")
# x <- run_repeated_scenario("SIM26",n_rep=10L) # smoke test, not evidence for gates
# print(summarise_repeated_scenario(x))
