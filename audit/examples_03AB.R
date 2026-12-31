library(mixedFlowR)
# Three factors, split-split plot with explicit units. Synthetic data only.
set.seed(124)
d <- expand.grid(block=factor(1:6), A=factor(1:2), B=factor(1:2), C=factor(1:2))
d$whole<-interaction(d$block,d$A,drop=TRUE); d$sub<-interaction(d$whole,d$B,drop=TRUE); d$unit<-interaction(d$sub,d$C,drop=TRUE)
d$yield<-10+as.numeric(d$A)+rnorm(6)[d$block]+rnorm(nlevels(d$whole))[d$whole]+rnorm(nlevels(d$sub))[d$sub]+rnorm(nrow(d))
m<-mixed_fit(yield~A*B*C+(1|block)+(1|whole)+(1|sub),d,
  design=list(block="block",whole="A",sub="B",randomization=list(A="whole",B="sub",C="unit")),design_action="error")
mixed_table(m,"fixed",ddf="Satterthwaite",ci="wald",design_check="error")
mixed_anova(m,"Kenward-Roger",type=2,design_check="error")
# Count GLMM conditional coefficient ratios, no population-averaged means.
z<-glmmTMB::Salamanders
q<-mixed_fit(count~mined+(1|site),z,engine="glmmTMB",family=poisson(),REML=FALSE)
mixed_table(q,"fixed",ddf="asymptotic",scale="both")
mixed_anova(q,"asymptotic",type=2)
