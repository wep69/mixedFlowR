# Candidate examples. Run locally after installing the candidate package.
library(mixedFlowR)
set.seed(431)
d <- expand.grid(block=factor(1:10),A=factor(1:2),B=factor(1:3),C=factor(1:2))
d$wp <- interaction(d$block,d$A); d$sp <- interaction(d$wp,d$B); d$plot <- interaction(d$sp,d$C)
eta <- 3+.15*(d$A=="2")+.1*as.integer(d$B)+.2*(d$C=="2")+rnorm(10,0,.3)[d$block]+rnorm(nlevels(d$wp),0,.25)[d$wp]+rnorm(nlevels(d$sp),0,.2)[d$sp]
d$y <- eta+rnorm(nrow(d),0,.2); d$count <- rpois(nrow(d),exp(eta))
des <- list(block="block",whole="A",sub="B",randomization=list(A="wp",B="sp",C="plot"),unit_strata=list(block="block",whole="wp",sub="sp"))
m <- mixed_fit(y~A*B*C+(1|block)+(1|wp)+(1|sp),d,design=des)
# ANOVA can inform the scientific question, but never selects comparisons automatically.
print(mixed_anova(m,ddf="Satterthwaite",design_check="error"))
z <- mixed_cld(m,factors=c("A","B","C"),ddf="satterthwaite")
print(z); print(attr(z,"families")); print(attr(z,"contrasts")); print(attr(z,"inference"))
# Poisson GLMM: display back-transformed EMMs, test log-scale differences.
g <- mixed_fit(count~A*B*C+(1|block)+(1|wp)+(1|sp),d,family=poisson(),design=des)
z2 <- mixed_cld(g,factors=c("A","B","C"),scale="response",test_scale="link")
print(z2); print(attr(z2,"contrasts"))
# Explicitly different estimand: difference between back-transformed EMMs.
z3 <- mixed_cld(g,factors=c("A","B","C"),scale="response",test_scale="response",ddf="asymptotic")
print(z3)
