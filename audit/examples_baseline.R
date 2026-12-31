# Reproducible recipes for baseline APIs, not executed here.
# Three-factor split plot: A in whole plots; B x C randomized within whole plots.
set.seed(260813)
d <- expand.grid(block=factor(1:8), A=factor(c("a1","a2")), B=factor(c("b1","b2")), C=factor(c("c1","c2")))
d$whole <- interaction(d$block,d$A,drop=TRUE)
d$yield <- 20 + 2*(d$A=="a2") + 1*(d$B=="b2") + 2*(d$A=="a2" & d$B=="b2") + rnorm(nlevels(d$block),0,2)[d$block] + rnorm(nlevels(d$whole),0,1.5)[d$whole] + rnorm(nrow(d))
m <- mixedFlowR::mixed_fit(yield~A*B*C+(1|block)+(1|whole),d)
mixedFlowR::mixed_anova(m,"Satterthwaite",type=2)
# Explicit separate conditional families; future API must join by factor keys.
for (f in c("A","B","C")) {
  by <- setdiff(c("A","B","C"),f)
  e <- mixedFlowR::mixed_emmeans(m, as.formula(paste("~",f,"|",paste(by,collapse="+"))), lmer.df="satterthwaite")
  print(summary(emmeans::contrast(e,"pairwise",adjust="tukey"),infer=TRUE))
}
mixedFlowR::mixed_table(m,"fixed")
mixedFlowR::mixed_plot(m,"fixed")
# Count GLMM with independent block-level random effects
d$count <- rpois(nrow(d),lambda=exp(1.2+.2*(d$A=="a2")+.1*(d$B=="b2")+rnorm(nlevels(d$block),0,.25)[d$block]+rnorm(nlevels(d$whole),0,.2)[d$whole]))
g <- mixedFlowR::mixed_fit(count~A*B*C+(1|block)+(1|whole),d, family=poisson())
e <- mixedFlowR::mixed_emmeans(g,~A|B*C)
print(summary(e,type="response",infer=c(TRUE,FALSE)))
print(summary(emmeans::contrast(e,"pairwise",adjust="tukey"),type="response",infer=TRUE))
