# Run after installing the candidate and its optional dependencies on the local PC.
library(mixedFlowR)
set.seed(902)
d <- expand.grid(block=factor(1:12), A=factor(1:2), B=factor(1:3), C=factor(1:2))
d$wp <- interaction(d$block,d$A); d$sp <- interaction(d$wp,d$B); d$plot <- interaction(d$sp,d$C)
d$yield <- 10+as.integer(d$A)+.3*as.integer(d$B)+.2*as.integer(d$C)+rnorm(12)[d$block]+rnorm(nlevels(d$wp),0,.8)[d$wp]+rnorm(nlevels(d$sp),0,.5)[d$sp]+rnorm(nrow(d),0,.2)
d$biomass <- 2*d$yield+rnorm(nrow(d),0,.2)
d$count <- rpois(nrow(d),exp(1+.1*as.integer(d$A)+.1*as.integer(d$B)+.1*as.integer(d$C)+rnorm(12,0,.3)[d$block]+rnorm(nlevels(d$wp),0,.2)[d$wp]+rnorm(nlevels(d$sp),0,.2)[d$sp]))
d$missing <- NA_real_
des <- list(block="block",whole="A",sub="B",randomization=list(A="wp",B="sp",C="plot"),unit_strata=list(block="block",whole="wp",sub="sp"))
b <- mixed_batch(d,c("yield","biomass","count"),yield~A*B*C+(1|block)+(1|wp)+(1|sp),des,c("A","B","C","A:B","A:C","B:C","A:B:C"),factors=c("A","B","C"),fit_args=list(engine="lme4"),response_args=list(count=list(fit=list(family=poisson()),anova=list(ddf="asymptotic"))),adjust_across="BY")
print(b$ledger); print(b$tests)
print(mixed_batch_table(b,"factorial",layout="wide")); print(mixed_batch_plot(b,"significance")); print(mixed_batch_plot(b,"forest"))
mixed_batch_table(b,"factorial",format="excel",file="batch_means.xlsx")
mixed_batch_table(b,"tests",format="excel",file="batch_tests.xlsx")
# A failed response remains in the family and withholds the global adjusted decisions.
bad <- mixed_batch(d,c("yield","missing"),yield~A*B*C+(1|block)+(1|wp)+(1|sp),des,"A",fit_args=list(engine="lme4"))
print(bad$ledger); print(bad$tests)
