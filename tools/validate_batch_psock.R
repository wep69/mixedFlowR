# Independent installed-package serial/PSOCK test, including deliberate failure.
library(mixedFlowR)
stopifnot(requireNamespace('lme4',quietly=TRUE),requireNamespace('lmerTest',quietly=TRUE),requireNamespace('withr',quietly=TRUE))
set.seed(9048);d<-expand.grid(block=factor(1:16),A=factor(0:1),B=factor(1:3));d$wp<-interaction(d$block,d$A);d$plot<-interaction(d$wp,d$B)
d$y<-10+as.integer(d$A)+.5*as.integer(d$B)+rnorm(16)[d$block]+rnorm(32)[d$wp]+rnorm(nrow(d),sd=.5);d$z<-2*d$y+rnorm(nrow(d),sd=.5);d$bad<-NA_real_
des<-list(block='block',whole='A',sub='B',randomization=list(A='wp',B='plot'),unit_strata=list(block='block',whole='wp'))
args<-list(data=d,responses=c('y','z','bad'),formula=y~A*B+(1|block)+(1|wp),design=des,terms=c('A','B'),fit_args=list(engine='lme4'),allow_singular=TRUE,seed=13)
old<-.Random.seed;kind<-RNGkind();a<-do.call(mixed_batch,args);b<-do.call(mixed_batch,c(args,list(parallel='snow',ncpus=2)))
stopifnot(identical(old,.Random.seed),identical(kind,RNGkind()),identical(a$ledger$response,b$ledger$response),identical(a$ledger$status,b$ledger$status),identical(a$ledger$n_used,b$ledger$n_used),isTRUE(all.equal(a$tests,b$tests,tolerance=1e-8)),any(is.finite(a$tests$p_raw)),all(is.na(a$tests$p_across)),identical(a$tests$decision,b$tests$decision))
print(a$ledger);print(b$ledger);print(a$tests)
