# N01-N09: differential tests of named estimands; N10 deliberately has no generic test.
.mf_contract_equal <- function(actual,reference,atol=1e-8,rtol=1e-6) {
  expect_identical(dim(actual),dim(reference))
  expect_identical(names(actual),names(reference))
  expect_identical(dimnames(actual),dimnames(reference))
  expect_true(length(actual)>0L && all(is.finite(actual)) && all(is.finite(reference)))
  expect_true(all(abs(actual-reference)<=atol+rtol*abs(reference)))
}
.mf_contract_data <- function() {
  withr::with_seed(1048L,{
    d<-expand.grid(x=0:4,id=factor(1:40));d$y<-10+.7*d$x+rnorm(40,sd=2)[d$id]+rnorm(nrow(d),sd=.7); d
  })
}
test_that('N01 wrapper estimates predictions and covariance equal an independent native lme4 fit', {
  skip_if_not_installed('lme4');skip_if_not_installed('withr')
  d<-.mf_contract_data();m<-mixed_fit(y~x+(1|id),d,engine='lme4',REML=FALSE);r<-lme4::lmer(y~x+(1|id),data=d,REML=FALSE)
  .mf_contract_equal(lme4::fixef(m$model),lme4::fixef(r));.mf_contract_equal(as.matrix(vcov(m$model)),as.matrix(vcov(r)))
  .mf_contract_equal(predict(m$model,re.form=NA),predict(r,re.form=NA))
})
test_that('N02 and N03 coefficient and omnibus tests match independent lmerTest fit', {
  skip_if_not_installed('lme4');skip_if_not_installed('lmerTest');skip_if_not_installed('withr')
  d<-.mf_contract_data();m<-mixed_fit(y~x+(1|id),d,engine='lme4');r<-lmerTest::lmer(y~x+(1|id),data=d,REML=TRUE)
  a<-suppressWarnings(mixed_table(m,'fixed',ddf='Satterthwaite',level=.95)); b<-coef(summary(r,ddf='Satterthwaite'))
  expect_identical(a$term,rownames(b)); for(j in seq_along(c('estimate','std.error','df','statistic','p.value'))) {
    k<-c('estimate','std.error','df','statistic','p.value')[j]; .mf_contract_equal(unname(a[[k]]),unname(b[,j]))
  }
  .mf_contract_equal(a$wald.lower,unname(b[,1]-qt(.975,b[,3])*b[,2]));.mf_contract_equal(a$wald.upper,unname(b[,1]+qt(.975,b[,3])*b[,2]))
  z<-suppressWarnings(mixed_anova(m,ddf='Satterthwaite',type=3)); ref<-as.data.frame(anova(r,type=3,ddf='Satterthwaite'))
  expect_identical(rownames(z),rownames(ref));for(k in c('NumDF','DenDF','F value','Pr(>F)')) .mf_contract_equal(z[[k]],ref[[k]])
})
test_that('N04 equivalent Gaussian ML models agree across lme4 and nlme', {
  skip_if_not_installed('lme4');skip_if_not_installed('nlme');skip_if_not_installed('withr')
  d<-.mf_contract_data();m<-mixed_fit(y~x+(1|id),d,engine='lme4',REML=FALSE);r<-mixed_fit(y~x,d,engine='nlme',random=~1|id,REML=FALSE)
  expect_false(lme4::isSingular(m$model));.mf_contract_equal(lme4::fixef(m$model),nlme::fixef(r$model),1e-5,1e-4)
  V<-function(tau,sigma) matrix(tau,5,5)+diag(sigma,5)
  vm<-V(as.numeric(lme4::VarCorr(m$model)$id[1,1]),sigma(m$model)^2);vr<-as.matrix(nlme::getVarCov(r$model,individuals=levels(d$id)[1],type='marginal')[[1L]])
  .mf_contract_equal(unname(vm),unname(vr),1e-5,1e-4)
  .mf_contract_equal(unname(predict(m$model,newdata=d,re.form=NA)),unname(predict(r$model,newdata=d,level=0)),1e-5,1e-4)
})
test_that('N04 equivalent Gaussian ML models agree across lme4 and glmmTMB', {
  skip_if_not_installed('lme4');skip_if_not_installed('glmmTMB');skip_if_not_installed('withr')
  d<-.mf_contract_data();m<-mixed_fit(y~x+(1|id),d,engine='lme4',REML=FALSE);r<-mixed_fit(y~x+(1|id),d,engine='glmmTMB',REML=FALSE)
  expect_true(mixed_diagnose(m)$converged);expect_true(mixed_diagnose(r)$converged);expect_false(lme4::isSingular(m$model))
  .mf_contract_equal(lme4::fixef(m$model),glmmTMB::fixef(r$model)$cond,1e-5,1e-4)
  V<-function(tau,sigma) matrix(tau,5,5)+diag(sigma,5)
  .mf_contract_equal(V(as.numeric(lme4::VarCorr(m$model)$id[1,1]),sigma(m$model)^2),V(as.numeric(glmmTMB::VarCorr(r$model)$cond$id[1,1]),sigma(r$model)^2),1e-5,1e-4)
  .mf_contract_equal(unname(predict(m$model,re.form=NA)),unname(predict(r$model,re.form=NA)),1e-5,1e-4)
})
test_that('N05 and N06 native ML LRT and CR2 covariance agree with wrappers', {
  skip_if_not_installed('lme4');skip_if_not_installed('withr')
  d<-.mf_contract_data();a<-mixed_fit(y~1+(1|id),d,REML=FALSE);b<-mixed_fit(y~x+(1|id),d,REML=FALSE);r0<-lme4::lmer(y~1+(1|id),d,REML=FALSE);r1<-lme4::lmer(y~x+(1|id),d,REML=FALSE)
  r<-anova(r0,r1,refit=FALSE);z<-mixed_compare(a,b,method='LRT');.mf_contract_equal(z$Chisq[-1L],r$Chisq[-1L]);.mf_contract_equal(z[['Pr(>Chisq)']][-1L],r[['Pr(>Chisq)']][-1L])
  skip_if_not_installed('clubSandwich');.mf_contract_equal(as.matrix(mixed_robust_vcov(b,'id')),as.matrix(clubSandwich::vcovCR(r1,cluster=d$id,type='CR2')))
})
test_that('N07 EMM grid and adjusted contrast agree with independent native fit', {
  skip_if_not_installed('lme4');skip_if_not_installed('emmeans');skip_if_not_installed('lmerTest');skip_if_not_installed('withr')
  d<-.mf_contract_data();d$A<-factor(d$x);m<-mixed_fit(y~A+(1|id),d);r<-lme4::lmer(y~A+(1|id),d)
  a<-mixed_emmeans(m,~A,lmer.df='satterthwaite');b<-emmeans::emmeans(r,~A,lmer.df='satterthwaite');a1<-as.data.frame(a);b1<-as.data.frame(b)
  expect_identical(a1$A,b1$A);for(k in c('emmean','SE','df')) .mf_contract_equal(a1[[k]],b1[[k]])
  a2<-as.data.frame(emmeans::contrast(a,'pairwise',adjust='tukey'));b2<-as.data.frame(emmeans::contrast(b,'pairwise',adjust='tukey'))
  expect_identical(a2$contrast,b2$contrast);for(k in c('estimate','SE','df','p.value')) .mf_contract_equal(a2[[k]],b2[[k]])
})
