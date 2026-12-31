test_that("enhanced fixed table matches lmerTest coefficients and t interval", {
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest")
  d <- mixed_data("longitudinal")
  m <- mixed_fit(height~time+(1|subject),d)
  a <- mixed_table(m,"fixed",ddf="Satterthwaite",level=.90)
  b <- coef(summary(lmerTest::as_lmerModLmerTest(m$model),ddf="Satterthwaite"))
  expect_identical(a$term,rownames(b)); expect_equal(a$estimate,unname(b[,1]))
  expect_equal(a$std.error,unname(b[,2])); expect_equal(a$df,unname(b[,3])); expect_equal(a$p.value,unname(b[,5]))
  expect_equal(a$wald.lower,a$estimate-stats::qt(.95,a$df)*a$std.error)
  expect_error(mixed_table(m,"fixed",ddf="backend",design_check="error"),"not_declared")
})

test_that("legacy fixed table preserved and native lmer does not invent df", {
  skip_if_not_installed("lme4")
  m<-mixed_fit(height~time+(1|subject),mixed_data("longitudinal"))
  expect_identical(names(mixed_table(m,"fixed")),c("term","estimate","std.error"))
  a<-mixed_table(m,"fixed",ddf="backend")
  expect_true(all(is.na(a$df))); expect_true(all(is.na(a$p.value)))
  expect_true(all(a$wald.method=="normal approximation"))
  expect_error(mixed_table(m,"fixed",ddf="backend",level=1),"level")
})

test_that("logit coefficients are conditional odds multipliers, not marginal means", {
  skip_if_not_installed("lme4")
  d<-lme4::cbpp
  m<-mixed_fit(cbind(incidence,size-incidence)~period+(1|herd),d,family=stats::binomial(),REML=FALSE)
  a<-mixed_table(m,"fixed",ddf="backend",scale="both")
  n<-nrow(a)/2L; expect_equal(a$estimate[n+seq_len(n)],exp(a$estimate[seq_len(n)]))
  expect_true(all(a$test.scale=="link")); expect_true(all(a$null[n+seq_len(n)]==1))
  expect_error(mixed_table(m,"fixed",ddf="Kenward-Roger"),"unavailable")
})

test_that("nlme native df and marginal F are not relabeled Type III", {
  skip_if_not_installed("nlme")
  d<-mixed_data("longitudinal")
  m<-mixed_fit(height~time,d,engine="nlme",random=~1|subject)
  a<-mixed_table(m,"fixed",ddf="backend"); b<-summary(m$model)$tTable
  expect_equal(a$df,unname(b[,3])); expect_equal(a$p.value,unname(b[,5]))
  z<-mixed_anova(m,"nlme-marginal")
  expect_equal(z[["F-value"]],stats::anova(m$model,type="marginal")[["F-value"]])
  expect_identical(attr(z,"inference")$hypothesis,"marginal")
  expect_error(mixed_anova(m,"nlme-marginal",type=3),"without type")
})

test_that("Wald omnibus tests use the requested native hypothesis", {
  skip_if_not_installed("lme4"); skip_if_not_installed("car")
  d<-mixed_data("splitplot")
  m<-mixed_fit(yield~variety*nitrogen+(1|block)+(1|block:variety),d)
  z<-mixed_anova(m,"asymptotic",type=2)
  ref<-car::Anova(m$model,type=2,test.statistic="Chisq")
  expect_equal(z[["Chisq"]],ref[["Chisq"]])
  expect_identical(attr(z,"inference")$method,"asymptotic Wald chi-square")
  expect_error(mixed_anova(m,"asymptotic",type=1),"Type II/III")
})

test_that("glmmTMB Wald omnibus and log coefficient reporting use conditional component", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("car")
  set.seed(921)
  d<-expand.grid(site=factor(seq_len(30)),mined=factor(c("yes","no")),rep=seq_len(5))
  d$count<-rpois(nrow(d),exp(1.5+0.4*(d$mined=="no")+rnorm(30,sd=.7)[d$site]))
  m<-mixed_fit(count~mined+(1|site),d,engine="glmmTMB",family=stats::poisson(),REML=FALSE)
  a<-mixed_table(m,"fixed",ddf="asymptotic",scale="both")
  expect_equal(a$estimate[a$scale=="link"],unname(glmmTMB::fixef(m$model)$cond))
  z<-mixed_anova(m,"asymptotic",type=2)
  ref<-car::Anova(m$model,type=2,test.statistic="Chisq",component="cond")
  expect_equal(z[["Chisq"]],ref[["Chisq"]])
  expect_error(mixed_anova(m,"Kenward-Roger"),"Gaussian|capability")
})

test_that("rank deficient models and explicit unsupported inference fail safely", {
  skip_if_not_installed("lme4")
  d<-mixed_data("longitudinal"); d$duplicate_time<-d$time
  m<-suppressMessages(mixed_fit(height~time+duplicate_time+(1|subject),d))
  expect_error(mixed_table(m,"fixed",ddf="backend"),"Rank-deficient")
  expect_error(mixed_anova(m,"Satterthwaite"),"Rank-deficient")
})

test_that("profile and bootstrap intervals retain coefficient identity", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m<-mixed_fit(height~time+(1|subject),mixed_data("longitudinal"))
  a<-mixed_table(m,"fixed",ddf="backend",ci="profile")
  b<-stats::confint(m$model,parm=a$term,method="profile")
  expect_equal(a$profile.lower,unname(b[a$term,1]))
  # A deterministic seed and all-replicate failure policy are checked locally.
  set.seed(1234); before<-.Random.seed
  v<-tryCatch(mixed_table(m,"fixed",ddf="backend",ci="bootstrap",B=20,seed=20),error=identity)
  expect_identical(.Random.seed,before)
  expect_false(inherits(v,"error")); if(!inherits(v,"error")) {expect_true(all(v$bootstrap.B==20)); expect_equal(nrow(attr(v,"bootstrap")$ledger),20L)}
})

test_that("recent glmmTMB small-sample capability is explicit", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("car")
  set.seed(41)
  d<-expand.grid(subject=factor(1:30),time=1:5)
  d$height<-20+2*d$time+rnorm(30,sd=2)[d$subject]+rnorm(nrow(d))
  m<-mixed_fit(height~time+(1|subject),d,engine="glmmTMB",REML=TRUE)
  meth<-utils::getS3method("Anova","glmmTMB",optional=TRUE,envir=asNamespace("car"))
  if (is.null(meth)||!"ddf" %in% names(formals(meth))) {
    expect_error(mixed_anova(m,"Satterthwaite"),"capability")
  } else {
    a<-mixed_anova(m,"Satterthwaite",type=2)
    b<-car::Anova(m$model,type=2,component="cond",test.statistic="F",ddf="satterthwaite")
    expect_identical(names(a),names(b)); expect_equal(unname(as.matrix(a)),unname(as.matrix(b)))
  }
})


test_that("enhanced inference refuses declared pseudoreplication in strict mode", {
  a <- list(replication_by_treatment=list(A=list(unreplicated=TRUE,assignment_conflict=FALSE)),
            randomization=list(A="plot"), undeclared_treatments=character(), repeat_axes="time")
  m <- structure(list(audit=list(analysis_design=a)),class="mixedflow_fit")
  expect_error(.mf_inference_design(m,"error"),"replication_risk")
  expect_warning(.mf_inference_design(m,"warn"),"replication_risk")
})
