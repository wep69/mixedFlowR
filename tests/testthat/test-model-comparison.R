test_that("different fixed effects are not LRT-compared under REML", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal")
  a <- mixed_fit(height~time+(1|subject),d,REML=TRUE)
  b <- mixed_fit(height~treatment+time+(1|subject),d,REML=TRUE)
  expect_error(mixed_compare(a,b,method="LRT"),"require ML")
})

test_that("information comparison does not declare an automatic winner", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal")
  a <- mixed_fit(height~time+(1|subject),d,REML=FALSE)
  b <- mixed_fit(height~treatment+time+(1|subject),d,REML=FALSE)
  z <- mixed_compare(a,b)
  expect_true(all(c("AIC","BIC","logLik") %in% names(z)))
  expect_false("winner" %in% names(z))
})

test_that("equal row counts do not establish equal analysis samples", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~Days+(1|Subject),d[-1,],REML=FALSE)
  b <- mixed_fit(Reaction~Days+(1|Subject),d[-2,],REML=FALSE)
  expect_error(mixed_compare(a,b),"identical analysis rows")
})

test_that("ML and REML are never silently mixed", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~Days+(1|Subject),d,REML=FALSE)
  b <- mixed_fit(Reaction~Days+(1|Subject),d,REML=TRUE)
  expect_error(mixed_compare(a,b),"mix ML and REML")
})

test_that("strict nesting is checked and LRT agrees with native ML", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~1+(1|Subject),d,REML=FALSE)
  b <- mixed_fit(Reaction~Days+(1|Subject),d,REML=FALSE)
  c <- mixed_fit(Reaction~I(Days^2)+(1|Subject),d,REML=FALSE)
  expect_error(mixed_compare(b,c,method="LRT"),"strictly nested")
  z <- mixed_compare(b,a,method="LRT")
  ref <- stats::anova(a$model,b$model,refit=FALSE)
  expect_equal(z$Chisq,ref$Chisq)
  expect_equal(z[["Pr(>Chisq)"]],ref[["Pr(>Chisq)"]])
})

test_that("variance-component changes are not naive fixed-effect LRTs", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~Days+(1|Subject),d,REML=FALSE)
  b <- mixed_fit(Reaction~Days+(Days|Subject),d,REML=FALSE)
  expect_error(mixed_compare(a,b,method="LRT"),"strictly nested|Random-effect")
})

test_that("nlme REML mean comparisons are rejected", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~1,d,engine="nlme",random=~1|Subject)
  b <- mixed_fit(Reaction~Days,d,engine="nlme",random=~1|Subject)
  expect_error(mixed_compare(a,b),"require ML")
})

test_that("analysis sample audit detects loss of replication after missing covariates", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  d$tr <- factor(ifelse(as.integer(d$Subject)<=9L,"A","B"))
  d$x <- d$Days
  ids <- unique(d$Subject[d$tr=="B"])
  d$x[d$Subject %in% ids[-1L]] <- NA_real_
  # Same input design has many units, but the fitted sample has only one B subject.
  args <- list(randomization=list(tr="Subject"),subject="Subject",repeat_axes="Days")
  expect_error(mixed_fit(Reaction~tr+x+(1|Subject),d,na.action=stats::na.omit,
    design=args,design_action="error"),"Analysis sample has replication")
})

test_that("glmmTMB comparison records actual likelihood method", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  a <- mixed_fit(Reaction~1+(1|Subject),d,engine="glmmTMB",REML=FALSE)
  b <- mixed_fit(Reaction~Days+(1|Subject),d,engine="glmmTMB",REML=FALSE)
  z <- mixed_compare(a,b)
  expect_equal(z$likelihood,rep("ML",2))
  expect_equal(z$n_used,rep(nrow(d),2))
  expect_error(mixed_compare(a,b,method="LRT"),"exactly two lmer")
})

test_that("cluster covariance aligns a declared cluster to omitted rows", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  d <- lme4::sleepstudy
  d$x <- d$Days; d$x[c(2,40)] <- NA_real_
  a <- mixed_fit(Reaction~x+(1|Subject),d,REML=FALSE,na.action=stats::na.omit)
  ids <- rownames(stats::model.frame(a$model))
  ref <- clubSandwich::vcovCR(a$model,cluster=d$Subject[match(ids,rownames(d))],type="CR2")
  expect_equal(mixed_robust_vcov(a,"Subject"),ref)
  expect_error(mixed_robust_vcov(a,"absent"),"Unknown cluster")
})
