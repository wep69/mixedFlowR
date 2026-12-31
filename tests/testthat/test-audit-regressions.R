test_that("incompatible specifications fail before estimation", {
  d <- data.frame(y=1:4, x=1:4, id=factor(rep(1:2, each=2)))
  expect_error(mixed_fit(y~x+(1|id), d, engine="lme4", random=~1|id), "structure")
  expect_error(mixed_fit(y~x+(1|id), d, engine="lme4", ziformula=~x), "require engine")
  expect_error(mixed_fit(y~x, d, engine="nlme", family=gaussian("log"), random=~1|id), "identity-link")
  expect_error(mixed_fit(y~x+(1|id), d, engine="nlme", random=~1|id), "fixed formula")
})
test_that("Bayesian downstream functions reject non-Bayesian objects", {
  m <- lm(mpg~wt, data=mtcars)
  expect_error(mixed_posterior(m), "brmsfit")
  expect_error(mixed_pp_check(m), "brmsfit")
  expect_error(mixed_loo(m), "brmsfit")
})
test_that("prior weights reach lme4 and bootstrap keys are distinct", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal")
  w <- seq_len(nrow(d))/nrow(d)+1
  m <- mixed_fit(height~time+(1|subject), d, weights=w)
  direct <- lme4::lmer(height~time+(1|subject), data=d, weights=w)
  expect_equal(lme4::fixef(m$model), lme4::fixef(direct), tolerance=1e-8)
  expect_identical(names(mixedFlowR:::.mf_boot_fun("fixed")(m$model)), names(lme4::fixef(m$model)))
  expect_false(anyDuplicated(names(mixedFlowR:::.mf_boot_fun("variance")(m$model)))>0L)
})
test_that("beta model validates the response before fitting random effects", {
  skip_if_not_installed("glmmTMB")
  d <- data.frame(y=c(0,.2,.3,.4), id=factor(rep(1:2, each=2)))
  expect_error(mixed_beta(y~1+(1|id),d), "strictly between")
})
