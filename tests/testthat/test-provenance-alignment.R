test_that("alignment uses names rather than position and rejects invalid padding", {
  x <- c(c=3,a=1,b=NA_real_)
  expect_equal(mixedFlowR:::.mf_align_values(x,c("a","c"),"test"),c(1,3))
  expect_error(mixedFlowR:::.mf_align_values(c(1,3),c("a","c"),"test"),"IDs")
  expect_error(mixedFlowR:::.mf_align_values(c(a=1,b=2,c=3),c("a","c"),"test"),"Unexpected")
  expect_error(mixedFlowR:::.mf_align_values(c(a=1,a=2),"a","test"),"IDs")
})

test_that("capture retains warnings and native errors", {
  expect_warning(x <- mixedFlowR:::.mf_capture_fit({warning("native warning"); list(a=1)}),"native warning")
  expect_identical(attr(x,"mixedflow_fit_warnings"),"native warning")
  expect_error(mixedFlowR:::.mf_capture_fit(stop("native failure")),"native failure")
})

test_that("lmer residual IDs and provenance survive omissions", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal"); rownames(d) <- paste0("obs",seq_len(nrow(d)))
  d$height[2] <- NA_real_
  for (act in list(stats::na.omit,stats::na.exclude)) {
    f <- mixed_fit(height~time+(1|subject),d,na.action=act)
    z <- mixed_diagnose(f)
    expect_identical(z$residual_status,"aligned")
    expect_identical(z$residuals$observation_id,f$audit$sample$ids)
    expect_false("obs2" %in% z$residuals$observation_id)
    expect_equal(z$residuals$residual,unname(stats::residuals(f$model,type="response")[!is.na(stats::residuals(f$model,type="response"))]))
    expect_true("lme4" %in% names(f$audit$provenance$packages))
    expect_identical(f$audit$warning_capture,"fit_warnings_captured")
  }
})

test_that("contamination cluster counts follow sorted observation IDs", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal"); rownames(d) <- paste0("obs",seq_len(nrow(d)))
  d$height[2] <- NA_real_; d$height[5] <- d$height[5]+25
  f <- mixed_fit(height~time+(1|subject),d,na.action=stats::na.exclude)
  a <- mixed_contamination(f,threshold=2)
  b <- mixed_contamination(f,"subject",threshold=2)
  manual <- aggregate(as.integer(a$flag),list(cluster=d$subject[match(a$observation_id,rownames(d))]),sum)
  expect_equal(b$flag,manual$x[match(b$cluster,manual$cluster)])
  expect_equal(sum(b$flag),sum(a$flag))
})

test_that("nlme row adapter is checked under na.exclude", {
  skip_if_not_installed("nlme")
  d <- mixed_data("longitudinal"); rownames(d) <- paste0("obs",seq_len(nrow(d)))
  d$height[2] <- NA_real_
  f <- mixed_fit(height~time,d,engine="nlme",random=~1|subject,na.action=stats::na.exclude)
  expect_true(f$audit$sample$verified)
  expect_false("obs2" %in% f$audit$sample$ids)
  z <- mixed_diagnose(f)
  # Failure must be explicit if a backend version does not expose residual IDs.
  if (identical(z$residual_status,"aligned")) {
    expect_identical(z$residuals$observation_id,f$audit$sample$ids)
    expect_equal(nrow(z$residuals),stats::nobs(f$model))
  } else {
    expect_true(nzchar(z$residual_error)); expect_equal(nrow(z$residuals),0L)
  }
})
