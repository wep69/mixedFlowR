test_that("forest renderer aligns methods and retains unavailable intervals", {
  d <- data.frame(label=rep(c("a","b"),2),stratum="S",estimate=rep(c(1,2),2),lower=c(.5,1.5,.4,NA),upper=c(1.5,2.5,1.6,NA),method=rep(c("wald","bootstrap"),each=2))
  p <- .mf_forest_render(d,d,"fixed",ref=0)
  a <- attr(p,"mixedflow_plot_audit")$forest
  expect_equal(length(unique(a$id)),2L)
  expect_equal(sum(a$has_interval),3L)
  expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout),2L)
  expect_error(.mf_forest_render(d,d,"fixed",ref=0,axis="log10"),"Log axis")
  d$estimate[3] <- 10
  expect_error(.mf_forest_render(d,d,"fixed"),"different point estimands")
})

test_that("fixed forest matches the actual table and not a hardcoded normal interval", {
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest")
  m <- lme4::lmer(Reaction~Days+(Days|Subject),lme4::sleepstudy)
  p <- mixed_plot(m,"forest",component="fixed",ddf="Satterthwaite",design_check="warn",level=.90)
  a <- attr(p,"mixedflow_plot_audit")
  expect_equal(a$forest$lower,a$source$wald.lower)
  expect_equal(a$forest$upper,a$source$wald.upper)
  expect_equal(a$level,.90)
  expect_error(mixed_plot(m,"forest",design_check="error"),"not_declared")
})

test_that("variance and BLUP forests retain groups and distinguish missing intervals", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(diameter~(1|plate)+(1|sample),lme4::Penicillin)
  p <- mixed_plot(m,"forest",component="variance",design_check="warn")
  a <- attr(p,"mixedflow_plot_audit")
  expect_setequal(a$source$group,c("plate","sample","Residual"))
  expect_false(any(a$forest$has_interval))
  p <- mixed_plot(m,"forest",component="blup",design_check="warn")
  a <- attr(p,"mixedflow_plot_audit")
  expect_setequal(a$source$group,c("plate","sample"))
  expect_equal(nrow(a$forest),nrow(a$source))
  expect_error(mixed_plot(m,"forest",component="blup",ci="invalid",design_check="warn"),"conditional or prediction-error")
})

test_that("factorial EMM and contrast forests retain family and scale metadata", {
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .mf_test_factorial()
  p <- mixed_plot(m,"forest",component="emmeans",factors=c("A","B","C"))
  expect_equal(nrow(attr(p,"mixedflow_plot_audit")$forest),12L)
  p <- mixed_plot(m,"forest",component="contrast",factor="B",by=c("A","C"),contrast_args=list(adjust="holm"))
  a <- attr(p,"mixedflow_plot_audit")
  expect_equal(nrow(a$forest),12L)
  expect_true(all(a$source$interval_scope=="pointwise"))
})

test_that("export creates nonempty vector and raster files with physical units", {
  d <- data.frame(label=c("A","B"),stratum="S",estimate=c(1,2),lower=c(.5,1.5),upper=c(1.5,2.5),method="wald")
  p <- .mf_forest_render(d,d,"fixed")
  for(ext in c("pdf","svg","png","tiff")) {
    if(ext=="svg" && !requireNamespace("svglite",quietly=TRUE)) next
    if(ext %in% c("png","tiff") && !capabilities(ext)) next
    f <- tempfile(fileext=paste0(".",ext)); on.exit(unlink(f),add=TRUE)
    .mf_save_plot(p,f,12,9,150,"cm","white")
    expect_true(file.info(f)$size>0)
  }
})

test_that("forest and three-factor plots have reviewable visual baselines", {
  skip_if_not_installed("vdiffr")
  d <- data.frame(label=rep(c("A","B"),2),stratum="S",estimate=rep(c(1,2),2),lower=c(.5,1.5,.4,1.4),upper=c(1.5,2.5,1.6,2.6),method=rep(c("wald","bootstrap"),each=2))
  vdiffr::expect_doppelganger("forest matched interval panels",.mf_forest_render(d,d,"fixed",ref=0,language="en"))
  vdiffr::expect_doppelganger("forest matched interval overlay",.mf_forest_render(d,d,"fixed",ref=0,language="en",layout="overlay"))
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .mf_test_factorial()
  vdiffr::expect_doppelganger("three-factor alphabets",mixed_plot(m,"factorial",factors=c("A","B","C"),language="en"))
})
