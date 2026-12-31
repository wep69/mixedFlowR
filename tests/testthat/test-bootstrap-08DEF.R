test_that("replicate RNG streams are reproducible and restore the caller RNG", {
  skip_if_not_installed("withr",minimum_version="2.5.0")
  set.seed(82); old <- .Random.seed; kind <- RNGkind()
  a <- .mf_boot_streams(4L,19L); b <- .mf_boot_streams(4L,19L)
  expect_identical(a,b); expect_identical(.Random.seed,old); expect_identical(RNGkind(),kind)
  expect_identical(a[[2L]],parallel::nextRNGStream(a[[1L]]))
  expect_equal(length(unique(a)),4L)
})

test_that("BLUP bootstrap simulates named truth and estimates prediction error", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
  sim <- .mf_boot_blup_simulate(m)
  expect_equal(length(sim$y),stats::nobs(m))
  expect_identical(names(sim$truth),names(.mf_boot_blup_values(m)))
  b <- suppressWarnings(mixed_boot(m,"blup",B=3,seed=19))
  expect_equal(unname(b$t0),unname(.mf_boot_blup_values(m)))
  expect_true(any(is.finite(b$t))); expect_true(all(is.na(b$confint)))
  expect_identical(b$interval,"prediction-error")
  expect_match(b$scope,"not conditional")
  expect_error(suppressWarnings(mixed_boot(lme4::lmer(Reaction~Days+(Days|Subject),lme4::sleepstudy),"blup",B=2)),"iid Gaussian")
})

test_that("pairwise decisions are invariant to reversing pair orientation and row order", {
  z <- data.frame(dummy=1); a <- data.frame(family=c("F1","F1"),factor="A",level1=c("a","a"),level2=c("b","c"),p.value=c(.01,.9))
  attr(z,"families")<-data.frame(family="F1",condition="all",status="letters_returned")
  attr(z,"contrasts")<-a; x<-.mf_boot_pair_decisions(z,.05)
  a[c("level1","level2")]<-a[c("level2","level1")]; attr(z,"contrasts")<-a[2:1,]
  expect_identical(x,.mf_boot_pair_decisions(z,.05))
  expect_equal(sort(unname(x)),c(0,1))
})

test_that("letter stability uses decisions rather than literal symbols", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .mf_test_factorial(); b <- suppressWarnings(mixed_boot(m,"letter_stability",factors=c("A","B","C"),ddf="asymptotic",B=2))
  expect_true(all(b$t[is.finite(b$t)] %in% c(0,1))); expect_true(any(is.finite(b$t)))
  expect_equal(nrow(b$stability),length(b$t0)); expect_true(all(is.na(b$stability$rejection.frequency)))
  expect_equal(mixed_table(b,"bootstrap")$original.rejected,b$stability$original.rejected)
})

test_that("bootstrap interval comparisons align by key and reject estimand mismatch", {
  d <- data.frame(label=c("a","b"),stratum="s",estimate=c(1,2),lower=c(0,1),upper=c(2,3),method="analytic")
  b <- list(t0=c(b=2,a=1),confint=matrix(c(1.1,0.1,3.1,2.1),2),valid=c(b=30,a=29),failed=c(b=0,a=1))
  z <- .mf_forest_add_boot(d,c("a","b"),b,"bootstrap")
  expect_equal(z$lower[3:4],c(.1,1.1)); expect_equal(z$valid.replicates[3:4],c(29,30))
  expect_error(.mf_forest_add_boot(d,c("b","a"),b,"bootstrap"),"estimands differ")
})

test_that("interval table and forest data use the same EMM estimands", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  m <- .mf_test_factorial()
  z <- suppressWarnings(mixed_table(m,"intervals",interval_component="emmeans",factors=c("A","B"),ddf="asymptotic",ci=c("analytic","bootstrap"),B=2))
  expect_equal(unique(z$method),c("pointwise","bootstrap-pointwise")); expect_true(any(attr(z,"bootstrap")$valid>0))
  expect_equal(z$estimate[z$method=="pointwise"],z$estimate[z$method=="bootstrap-pointwise"])
  expect_true(all(is.na(z$lower[z$method=="bootstrap-pointwise"])))
})

test_that("parallel controls reject invalid settings without fallback", {
  expect_identical(.mf_boot_parallel(list()),list(mode="no",n=1L))
  expect_identical(.mf_boot_parallel(list(parallel="snow",ncpus=2)),list(mode="snow",n=2L))
  expect_error(.mf_boot_parallel(list(parallel="multicore",ncpus=2)),"Use serial")
  expect_error(.mf_boot_parallel(list(parallel="snow",ncpus=1)),"ncpus>=2")
})
