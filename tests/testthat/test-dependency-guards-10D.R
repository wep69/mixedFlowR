test_that("dependency probes distinguish absent and unloadable packages", {
  fail <- function(pkg) stop("synthetic namespace failure")
  absent <- mixedFlowR:::.mf_dependency_probe("mixedFlowRAbsentPackageXYZ",loader=fail)
  expect_identical(absent$status,"missing")
  expect_match(absent$detail,"synthetic namespace failure")
  broken <- mixedFlowR:::.mf_dependency_probe("stats",loader=fail)
  expect_identical(broken$status,"load_error")
  expect_true(broken$present)
})
test_that("loaded version is checked against explicit minimum", {
  old <- mixedFlowR:::.mf_dependency_probe("stats",minimum="999.0.0")
  expect_identical(old$status,"version_too_old")
  expect_true(old$installed)
  expect_false(old$usable)
  expect_identical(old$version,as.character(getNamespaceVersion("stats")))
})
test_that("dependency failures carry the feature and original diagnostic", {
  expect_error(mixedFlowR:::.mf_need("mixedFlowRAbsentPackageXYZ","example"),class="mixedflow_dependency_error")
  e <- tryCatch(mixedFlowR:::.mf_need_version("stats","999.0.0","test"),error=identity)
  expect_identical(e$status,"version_too_old")
  expect_identical(e$feature,"test")
  expect_match(conditionMessage(e),"No alternative model was fitted",fixed=TRUE)
})
test_that("required formula packages cannot be silently skipped", {
  ran <- FALSE
  expect_error(mixedFlowR:::.mf_with_attached("mixedFlowRAbsentPackageXYZ",{ran <- TRUE}),class="mixedflow_dependency_error")
  expect_false(ran)
})
test_that("mock Bayesian fits are not accepted as scientific fits", {
  skip_if_not_installed("brms")
  expect_error(mixed_bayes(y~1,data.frame(y=1:3),backend="mock"),"Mock backend")
  expect_error(mixed_posterior(structure(list(fit=NULL),class="brmsfit")),"no fitted Stan object")
})
