test_that("transformed and t intervals respect the parameter space", {
  skip_if_not_installed("lme4")
  set.seed(22)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(6, 0, 1.5)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  for (iv in c("percentile", "transformed", "t")) {
    b <- suppressWarnings(mixed_boot(m, "variance", B = 49, seed = 2,
                                     interval = iv))
    expect_true(all(b$confint[, 1] >= 0))
    expect_identical(b$ci_info$kind, c("log", "log"))
    expect_identical(unique(b$ci_info$method_used), iv)
    expect_true(all(is.finite(b$ci_info$mcse_lower)))
    expect_true(b$few_blocks)
    expect_identical(b$min_levels, 6L)
  }
  b <- suppressWarnings(mixed_boot(m, "icc", B = 49, seed = 2,
                                   interval = "transformed",
                                   shared_groups = "block"))
  expect_true(all(b$confint >= 0 & b$confint <= 1))
  expect_identical(b$ci_info$kind, "logit")
})

test_that("few-blocks flag travels to glance, tidy and print", {
  skip_if_not_installed("lme4")
  set.seed(23)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(6, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  msgs <- character()
  withCallingHandlers(mixed_boot(m, "variance", B = 25, seed = 1),
    warning = function(w) { msgs <<- c(msgs, conditionMessage(w))
                            invokeRestart("muffleWarning") })
  expect_true(any(grepl("Few blocks", msgs)))
  b <- suppressWarnings(mixed_boot(m, "variance", B = 25, seed = 1))
  expect_true(glance(b)$few.blocks)
  expect_true(all(tidy(b)$few.blocks))
  expect_output(print(b), "Few blocks")
})

test_that("wild cluster bootstrap uses Webb weights below 10 clusters", {
  skip_if_not_installed("lme4")
  set.seed(24)
  d <- expand.grid(block = factor(1:8), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(8, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  msgs <- character()
  withCallingHandlers(mixed_boot(m, "fixed", B = 25, seed = 1,
                                 method = "wild", cluster = "block"),
    warning = function(w) { msgs <<- c(msgs, conditionMessage(w))
                            invokeRestart("muffleWarning") })
  expect_true(any(grepl("Webb", msgs)))
  b <- suppressWarnings(mixed_boot(m, "fixed", B = 49, seed = 1,
                                   method = "wild", cluster = "block"))
  expect_identical(b$wild$weights, "Webb")
  expect_identical(b$wild$clusters, 8L)
  expect_true(all(is.finite(b$confint)))
  expect_identical(glance(b)$wild.weights, "Webb")
  expect_error(mixed_boot(m, "variance", B = 9, method = "wild",
                          cluster = "block"), "fixed effects only")
  expect_error(mixed_boot(m, "fixed", B = 9, method = "wild"),
               "explicit cluster")
})

test_that("boundary estimate falls back to percentile, declared", {
  ci <- mixedFlowR:::.mf_boot_ci_one(c(rep(0, 30), runif(70, 0, 1)),
                                     t0 = 0, level = 0.95,
                                     interval = "transformed",
                                     kind = "log", df = 5)
  expect_true(ci$fallback)
  expect_match(ci$method_used, "boundary fallback")
  expect_true(all(is.finite(ci$ci)))
})

test_that("failures and singular replicates stay counted", {
  skip_if_not_installed("lme4")
  set.seed(25)
  d <- expand.grid(block = factor(1:10), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  b <- suppressWarnings(mixed_boot(m, "variance", B = 49, seed = 5,
                                   interval = "transformed"))
  expect_identical(nrow(b$ledger), 49L)
  expect_true(all(b$valid + b$failed == 49L))
  expect_true("singular" %in% names(b$ledger))
})
