test_that("glmmTMB parts are declared and travel into tidy/glance", {
  skip_if_not_installed("glmmTMB")
  set.seed(73)
  d <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b")))
  mu <- exp(1.3 + 0.5 * (d$trt == "b") + rnorm(24, 0, 0.3)[d$plot])
  d$count <- ifelse(runif(nrow(d)) < 0.3, 0L,
                    rnbinom(nrow(d), mu = mu, size = 2))
  f <- mixed_zero_inflated(count ~ trt + (1 | plot), d,
                           ziformula = ~trt, dispformula = ~trt)
  expect_true(f$parts$zero_inflation)
  expect_true(f$parts$dispersion_modelled)
  expect_identical(f$parts$family, "nbinom2")
  expect_identical(f$parts$latent_variance_support, "full")
  expect_match(f$parts$note, "structural-zero")
  td <- tidy(f)
  expect_true(all(c("cond", "zi", "disp") %in% td$part))
  g <- glance(f)
  expect_true(g$zero.inflation)
  expect_true(g$dispersion.modelled)
  expect_identical(g$latent.variance.support, "full")
})

test_that("partial-support families declare no invented latent variance", {
  skip_if_not_installed("glmmTMB")
  set.seed(70)
  d <- expand.grid(block = factor(1:14), trt = factor(c("a", "b")))
  mu <- plogis(-0.8 + 0.9 * (d$trt == "b") + rnorm(14, 0, 0.4)[d$block])
  d$severity <- rbeta(nrow(d), mu * 12, (1 - mu) * 12)
  f <- mixed_beta(severity ~ trt + (1 | block), d)
  expect_identical(f$parts$latent_variance_support, "partial")
  expect_match(f$parts$note, "Partial support")
  expect_false(f$parts$zero_inflation)
})

test_that("incompatible GLMM requests fail with clear errors", {
  d <- mixed_data("counts")
  expect_error(mixed_count(count ~ treatment + (1 | plot), d, "nbinom2",
                           engine = "lme4"),
               "requires engine")
  skip_if_not_installed("glmmTMB")
  expect_error(mixed_glmm(count ~ treatment + (1 | plot), d,
                          glmmTMB::nbinom2(), engine = "lme4"),
               "implemented by glmmTMB")
  expect_error(mixed_zero_inflated(count ~ treatment + (1 | plot), d,
                                   ziformula = ~0),
               "no zero-inflation part")
  b <- mixed_data("beta")
  expect_error(mixed_beta(severity ~ treatment + (1 | block), b, "loglog"),
               "Beta link must be")
})

test_that("hurdle model declares zi and dispersion parts", {
  skip_if_not_installed("glmmTMB")
  set.seed(75)
  d <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b")))
  mu <- exp(1.2 + 0.4 * (d$trt == "b") + rnorm(24, 0, 0.3)[d$plot])
  pos <- rnbinom(nrow(d), mu = mu, size = 2)
  d$count <- ifelse(runif(nrow(d)) < 0.35, 0L, pmax(pos, 1L))
  f <- mixed_zero_inflated(count ~ trt + (1 | plot), d,
                           family = glmmTMB::truncated_nbinom2(),
                           ziformula = ~trt, dispformula = ~trt)
  expect_true(f$parts$zero_inflation)
  expect_identical(f$parts$latent_variance_support, "partial")
})

test_that("ROPE decomposition recovers planted truth and sums to one", {
  set.seed(76)
  draws <- data.frame(b_trt = rnorm(4000, mean = 0.02, sd = 0.1),
                      b_dose = rnorm(4000, mean = 1.5, sd = 0.3))
  z <- mixed_posterior(draws, rope = c(-0.1, 0.1), threshold = 1)
  expect_equal(z$prob.below + z$prob.in.rope + z$prob.above,
               c(1, 1), tolerance = 1e-12)
  # Planted: b_trt mostly inside ROPE, b_dose mostly above threshold.
  expect_gt(z$prob.in.rope[z$variable == "b_trt"], 0.6)
  expect_gt(z$prob.gt.threshold[z$variable == "b_dose"], 0.9)
  expect_identical(unique(z$interval), "credible (equal-tailed)")
  expect_false(any(z$diagnostics.available))
  expect_match(attr(z, "source"), "user-supplied draws")
  expect_error(mixed_posterior(draws, rope = c(0.1, -0.1)), "rope must be")
  expect_error(mixed_posterior(draws, threshold = c(1, 2)),
               "threshold must be")
  expect_error(mixed_posterior(lm(mpg ~ wt, data = mtcars)), "brmsfit")
})

test_that("Bayesian validation precedes the optional-engine check", {
  expect_error(mixed_bayes(y ~ 1, data.frame(y = 1:3), backend = "mock"),
               "Mock backend")
  expect_error(mixed_bayes(y ~ 1, data.frame(y = 1:3), chains = 0),
               "chains must be a positive integer")
  expect_error(mixed_bayes(y ~ 1, data.frame(y = 1:3), prior = "flat"),
               "prior must be NULL")
})
