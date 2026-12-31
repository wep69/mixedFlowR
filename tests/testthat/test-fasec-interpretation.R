test_that("Fase C: BLUP naming, PEV, reliability and accuracy (Gaussian)", {
  skip_if_not_installed("lme4")
  set.seed(11)
  d <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
  d$y <- 10 + c(0, 2, 4)[d$trt] + rnorm(8, 0, 1.5)[d$block] +
    rnorm(nrow(d), 0, 1)
  f <- mixed_fit(y ~ trt + (1 | block), d)
  z <- mixed_blup(f, format = "table")
  expect_true(all(c("pev", "term.variance", "reliability", "accuracy",
                    "singular.pattern") %in% names(z)))
  expect_true(all(grepl("empirical BLUP", z$prediction)))
  expect_equal(z$pev, z$conditional.sd^2)
  ok <- is.finite(z$reliability)
  expect_true(any(ok))
  expect_equal(z$reliability[ok], 1 - z$pev[ok] / z$term.variance[ok])
  expect_equal(z$accuracy[ok], sqrt(pmax(0, z$reliability[ok])))
  expect_match(attr(z, "interpretation"), "generalized-h2")
})

test_that("Fase C: GLMM predictions are conditional modes, not strict BLUPs", {
  skip_if_not_installed("glmmTMB")
  set.seed(13)
  d <- expand.grid(plot = factor(1:20), trt = factor(c("a", "b")))
  d$count <- rpois(nrow(d), exp(1 + 0.5 * (d$trt == "b") +
                                rnorm(20, 0, 0.4)[d$plot]))
  f <- mixed_glmm(count ~ trt + (1 | plot), d, family = poisson(),
                  engine = "glmmTMB")
  z <- mixed_blup(f, format = "table")
  expect_true(all(grepl("conditional mode.*not a strict BLUP", z$prediction)))
  expect_true(all(grepl("latent", z$scale)))
})

test_that("Fase C: adjusted VPC/ICC estimands are named", {
  skip_if_not_installed("lme4")
  set.seed(32)
  d <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
  d$y <- 10 + c(0, 2, 4)[d$trt] + rnorm(8, 0, 1.5)[d$block] +
    rnorm(nrow(d), 0, 1)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  z <- mixed_table(m, "random", proportions = TRUE,
                   shared_groups = "block", language = "en")
  icc <- z[z$parameter == "ICC", ]
  expect_equal(nrow(icc), 1L)
  expect_match(icc$estimand, "adjusted pair ICC")
  expect_match(icc$estimand, "not the null-model ICC")
  expect_true(all(grepl("adjusted variance partition",
                        z$estimand[z$parameter == "VPC"])))
  notes <- paste(attr(z, "interpretation"), collapse = " ")
  expect_match(notes, "not interchangeable")
  expect_match(notes, "Cullis")
})

test_that("Fase C: singularity pattern is named in diagnostics and table", {
  skip_if_not_installed("lme4")
  set.seed(7)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(nrow(d), 0, 0.01)
  m <- suppressWarnings(mixed_fit(y ~ trt + (1 | block), d))
  dg <- mixed_diagnose(m)
  expect_true("singular_pattern" %in% names(dg))
  expect_true(is.na(dg$singular_pattern) || nzchar(dg$singular_pattern))
  tb <- mixed_table(dg, "diagnostics", language = "en")
  expect_true("singular.pattern" %in% names(tb))
})

test_that("Fase C: typical versus population mean note travels with EMM table", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans")
  set.seed(23)
  d <- expand.grid(block = factor(1:20), trt = factor(c("a", "b")))
  d$dead <- rbinom(nrow(d), 20, plogis(-1 + (d$trt == "b") +
                                       rnorm(20, 0, 0.7)[d$block]))
  d$alive <- 20 - d$dead
  m <- mixed_glmm(cbind(dead, alive) ~ trt + (1 | block), d, binomial())
  z <- mixed_table(m, "emmeans", specs = ~trt, type = "response",
                   language = "en")
  notes <- paste(attr(z, "interpretation"), collapse = " ")
  expect_match(notes, "typical \\(median-unit\\) mean, not the population mean")
  zp <- mixed_table(m, "emmeans", specs = ~trt, type = "response",
                    language = "pt")
  expect_match(paste(attr(zp, "interpretation"), collapse = " "),
               "populacional")
})
