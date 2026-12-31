test_that("nonlinear nlme residuals align to verified analysis rows", {
  skip_if_not_installed("nlme")
  g <- mixed_data("growth")
  m <- mixed_growth(g, "biomass", "time", "plant", "logistic")
  expect_true(m$audit$sample$verified)
  d <- mixed_diagnose(m)
  expect_identical(d$residual_status, "aligned")
  expect_equal(nrow(d$residuals), nrow(g))
  expect_equal(d$residuals$fitted + d$residuals$residual,
               g$biomass[match(d$residuals$observation_id, rownames(g))],
               tolerance = 1e-8)
  expect_s3_class(mixed_plot(m, type = "residuals"), "ggplot")
})

test_that("print and summary methods replace raw list display", {
  skip_if_not_installed("lme4")
  set.seed(11)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(6, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  out <- capture.output(print(m))
  expect_true(any(grepl("mixedflow_fit", out, fixed = TRUE)))
  expect_false(any(grepl("^\\$model", out)))
  s <- summary(m)
  expect_s3_class(s, "mixedflow_summary")
  expect_true(any(grepl("mixedflow_fit",
                        capture.output(print(s)), fixed = TRUE)))
  a <- mixed_design_audit(mixed_data("splitplot"), "yield",
                          block = "block", whole = "variety",
                          sub = "nitrogen")
  expect_true(any(grepl("mixedflow_audit",
                        capture.output(print(a)), fixed = TRUE)))
  expect_s3_class(summary(a), "mixedflow_summary")
  expect_true(any(grepl("mixedflow_covariance",
                        capture.output(print(mixed_covariance(
                          "ar1", time = "time", group = "subject"))),
                        fixed = TRUE)))
  expect_true(any(grepl("mixedflow_tour",
                        capture.output(print(mixed_tour("splitplot"))),
                        fixed = TRUE)))
  dg <- mixed_diagnose(m)
  expect_true(any(grepl("mixedflow_diagnostics",
                        capture.output(print(dg)), fixed = TRUE)))
  b <- suppressWarnings(mixed_boot(m, B = 4, seed = 3))
  expect_true(any(grepl("mixedflow_boot",
                        capture.output(print(b)), fixed = TRUE)))
  expect_s3_class(summary(b), "mixedflow_summary")
})

test_that("glmmTMB compatibility check does not warn when versions match", {
  skip_if_not_installed("glmmTMB")
  expect_no_warning(mixedFlowR:::.mf_check_tmb())
})
