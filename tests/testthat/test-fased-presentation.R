test_that("colour safeguards refuse recycling and bad ramps", {
  skip_if_not_installed("lme4")
  set.seed(71)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b", "c")),
                   time = 0:2)
  d$y <- 10 + c(0, 2, 4)[d$trt] + 0.3 * d$time +
    rnorm(6, 0, 1)[d$block] + rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt * time + (1 | block), d)
  expect_error(mixed_plot(m, "raw", x = "time", by = "trt",
                          color = "red"), "single colour")
  expect_error(mixed_plot(m, "raw", x = "time", by = "trt",
                          color = c("red", "blue")), "never recycled")
  expect_error(mixed_plot(m, "raw", x = "time", by = "trt",
                          color = "notacolour"), "not a known palette")
  p <- mixed_plot(m, "raw", x = "time", by = "trt", color = "dark2")
  expect_s3_class(p, "ggplot")
  expect_match(attr(p, "mixedflow_plot_info")$color, "dark2")
  expect_match(attr(p, "mixedflow_plot_info")$alt, "not the sole encoding")
  expect_error(mixed_covariance_plot(m, color = "viridis"),
               "diverging palette")
  expect_error(mixed_covariance_plot(m, correlation = FALSE,
                                     color = "okabe_ito"),
               "monotonic")
  expect_error(mixed_covariance_plot(
    m, color = c("red", "blue", "green")), "near-white")
})

test_that("caterpillar and shrinkage declare uncertainty and pooling", {
  skip_if_not_installed("lme4")
  set.seed(72)
  d <- expand.grid(genotype = factor(1:12), block = factor(1:4))
  d$y <- 20 + rnorm(12, 0, 2)[d$genotype] + rnorm(4, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 1)
  m <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d)
  pc <- mixed_plot(m, "caterpillar", group = "genotype",
                   color = "darkgreen", language = "en")
  expect_s3_class(pc, "ggplot")
  expect_match(pc$labels$caption, "plug-in")
  expect_false(attr(pc, "mixedflow_plot_audit")$truncated)
  ps <- mixed_plot(m, "shrinkage", group = "genotype", color = "viridis")
  expect_s3_class(ps, "ggplot")
  expect_true(is.finite(attr(ps, "mixedflow_plot_audit")$slope))
  expect_error(mixed_plot(m, "shrinkage"), "one grouping factor")
})

test_that("tidy and glance label uncertainty and audit", {
  skip_if_not_installed("lme4")
  set.seed(73)
  d <- expand.grid(block = factor(1:8), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(8, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  tf <- tidy(m)
  expect_true(all(c("term", "estimate", "std.error", "uncertainty",
                    "component", "engine") %in% names(tf)))
  tb <- tidy(m, component = "blup")
  expect_true(all(c("pev", "reliability", "accuracy") %in% names(tb)))
  g <- glance(m)
  expect_equal(nrow(g), 1L)
  expect_true(all(c("engine", "nobs", "logLik", "AIC", "singular.pattern")
                  %in% names(g)))
  b <- suppressWarnings(mixed_boot(m, B = 9, seed = 7))
  gb <- glance(b)
  expect_equal(gb$B.requested, 9)
  expect_true(gb$failed >= 0)
})

test_that("journal style combines estimate and CI only when rendered", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("knitr")
  set.seed(74)
  d <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
  d$y <- 10 + c(0, 2, 4)[d$trt] + rnorm(8, 0, 1.5)[d$block] +
    rnorm(nrow(d), 0, 1)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  plain <- mixed_table(m, "fixed", ddf = "backend")
  journal_df <- mixed_table(m, "fixed", ddf = "backend", style = "journal")
  a <- as.data.frame(plain); b <- as.data.frame(journal_df)
  attr(a, "style") <- attr(b, "style") <- NULL
  expect_identical(a, b)
  expect_identical(attr(journal_df, "style"), "journal")
  md <- mixed_table(m, "fixed", ddf = "backend", format = "markdown",
                    style = "journal", language = "en")
  expect_match(paste(md, collapse = "\n"), "Estimate \\[CI\\]")
  tex <- mixed_table(m, "fixed", ddf = "backend", format = "latex",
                     style = "journal", language = "en")
  expect_match(paste(tex, collapse = "\n"), "booktabs|toprule")
})

test_that("exported figure writes alt-text sidecar", {
  skip_if_not_installed("lme4")
  set.seed(75)
  d <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
  d$y <- 10 + 2 * (d$trt == "b") + rnorm(6, 0, 1)[d$block] +
    rnorm(nrow(d), 0, 0.5)
  m <- mixed_fit(y ~ trt + (1 | block), d)
  f <- tempfile(fileext = ".png")
  mixed_plot(m, "caterpillar", group = "block", file = f)
  expect_true(file.exists(f) && file.info(f)$size > 0)
  expect_true(file.exists(paste0(f, ".alt.txt")))
  expect_match(paste(readLines(paste0(f, ".alt.txt")), collapse = " "),
               "Caterpillar")
})
