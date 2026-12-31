test_that("joint MET audit: connectivity, no exclusion, LOEO, h2 named", {
  skip_if_not_installed("glmmTMB")
  d <- mixed_data("met")
  f <- mixed_gxe(d, "yield", "genotype", "environment", "diagonal",
                 engine = "glmmTMB", residual = "heterogeneous", rep = "rep")
  a <- f$met_audit
  expect_true(a$connected); expect_true(a$complete); expect_true(a$few_environments)
  expect_true(all(a$environment_table$retained))
  expect_match(a$exclusion_rule, "none")
  expect_true(all(is.finite(a$environment_table$loeo_spearman)))
  expect_true(all(is.finite(a$heritability$estimate)))
  expect_match(a$heritability$definition[1], "entry-mean")
  expect_true(is.finite(a$heterogeneity$within_var_max_min_ratio))
  st <- tidy(f, component = "met")
  expect_true(all(c("finlay_wilkinson_slope", "wricke_ecovalence",
                    "waas_cell_means", "waasb") %in% names(st)))
  expect_true("met.environments" %in% names(glance(f)))
  expect_true(inherits(mixed_table(f, "met", language = "en"),
                       "mixedflow_table"))
})

test_that("unstructured and compound engines; FA/heterogeneous guards clear", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("lme4")
  d <- mixed_data("met")
  expect_equal(mixed_gxe(d, "yield", "genotype", "environment",
                         "unstructured", engine = "glmmTMB")$engine,
               "glmmTMB")
  gap <- d[!(d$genotype %in% c("G01", "G02") & d$environment == "E4"), ]
  f <- suppressWarnings(mixed_gxe(gap, "yield", "genotype", "environment",
                                  "compound", engine = "lme4"))
  expect_false(f$met_audit$complete)
  expect_equal(f$met_audit$cells_missing, 2L)
  expect_true(all(f$met_audit$environment_table$retained))
  expect_true(all(is.na(f$met_audit$heritability$estimate)))
  expect_error(mixed_gxe(d, "yield", "genotype", "environment", "fa",
                         engine = "glmmTMB"), "sommer")
  expect_error(mixed_gxe(d, "yield", "genotype", "environment", "compound",
                         engine = "lme4", residual = "heterogeneous"),
               "glmmTMB")
  expect_error(mixed_met(yield ~ environment, ~genotype, d,
                         response = "yield"), "together")
})

test_that("disconnected MET is named, environments still retained", {
  skip_if_not_installed("lme4")
  set.seed(7)
  d <- expand.grid(genotype = factor(sprintf("G%02d", 1:6)),
                   environment = factor(paste0("E", 1:4)), rep = 1:2)
  d$yield <- 20 + rnorm(nrow(d), 0, 1)
  d <- d[(d$genotype %in% c("G01","G02","G03") & d$environment %in% c("E1","E2")) |
         (d$genotype %in% c("G04","G05","G06") & d$environment %in% c("E3","E4")), ]
  f <- suppressWarnings(mixed_gxe(d, "yield", "genotype", "environment",
                                  "compound", engine = "lme4"))
  expect_false(f$met_audit$connected)
  expect_equal(f$met_audit$connected_components, 2L)
  expect_true(all(f$met_audit$environment_table$retained))
})
