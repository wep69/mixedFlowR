#!/usr/bin/env Rscript
# Six executed README examples (basic to advanced), each self-contained.
# Run from the package root with mixedFlowR installed; writes figures to
# man/figures/ and a numbers log to tools/readme-numbers.csv.
library(mixedFlowR)
dir.create("man/figures", showWarnings = FALSE, recursive = TRUE)
nums <- list()
save_fig <- function(p, name, alt) {
  ggplot2::ggsave(file.path("man/figures", paste0(name, ".png")), p,
                  width = 7, height = 4.2, dpi = 300)
  writeLines(alt, file.path("man/figures", paste0(name, ".png.alt.txt")))
}

## Example 1: complete split-plot sequence (design audit -> legacy -> LMM)
library(mixedFlowR)
d <- mixed_data("splitplot")
audit <- mixed_design_audit(d, response = "yield", block = "block",
                            whole = "variety", sub = "nitrogen")
legacy <- fit_legacy_splitplot(d, response = "yield", block = "block",
                               whole = "variety", sub = "nitrogen")
fit1 <- mixed_fit(yield ~ variety * nitrogen + (1 | block) +
                    (1 | block:variety), d)
tab1 <- mixed_table(fit1, component = "fixed")
fig1 <- mixed_plot(fit1, type = "residuals")
save_fig(fig1, "README-ex1", "Residuals versus fitted values for the split-plot LMM; no strong funnel or curvature.")
nums$ex1 <- data.frame(example = 1, quantity = tab1$term,
                       estimate = tab1$estimate, se = tab1$std.error)

## Example 2: random slopes and BLUP caterpillar (longitudinal growth)
library(mixedFlowR)
d2 <- mixed_data("longitudinal")
fit2 <- mixed_fit(height ~ treatment * time + (1 + time | subject), d2)
blup2 <- mixed_blup(fit2)
fig2 <- mixed_plot(fit2, type = "caterpillar")
save_fig(fig2, "README-ex2", "Caterpillar plot of conditional predictions with plug-in intervals; overlapping intervals do not rank neighbouring subjects.")
nums$ex2 <- data.frame(example = 2, quantity = "n_blup_rows",
                       estimate = nrow(blup2$subject), se = NA)

## Example 3: binomial GLMM, typical vs population means
library(mixedFlowR)
d3 <- mixed_data("binomial")
fit3 <- mixed_binomial(d3, "diseased", "healthy", "treatment", "block")
emm3 <- mixed_emmeans(fit3, ~ treatment)
tab3 <- mixed_table(fit3, component = "fixed")
fig3 <- mixed_plot(fit3, type = "residuals")
save_fig(fig3, "README-ex3", "Residuals for the binomial GLMM on the link scale.")
nums$ex3 <- data.frame(example = 3, quantity = tab3$term,
                       estimate = tab3$estimate, se = tab3$std.error)

## Example 4: residual covariance comparison (AR(1) vs independent)
library(mixedFlowR)
d4 <- mixed_data("longitudinal")
fit4a <- mixed_fit(height ~ treatment * time + (1 | subject), d4, engine = "glmmTMB")
fit4b <- mixed_ar1(d4, "height", "treatment * time", "time", "subject", engine = "glmmTMB")
cmp4 <- mixed_compare(fit4a, fit4b)
fig4 <- mixed_covariance_plot(fit4b)
save_fig(fig4, "README-ex4", "Estimated AR(1) residual correlation decaying with time lag.")
nums$ex4 <- data.frame(example = 4, quantity = c("AIC_independent", "AIC_AR1"),
                       estimate = c(glance(fit4a)$AIC, glance(fit4b)$AIC),
                       se = NA)

## Example 5: bootstrap with few blocks (flagged, not plain 95%)
library(mixedFlowR)
set.seed(20261231)
d5 <- expand.grid(block = factor(1:4), trt = factor(c("A", "B", "C")))
be <- rnorm(4, 0, 1.2)
d5$y <- 10 + c(0, 1.5, 3)[d5$trt] + be[d5$block] + rnorm(nrow(d5), 0, 0.8)
fit5 <- mixed_fit(y ~ trt + (1 | block), d5)
boot5 <- mixed_boot(fit5, statistic = "variance", B = 199, interval = "t", seed = 20261231)
fig5 <- mixed_plot(boot5, type = "bootstrap")
save_fig(fig5, "README-ex5", "Bootstrap distribution of the block variance with few-blocks undercoverage flag.")
nums$ex5 <- data.frame(example = 5, quantity = "few_blocks",
                       estimate = as.numeric(isTRUE(boot5$few_blocks)), se = NA)

## Example 6: joint MET / GxE with heterogeneous residual (glmmTMB)
library(mixedFlowR)
d6 <- mixed_data("met")
gxe6 <- mixed_gxe(d6, response = "yield", genotype = "genotype",
                  environment = "environment", rep = "rep",
                  engine = "glmmTMB", model = "diagonal",
                  residual = "heterogeneous")
tab6 <- mixed_table(gxe6, component = "met")
fig6 <- mixed_plot(gxe6, type = "residuals")
save_fig(fig6, "README-ex6", "Residuals of the joint MET model with environment-specific residual dispersion.")
nums$ex6 <- data.frame(example = 6, quantity = "n_met_rows",
                       estimate = nrow(tab6), se = NA)

out <- do.call(rbind, nums)
write.csv(out, "tools/readme-numbers.csv", row.names = FALSE)
print(out)
cat("README examples done\n")
