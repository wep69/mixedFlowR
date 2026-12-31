# mixedFlowR

`mixedFlowR` is a design-aware R workflow for mixed models in agronomy and
related experimental sciences. It links classical experimental-error strata
to modern hierarchical, distributional, robust, Bayesian, nonlinear,
spatial, longitudinal and multi-environment analyses while retaining the
scientific design and the backend model object. Estimation is delegated to
established engines (`lme4`, `nlme`, `glmmTMB`, and optional `brms`,
`sommer`, `SpATS`, `gamlss`, `robustlmm`); absent optional engines fail
explicitly, never silently simplify the model.

## Status

Version **0.2.0**: 82 exported
functions, 30 vignettes, every exported function with three discrepant
self-contained examples in the manual (audited scenario by scenario in
clean sessions; absent optional engines declared) and verified references.
Missing or inadequate experimental replication cannot be repaired by
degrees-of-freedom adjustments.

## Installation

```r
remotes::install_github("wep69/mixedFlowR", build_vignettes = TRUE)
```

## Six executed examples

Each example is self-contained and was executed with R 4.6.2
(`tools/readme-examples.R`); tables show the executed numbers and figures
are embedded below with alt-text sidecars in `man/figures/`.

### Example 1 — Complete split-plot sequence (basic)

```r
library(mixedFlowR)
d <- mixed_data("splitplot")
audit <- mixed_design_audit(d, response = "yield", block = "block",
                            whole = "variety", sub = "nitrogen")
legacy <- fit_legacy_splitplot(d, response = "yield", block = "block",
                               whole = "variety", sub = "nitrogen")
fit1 <- mixed_fit(yield ~ variety * nitrogen + (1 | block) +
                    (1 | block:variety), d)
mixed_table(fit1, component = "fixed")
mixed_plot(fit1, type = "residuals")
```

| Term | Estimate | SE |
|---|---:|---:|
| (Intercept) | 50.62 | 1.52 |
| varietyV2 | 5.19 | 1.49 |
| varietyV3 | -2.18 | 1.49 |
| nitrogen (per kg/ha) | 0.098 | 0.009 |
| varietyV2:nitrogen | -0.003 | 0.013 |
| varietyV3:nitrogen | -0.009 | 0.013 |

Interpretation: at zero nitrogen V2 out-yields V1 by about 5.2 units and V3
trails by 2.2; yield rises about 0.098 units per kg/ha of nitrogen with no
material variety-by-nitrogen slope difference (interactions are small
against their SEs). The whole-plot error stratum (`block:variety`) is kept
explicit, matching the legacy split-plot analysis.

![Residuals, Example 1](man/figures/README-ex1.png)

### Example 2 — Random slopes and BLUP caterpillar

```r
library(mixedFlowR)
d2 <- mixed_data("longitudinal")
fit2 <- mixed_fit(height ~ treatment * time + (1 + time | subject), d2)
mixed_blup(fit2)
mixed_plot(fit2, type = "caterpillar")
```

30 subjects receive conditional predictions (empirical BLUPs under the
Gaussian model). Interpretation: caterpillar intervals are plug-in and
overlapping intervals do not rank neighbouring subjects; the shrinkage
toward the population trajectory is the point, not a league table. A
boundary (singular) covariance component, when present, is named by the
fit warnings and `glance(fit2)`, not hidden.

![Caterpillar, Example 2](man/figures/README-ex2.png)

### Example 3 — Binomial GLMM: typical vs population means

```r
library(mixedFlowR)
d3 <- mixed_data("binomial")
fit3 <- mixed_binomial(d3, "diseased", "healthy", "treatment", "block")
mixed_emmeans(fit3, ~ treatment)
mixed_table(fit3, component = "fixed")
mixed_plot(fit3, type = "residuals")
```

| Term (logit) | Estimate | SE |
|---|---:|---:|
| (Intercept, bio) | -1.03 | 0.11 |
| treatmentchemical | -0.61 | 0.18 |
| treatmentcontrol | 0.71 | 0.15 |

Interpretation: on the logit scale chemical lowers disease odds relative to
bio and control raises them; coefficients are unit-specific (conditional on
block). Marginal means from `mixed_emmeans()` are labelled typical
(median-block) versus population-averaged — they coincide only under
identity link or zero random variance, and the table notes say which
estimand is shown.

![Residuals, Example 3](man/figures/README-ex3.png)

### Example 4 — Residual covariance: AR(1) vs independent

```r
library(mixedFlowR)
d4 <- mixed_data("longitudinal")
fit4a <- mixed_fit(height ~ treatment * time + (1 | subject), d4,
                   engine = "glmmTMB")
fit4b <- mixed_ar1(d4, "height", "treatment * time", "time", "subject",
                   engine = "glmmTMB")
mixed_compare(fit4a, fit4b)
mixed_covariance_plot(fit4b)
```

| Model | AIC |
|---|---:|
| Independent residuals | 761.9 |
| AR(1) residuals | 716.2 |

Interpretation: the AR(1) residual structure improves AIC by about 46
points on the same engine and data — serial dependence within subjects is
real and ignoring it would overstate effective replication. Cross-engine
likelihood comparisons are refused, because likelihood constants may
differ.

![AR(1) correlation, Example 4](man/figures/README-ex4.png)

### Example 5 — Bootstrap with few blocks (flagged, not plain 95%)

```r
library(mixedFlowR)
set.seed(20261231)
d5 <- expand.grid(block = factor(1:4), trt = factor(c("A", "B", "C")))
be <- rnorm(4, 0, 1.2)
d5$y <- 10 + c(0, 1.5, 3)[d5$trt] + be[d5$block] + rnorm(nrow(d5), 0, 0.8)
fit5 <- mixed_fit(y ~ trt + (1 | block), d5)
boot5 <- mixed_boot(fit5, statistic = "variance", B = 199,
                    interval = "t", seed = 20261231)
mixed_plot(boot5, type = "bootstrap")
```

Interpretation: with 4 blocks the `few_blocks` flag is TRUE and travels
with the object into print, tidy/glance and tables. Known-truth calibration
(balanced RCBD) shows nominal 95% percentile coverage for block variance of
0.79/0.88/0.91 at 4/8/20 blocks — no universal calibration — so the
interval is reported with its flag and method (`t`-inflated on the
transformed scale), never as a plain "95%". Failures and singular refits
are counted in the ledger, not discarded.

![Bootstrap, Example 5](man/figures/README-ex5.png)

### Example 6 — Joint MET / GxE with heterogeneous residual (advanced)

```r
library(mixedFlowR)
d6 <- mixed_data("met")
gxe6 <- mixed_gxe(d6, response = "yield", genotype = "genotype",
                  environment = "environment", rep = "rep",
                  engine = "glmmTMB", model = "diagonal",
                  residual = "heterogeneous")
mixed_table(gxe6, component = "met")
mixed_plot(gxe6, type = "residuals")
```

The joint audit (`gxe6$met_audit`) reports genotype-environment
connectivity, missing cells as design gaps (not zeros) and stability
summaries (Finlay-Wilkinson, Wricke ecovalence, WAAS) for the 10-row
stability table, with **every environment retained** — no CV/replication
exclusion rule — and a `few_environments` flag below 8 environments.
Heritability definitions are named and not interchangeable
(Cullis/Piepho-Mohring/variance ratio).

![Residuals, Example 6](man/figures/README-ex6.png)

## Documentation

- 30 vignettes (`vignettes/v00`-`v29`), from design audit to audited
  release guide.
- Cheatsheet covering 82/82 exports: `inst/cheatsheets/`.
- `mixed_blocks()` inspects the implementation blocks;
  `mixed_capabilities()` inspects installed optional engines.
- Heavy engines are optional and fail explicitly when unavailable.

## Limitations

Bootstrap intervals for variance/ICC with few blocks undercover and are
flagged; Bayesian (`brms`/Stan), `sommer`, `SpATS`, `robustlmm` and
`clubSandwich` routes require those optional packages. `mixed_joint_*`
functions, a pkgdown site and CRAN submission are separate future gates.
