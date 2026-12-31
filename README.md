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

## Eight executed examples

Each example is self-contained and was executed with R 4.6.2
(`tools/readme-examples.R`, Examples 7-8 in `tools/readme-ex7-ex8.R`); tables show the executed numbers and figures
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

### Example 7 — MET with fixed cultivars and locations: interaction, variances and two-way letters

Five cultivars in three locations, both **fixed** (these cultivars, these
locations — no inference to a population of environments), 4 randomised
blocks per location. Simulated with planted cell means showing crossover
(C1 best at L1, C2 best at L2, C3 high everywhere, C4 low), planted block
sd 1.5 and planted residual sd 2.0/2.5/3.0 at L1/L2/L3.

```r
library(mixedFlowR); library(ScottKnottX); library(ggplot2)
set.seed(20261231)
cult <- paste0("C", 1:5); loc <- paste0("L", 1:3)
mu <- matrix(c(62,54,50, 54,63,52, 60,61,59, 48,47,46, 55,56,53),
             nrow = 5, byrow = TRUE, dimnames = list(cult, loc)) # planted
d <- expand.grid(block = factor(1:4), cultivar = factor(cult, levels = cult),
                 location = factor(loc, levels = loc))
be <- rnorm(12, 0, 1.5); names(be) <- paste(rep(loc, each = 4), 1:4)
sd_e <- c(L1 = 2.0, L2 = 2.5, L3 = 3.0)          # planted residual sd
d$yield <- mu[cbind(d$cultivar, d$location)] + be[paste(d$location, d$block)] +
  rnorm(nrow(d), 0, sd_e[d$location])
fit7 <- mixed_fit(yield ~ cultivar * location + (1 | location:block), d,
                  engine = "glmmTMB", dispformula = ~ location)
emm7 <- mixed_emmeans(fit7, ~ cultivar * location)
emmeans::joint_tests(emm7)                       # interaction first
# Scott-Knott letters on the EMMs with their full covariance:
# lowercase = cultivars within location; UPPERCASE = locations within cultivar
edf <- as.data.frame(emm7); th <- edf$emmean; V <- vcov(emm7)
edf$lower <- edf$upper <- NA_character_
for (l in loc) { idx <- which(edf$location == l)
  edf$lower[idx] <- SK_estimands(th[idx], V[idx, idx], labels = cult,
                                 seed = 20261231)$letters }
for (cc in cult) { idx <- which(edf$cultivar == cc)
  edf$upper[idx] <- toupper(SK_estimands(th[idx], V[idx, idx], labels = loc,
                                         seed = 20261231)$letters) }
edf$letters <- paste0(edf$lower, edf$upper)
ggplot(edf, aes(cultivar, emmean, fill = location)) +
  geom_col(position = position_dodge(0.8), width = 0.7, colour = "grey30") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL),
                position = position_dodge(0.8), width = 0.18) +
  geom_text(aes(y = asymp.UCL + 1.2, label = letters),
            position = position_dodge(0.8), size = 4, fontface = "bold") +
  labs(x = "Cultivar", y = "Yield (t/ha), estimated marginal mean",
       fill = "Location (fixed)",
       title = "MET: 5 cultivars x 3 locations (both fixed), interaction",
       subtitle = "Lowercase: cultivars within location. UPPERCASE: locations within cultivar (Scott-Knott, 5%).")
```

Interaction first: cultivar × location χ²(8) = 117.5, p < 0.0001 (joint
Wald test on cell means), so main-effect rankings would mislead — read the
cells. Estimated marginal means (t/ha) with Scott–Knott letters at 5%
(lowercase compares cultivars within a location, UPPERCASE compares
locations within a cultivar; same letter = same group):

| Cultivar | L1 | L2 | L3 |
|---|---:|---:|---:|
| C1 | 60.8 aA | 53.9 cB | 48.5 cC |
| C2 | 54.3 bB | 63.8 aA | 51.4 bB |
| C3 | 59.8 aA | 62.3 aA | 61.8 aA |
| C4 | 48.2 cA | 47.4 dA | 46.7 cA |
| C5 | 55.2 bA | 56.9 bA | 54.5 bA |

Variance evaluation (blocks random within location; residual heterogeneous
by location, `dispformula = ~ location`):

| Component | Variance | sd | Planted sd | Block ICC vs residual |
|---|---:|---:|---:|---:|
| Block within location | 3.45 | 1.86 | 1.5 | — |
| Residual L1 | 2.98 | 1.73 | 2.0 | 0.54 |
| Residual L2 | 2.91 | 1.71 | 2.5 | 0.54 |
| Residual L3 | 11.77 | 3.43 | 3.0 | 0.23 |

Interpretation: the letters recover the planted crossover — C1 is in the
top group only at L1 (aA, dropping to cC at L3), C2 only at L2 (aA), while
C3 is `aA` everywhere: the broadly adapted cultivar. C4 is last everywhere
and C5 is uniformly intermediate (`bA`); for both, locations do not
separate (all A), whereas C1 separates at all three locations (A/B/C).
Because locations are fixed, these statements are about L1–L3 themselves,
not about a population of environments (for that, see Example 6). The
residual variance at L3 is about four times that at L1/L2 — forcing a
common residual would distort the L3 standard errors (SE 1.95 vs 1.26) and
the letters; block variance is of the same order as the L1/L2 residual
(ICC ≈ 0.54), so blocking paid off there and much less at L3 (0.23).
Letters summarise the partition; the intervals in the figure govern.

![MET bars with two-way Scott-Knott letters, Example 7](man/figures/README-ex7.png)

### Example 8 — Complete random-effects interpretation sequence, basic to advanced

Twelve genotypes in 4 blocks, genotype and block random. Simulated with
planted genotype effects from −4.4 to 4.4 (variance 7.63), planted block
effects −1.5/−0.5/0.5/1.5 (variance 1.25) and residual sd 2 (variance 4);
one declared realisation (`set.seed(9)`).

```r
library(mixedFlowR)
set.seed(9)
g <- factor(paste0("G", sprintf("%02d", 1:12)))
ge <- seq(-4.4, 4.4, length.out = 12); be8 <- c(-1.5, -0.5, 0.5, 1.5)
d8 <- expand.grid(block = factor(1:4), genotype = g)
d8$y <- 50 + ge[d8$genotype] + be8[d8$block] + rnorm(nrow(d8), 0, 2)
fit8 <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d8)
tidy(fit8, component = "random")                 # step 1: components
mixed_blup(fit8, format = "table")               # step 2: BLUP/PEV/reliability
mixed_plot(fit8, type = "caterpillar", group = "genotype")
mixed_plot(fit8, type = "shrinkage", group = "genotype")
glance(fit8)                                     # step 3: singularity pattern
mixed_boot(fit8, statistic = "variance", B = 199,
           interval = "t", seed = 20261231)      # step 4: bootstrap + flag
# step 5 (advanced): random slopes and their correlation
set.seed(20261231)
subj <- factor(paste0("S", sprintf("%02d", 1:30)))
d8b <- expand.grid(time = 0:4, subject = subj)
u0 <- rnorm(30, 0, 2); u1 <- 0.6 * u0 / 2 + rnorm(30, 0, 0.4)
d8b$height <- 20 + 1.2 * d8b$time + u0[d8b$subject] +
  u1[d8b$subject] * d8b$time + rnorm(nrow(d8b), 0, 0.8)
fit8b <- mixed_fit(height ~ time + (1 + time | subject), d8b)
tidy(fit8b, component = "random")
```

**Step 1 — components, ICC, h² (basic).** Name every quantity; an ICC
without its conditioning set and scale is not interpretable.

| Quantity | Estimate | Planted |
|---|---:|---:|
| Genotype variance | 7.33 | 7.63 |
| Block variance | 1.03 | 1.25 |
| Residual variance | 4.11 | 4.00 |
| ICC genotype, adjusted (conditional on block) | 0.59 | — |
| Entry-mean h² = σ²g/(σ²g + σ²e/4) | 0.88 | — |

About 59% of the variance of a single plot (given block) is genotypic;
averaging 4 blocks raises the entry-mean heritability to 0.88 — the two
numbers answer different questions and are not interchangeable with
Cullis or Piepho–Möhring definitions.

**Step 2 — BLUPs are predictions, with prediction error.** In this
Gaussian model the conditional predictions are empirical BLUPs
(conditional means). Reliability is 0.86 and accuracy 0.93 for every
genotype (balanced design); PEV = 1.05, conditional sd = 1.02. The BLUPs
track the planted effects (correlation 0.96) but are shrunk toward zero —
G12: planted 4.4, BLUP 3.63; G01: planted −4.4, BLUP −4.62 in this
realisation — and the variance of the predictions is smaller than the
genotype variance, by construction. Overlapping caterpillar intervals do
not rank neighbouring genotypes; only the extremes separate clearly.

![Caterpillar of genotype BLUPs, Example 8](man/figures/README-ex8a.png)

![Shrinkage of genotype BLUPs, Example 8](man/figures/README-ex8b.png)

The shrinkage plot makes the partial pooling explicit: fitted slope 0.877
against the no-pooling diagonal — each genotype mean is pulled about 12%
toward the overall mean, the price and the benefit of borrowing strength.

**Step 3 — singularity is a pattern to name, not a test of zero.**
`glance(fit8)` reports no zero variance or boundary correlation here. When
a component lands on the boundary, report which one and its magnitude,
keep design terms (blocks) in the model, and do not test the variance
against zero with a naive chi-square.

**Step 4 — uncertainty of the variances themselves.** Parametric bootstrap
(B = 199, t-inflated intervals, seed declared): genotype sd 2.71
[1.00; 5.01], block sd 1.02 [0.00; 2.86], residual sd 2.03 [1.33; 2.85];
0 failures, 24 singular refits retained and counted. With only 4 blocks
the `few_blocks` flag is TRUE and travels with the object: nominal 95%
intervals for variance/ICC undercover at this replication (Example 5), so
report the flag and the method, never a plain "95%".

**Step 5 — advanced: random slopes, correlation, and GLMM naming.** With
random intercepts and slopes (30 subjects, planted intercept sd 2, slope
sd 0.72, correlation 0.83), the estimated components are intercept
variance 3.07, slope variance 0.51, correlation 0.87, residual variance
0.63: subjects starting higher also grow faster, so a single ICC no longer
summarises the grouping — the ICC becomes a function of time. In a GLMM
the same machinery returns conditional **modes** on the link scale, not
strict BLUPs, and typical (median-unit) means differ from
population-averaged means (Example 3); the tables name which estimand and
which prediction you are reading.

## Documentation

- 30 vignettes (`vignettes/v00`-`v29`), from design audit to audited
  release guide.
- 20 dense English infographics covering 82/82 exports, with atlas:
  `inst/infographics/image-en/`
  (`mixedFlowR-infographics-en-0.2.0-atlas.pdf`).
- Cheatsheet covering 82/82 exports, in the infographics' theme:
  `inst/cheatsheets/`.
- `mixed_blocks()` inspects the implementation blocks;
  `mixed_capabilities()` inspects installed optional engines.
- Heavy engines are optional and fail explicitly when unavailable.

## Limitations

Bootstrap intervals for variance/ICC with few blocks undercover and are
flagged; Bayesian (`brms`/Stan), `sommer`, `SpATS`, `robustlmm` and
`clubSandwich` routes require those optional packages. `mixed_joint_*`
functions, a pkgdown site and CRAN submission are separate future gates.
