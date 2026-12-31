# mixedFlowR cheatsheet (0.2.0, 82/82 exports)

Design first: audit the design, name the estimand, declare the engine; absent optional engines fail explicitly. Bootstrap with few blocks is flagged, never plain 95%.

## Design and legacy

| Function | Purpose |
|---|---|
| `mixed_data( name = c("splitplot", "longitudinal", "counts", "binomial", "beta", "spatial", "met", "growth", "dose_response") )` | Load a mixedFlowR teaching dataset |
| `mixed_design_audit( data, response, block = NULL, whole = NULL, sub = NULL, subject = NULL, time = NULL, randomization = NULL, repeat_axes = NULL, axis_types = NULL, measurement_id = NULL, unit_strata = NULL )` | Audit an agronomic mixed-model design |
| `mixed_hierarchy( data, block = NULL, whole = NULL, sub = NULL, subject = NULL, time = NULL )` | Represent the declared experimental hierarchy |
| `mixed_balance(data, factors)` | Check balance and support of design cells |
| `mixed_pseudorep( data, response, cluster = NULL, treatment = NULL, quiet = FALSE )` | Screen for potential pseudoreplication |
| `fit_legacy_splitplot(data, response, block, whole, sub)` | Fit a classical split-plot ANOVA |
| `fit_legacy_splitsplit(data, response, block, whole, sub, subsub)` | Fit a classical split-split-plot ANOVA |
| `fit_legacy_stripplot(data, response, block, strip_a, strip_b)` | Fit a classical strip-plot ANOVA |
| `splitplot_ems(data, block, whole, sub)` | Expected mean-square map for a balanced split-plot |
| `splitplot_anova(object)` | Extract classical split-plot ANOVA strata |
| `compare_legacy_mixed(data, response, block, whole, sub, REML = TRUE)` | Compare legacy split-plot and mixed-model representations |
| `mixed_capabilities()` | Inspect mixedFlowR backend capabilities |
| `mixed_blocks(module = NULL)` | Inspect the 70-block implementation registry |

## Core fit and random effects

| Function | Purpose |
|---|---|
| `mixed_fit( formula, data, family = stats::gaussian(), engine = c("auto", "lme4", "nlme", "glmmTMB"), random = NULL, correlation = NULL, weights = NULL, REML = TRUE, ziformula = ~0, dispformula = ~1, ..., design = NULL, design_action = c("warn", "error") )` | Fit a mixed model through an appropriate engine |
| `mixed_random_intercepts(data, response, fixed, group, engine = "lme4", ...)` | Fit a random-intercept mixed model |
| `mixed_random_slopes( data, response, fixed, slope, group, correlated = TRUE, ... )` | Fit a random-slope mixed model |
| `mixed_nested(data, response, fixed, groups, ...)` | Fit nested random effects |
| `mixed_crossed(data, response, fixed, groups, ...)` | Fit crossed random effects |
| `mixed_blup( object, group = NULL, format = c("native", "table"), level = 0.95, design_check = c("warn", "error") )` | Extract conditional random-effect predictions (BLUPs/modes) |

## GLMM families

| Function | Purpose |
|---|---|
| `mixed_glmm(formula, data, family, engine = c("lme4", "glmmTMB"), ...)` | Fit a generalized linear mixed model |
| `mixed_binomial(data, successes, failures, fixed, group, engine = "lme4", ...)` | Fit a binomial mixed model |
| `mixed_count( formula, data, family = c("nbinom2", "nbinom1", "poisson"), engine = NULL, ... )` | Fit a count mixed model |
| `mixed_beta(formula, data, link = "logit", ...)` | Fit a beta mixed model |
| `mixed_zero_inflated( formula, data, family = NULL, ziformula = ~1, dispformula = ~1, ... )` | Fit a zero-inflated or hurdle-style mixed model |

## Inference

| Function | Purpose |
|---|---|
| `mixed_emmeans(object, specs, ...)` | Estimated marginal means for mixed models |
| `mixed_contrasts( object, specs = NULL, method = "pairwise", adjust = "tukey", ..., factor = NULL, by = character(), control = NULL, ddf = "auto", test_scale = c("link", "response"), alpha = 0.05, level = 0.95, emm_args = list(), seed = 123, family_scope = c("within", "pooled") )` | Contrasts among mixed-model estimated marginal means |
| `mixed_cld( object, specs = NULL, adjust = "tukey", alpha = 0.05, ..., factors = NULL, design_check = c("error", "warn"), ddf = "auto", scale = c("link", "response"), test_scale = c("link", "response"), level = 0.95, emm_args = list() )` | Compact-letter display for estimated marginal means |
| `mixed_trend(object, specs, var, ...)` | Estimate quantitative-factor trends |
| `mixed_curve(object, variable, values, by = NULL, type = "response", ...)` | Estimate a mixed-model response curve |
| `mixed_anova( object, ddf = c("Satterthwaite", "Kenward-Roger", "backend", "asymptotic", "nlme-marginal", "nlme-sequential"), type = 3, design_check = c("warn", "error") )` | Design-aware omnibus inference for mixed models |
| `mixed_quantitative( data, response, quantitative, qualitative = NULL, group, degree = 2, basis = c("polynomial", "linear", "spline"), df = 4, engine = "lme4", ... )` | Fit qualitative-by-quantitative mixed response models |
| `mixed_optimum( object, variable, range, by = NULL, objective = c("max", "min"), n = 201, ... )` | Locate an optimum on an estimated mixed-model response curve |

## Covariance

| Function | Purpose |
|---|---|
| `mixed_covariance( type = c("ar1", "car1", "cs", "arma", "toep", "us", "diag", "ou", "exp", "gau", "mat"), time = NULL, group = NULL, spatial = NULL )` | Specify a covariance structure |
| `mixed_heterogeneity( formula, data, random = NULL, variance_group = NULL, correlation = NULL, ..., variance_function = NULL, engine = c("nlme", "glmmTMB"), dispformula = NULL, family = stats::gaussian(), REML = NULL, method = NULL )` | Fit a heterogeneous-residual linear mixed model |
| `mixed_ar1( data, response, fixed, time, group, engine = c("nlme", "lme4", "glmmTMB"), family = stats::gaussian(), ..., random = NULL, REML = NULL, correlation_group = NULL )` | Fit a discrete AR(1) mixed model |
| `mixed_car1( data, response, fixed, time, group, ..., random = NULL, REML = TRUE, correlation_group = NULL )` | Fit a continuous-time AR(1) mixed model |
| `mixed_toeplitz( data, response, fixed, time, group, family = stats::gaussian(), ... )` | Fit a Toeplitz structured mixed model |
| `mixed_covariance_compare(...)` | Compare candidate covariance structures |
| `mixed_spatiotemporal( data, response, fixed, time, group, structure = c("ou", "ar1"), family = stats::gaussian(), ..., second_axis = NULL, axis_structures = NULL, random_groups = NULL, design = NULL, design_action = c("warn", "error"), REML = NULL, third_axis = NULL )` | Fit temporal or separable two- or three-axis covariance mixed models |
| `mixed_spatial_covariance( data, response, fixed, x, y, structure = c("exp", "gau", "mat"), family = stats::gaussian(), ..., group = NULL, engine = c("glmmTMB", "nlme"), random = NULL, correlation_group = NULL, coordinate_scale = c(1, 1), angle = 0, nugget = FALSE, REML = NULL )` | Fit a spatial covariance mixed model |
| `mixed_temporal_grid(data, time, by = NULL, n = 100)` | Build a regular prediction grid for repeated measurements |
| `mixed_covariance_plot(object, group = NULL, correlation = TRUE, color = NULL)` | Plot an estimated random-effect covariance matrix |

## Robust and bootstrap

| Function | Purpose |
|---|---|
| `mixed_robust(formula, data, ...)` | Fit a robust linear mixed model |
| `mixed_robust_influence(object, cluster = NULL)` | Screen influence in a robust mixed-model fit |
| `mixed_compare_robust(classical, robust = NULL)` | Compare classical and robust mixed-model estimates |
| `mixed_contamination(object, cluster = NULL, threshold = 2.5)` | Flag observations or clusters for contamination sensitivity |
| `mixed_robust_vcov(object, cluster, type = "CR2")` | Cluster-robust covariance for fixed effects |
| `mixed_boot( object, statistic = c("fixed", "variance", "covariance", "vpc", "icc", "emmeans", "contrast", "probability", "blup", "letter_stability"), B = 999, method = c("parametric", "wild"), interval = c("percentile", "BCa", "transformed", "t"), level = 0.95, cluster = NULL, seed = 123, ..., specs = NULL, by = NULL, contrast_method = NULL, emm_args = list(), scale = c("link", "response"), shared_groups = NULL, min_valid = 0.95, design_check = c("warn", "error"), factors = NULL, adjust = "tukey", alpha = 0.05, ddf = "auto", test_scale = c("link", "response") )` | Bootstrap inference for mixed models |
| `mixed_boot_fixed(object, ...)` | Bootstrap fixed effects |
| `mixed_boot_variance(object, ...)` | Bootstrap variance components |
| `mixed_boot_predict( object, newdata, B = 999, level = 0.95, re.form = NA, seed = 123, ..., scale = c("link", "response"), min_valid = 0.95, design_check = c("warn", "error"), interval = c("percentile", "transformed", "t") )` | Bootstrap mean predictions from a mixed model |

## GAMLSS, Bayes, nonlinear

| Function | Purpose |
|---|---|
| `mixed_gamlss( formula, data, family = "NO", sigma.formula = ~1, nu.formula = ~1, tau.formula = ~1, random = NULL, re_random = NULL, correlation = NULL, ... )` | Fit a mixed GAMLSS model |
| `mixed_gamlss_parameters(object, parameters = c("mu", "sigma", "nu", "tau"))` | Extract fitted GAMLSS distribution parameters |
| `mixed_gamlss_select(..., k = 2)` | Compare GAMLSS candidates with generalized AIC |
| `mixed_gamlss_quantiles(object, probs = c(0.025, 0.5, 0.975))` | Obtain fitted conditional quantiles from a GAMLSS model |
| `mixed_gamlss_diagnose(object)` | Diagnose a GAMLSS fit |
| `mixed_bayes( formula, data, family = stats::gaussian(), prior = NULL, chains = 4, iter = 2000, backend = NULL, seed = 123, ... )` | Fit a Bayesian multilevel model |
| `mixed_prior(formula, data = NULL, family = stats::gaussian(), ...)` | Inspect or design priors for a Bayesian mixed model |
| `mixed_prior_predictive( formula, data = NULL, family = stats::gaussian(), prior = NULL, chains = 4, iter = 1000, seed = 123, ... )` | Run prior predictive simulation |
| `mixed_posterior( object, variables = NULL, rope = NULL, threshold = NULL, level = 0.95, summary = FALSE )` | Extract posterior draws, or summarise them with ROPE/diagnostics |
| `mixed_pp_check(object, type = "dens_overlay", ndraws = 100, ..., ppp = FALSE)` | Posterior predictive check |
| `mixed_loo(object, ...)` | Leave-one-out predictive assessment for Bayesian models |
| `mixed_nonlinear( model, data, engine = c("nlme", "lme4", "brms"), fixed = NULL, random = NULL, groups = NULL, start = NULL, ... )` | Fit a nonlinear mixed model through an established engine |
| `mixed_growth( data, response, time, group, model = c("logistic", "gompertz"), start = NULL, ... )` | Fit a logistic or Gompertz growth mixed model |
| `mixed_dose_response(data, response, dose, group, start = NULL, ...)` | Fit a four-parameter dose-response mixed model |
| `mixed_random_curve(response, time, data, group, degree = 1, fixed = "1", ...)` | Fit a random regression curve |

## Spatial and MET

| Function | Purpose |
|---|---|
| `mixed_spatial_field( data, response, genotype, col, row, fixed = NULL, random = NULL, genotype_as_random = FALSE, nseg = c(6, 6), ... )` | Fit a P-spline spatial field-trial model |
| `mixed_spatial_surface(object, grid = c(50, 50))` | Extract and plot the fitted SpATS spatial surface |
| `mixed_met( fixed, random, data, rcov = ~units, solver = c("mmes", "mmer"), ..., response = NULL, genotype = NULL, environment = NULL, audit = TRUE, rep = NULL )` | Fit a multi-environment mixed model with sommer |
| `mixed_gxe( data, response, genotype, environment, model = c("fa", "diagonal", "unstructured", "compound"), nPC = 2, ..., engine = c("sommer", "glmmTMB", "lme4"), residual = c("homogeneous", "heterogeneous"), audit = TRUE, rep = NULL )` | Fit genotype-by-environment covariance models (joint MET) |

## Batch, diagnostics, presentation

| Function | Purpose |
|---|---|
| `mixed_batch( data, responses, formula, design, terms, factors = NULL, fit_args = list(), anova_args = list(ddf = "Satterthwaite", type = 3), cld_args = list(), response_args = list(), fixed_ddf = "auto", adjust_across = c("BY", "BH", "holm", "bonferroni"), family_scope = c("global", "term"), alpha = 0.05, level = 0.95, allow_unknown = FALSE, allow_singular = FALSE, parallel = c("no", "snow"), ncpus = 1L, seed = 123L )` | Fit an audited batch of mixed-model responses |
| `mixed_batch_table( object, component = c("tests", "ledger", "factorial", "fixed"), layout = c("long", "wide"), format = c("data.frame", "excel"), file = NULL, overwrite = FALSE, language = c("pt", "en") )` | Consolidate audited batch results |
| `mixed_batch_plot( object, type = c("significance", "forest"), language = c("pt", "en"), file = NULL, width = 18, height = 16, units = "cm", dpi = 600 )` | Plot batch inference without recomputing tests |
| `mixed_diagnose( object, simulate = FALSE, nsim = 250, covariance = FALSE, max_dim = 200L )` | Diagnose a mixed-model fit |
| `mixed_influence(object, group, ...)` | Influence diagnostics for grouped mixed models |
| `mixed_compare( ..., method = c("auto", "information", "LRT", "Kenward-Roger", "parametric-bootstrap", "exact-RLRT", "covariance-information"), nsim = 999, seed = 123, design_check = c("warn", "error") )` | Compare mixed models with design-aware safeguards |
| `mixed_table( object, component = c("fixed", "random", "anova", "emmeans", "bootstrap", "diagnostics", "comparison", "factorial", "contrasts", "publication", "intervals", "met"), format = c("data.frame", "markdown", "latex", "html", "flextable", "word", "excel"), digits = 3, caption = NULL, ..., language = c("none", "pt", "en"), notes = TRUE, layout = c("long", "wide"), columns = NULL, file = NULL, overwrite = FALSE, style = c("plain", "journal") )` | Create publication-oriented tables from mixed-model results |
| `mixed_plot( object, type = c("raw", "residuals", "fixed", "random", "curve", "covariance", "bootstrap", "spatial", "main", "factorial", "forest", "caterpillar", "shrinkage"), x = NULL, y = NULL, by = NULL, values = NULL, show_data = TRUE, file = NULL, width = 7, height = 5, dpi = 600, ..., units = "in", background = NULL, color = NULL )` | Create publication-ready mixed-model graphics |
| `mixed_tour( topic = c("splitplot", "random_effects", "covariance", "robust", "gamlss", "bayes", "spatial", "met"), run = FALSE )` | Interactive teaching tour of mixed-model concepts |
| `mixed_report(object, file, title = "mixedFlowR analysis report")` | Write a reproducible Markdown analysis report skeleton |
| `tidy(x, ...) glance(x, ...) \method{tidy}{mixedflow_fit}(x, component = c("fixed", "random", "blup", "met"), ...) \method{glance}{mixedflow_fit}(x, ...) \method{tidy}{mixedflow_boot}(x, ...) \method{glance}{mixedflow_boot}(x, ...) \method{tidy}{mixedflow_diagnostics}(x, ...) \method{glance}{mixedflow_diagnostics}(x, ...) \method{tidy}{mixedflow_table}(x, ...) \method{glance}{mixedflow_batch}(x, ...)` | Tidy and glance summaries for mixedFlowR objects |
| `tidy(x, ...) glance(x, ...) \method{tidy}{mixedflow_fit}(x, component = c("fixed", "random", "blup", "met"), ...) \method{glance}{mixedflow_fit}(x, ...) \method{tidy}{mixedflow_boot}(x, ...) \method{glance}{mixedflow_boot}(x, ...) \method{tidy}{mixedflow_diagnostics}(x, ...) \method{glance}{mixedflow_diagnostics}(x, ...) \method{tidy}{mixedflow_table}(x, ...) \method{glance}{mixedflow_batch}(x, ...)` | Tidy and glance summaries for mixedFlowR objects |

Coverage: 82/82 exported functions. Each has three discrepant self-contained examples and verified references in the manual (`?mixedFlowR`).
