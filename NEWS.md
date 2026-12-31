# mixedFlowR 0.2.0

* Consolidation of Phases B-G over the 0.1.0.9051 candidate (API of the
  original 80 exports preserved; `tidy()`/`glance()` added in Phase D,
  82 exports): corrections and S3 print/summary methods; named random-
  effects interpretation (empirical BLUP vs conditional mode, named
  ICC/VPC estimands and scales, non-interchangeable heritability
  definitions, singularity patterns, typical vs population means);
  presentation (colour safeguards, caterpillar/shrinkage, alt text,
  journal tables); bootstrap/coverage (transformed and t intervals,
  native wild cluster, failures counted, `few_blocks` flag with
  known-truth calibration showing no universal calibration); joint MET
  audit without environment exclusion; GLMM parts declared and Bayesian
  priors/ROPE/diagnostics. Every exported function carries three
  discrepant self-contained examples in the manual (audited scenario by
  scenario in clean sessions; absent optional engines declared in
  `\dontrun` or `requireNamespace()` guards) and verified references.
  README with six executed examples, cheatsheet covering 82/82 exports.
  `mixed_joint_*`, site, CRAN and publication remain separate gates.
  Known limitations: brms/Stan, sommer, SpATS, robustlmm and
  clubSandwich routes not run in this environment (clear errors);
  bootstrap with few blocks undercovers and is flagged, not labelled
  plain 95%.

# mixedFlowR 0.1.0.9057

* Fase G GLMM/Bayes (no new exports): glmmTMB fits declare their parts
  in `$parts` (conditional / zero-inflation / dispersion formulas,
  random groups per part, family/link, latent-variance support --
  full for Gaussian identity, binomial logit/probit/cloglog and
  log-link Poisson/negative-binomial/Gamma, partial otherwise with
  no invented latent variance). `tidy()`/`mixed_table()` fixed and
  random tables carry a `part` column with zi/disp rows instead of
  silently dropping them; `glance()` reports family/link,
  zero-inflation, modelled dispersion and latent support. Clear
  errors replace backend failures: glmmTMB-only families with
  `engine = "lme4"`, negative-binomial counts with lme4,
  `ziformula = ~0`, unsupported beta links. Beta boundary values are
  still refused, never squeezed.
* Bayes: `mixed_bayes()` validates chains/iter/prior/mock backend
  before the optional-engine check and records priors (defaults
  declared) and sampler configuration. `mixed_posterior()` gains
  `rope`/`threshold`/`level`/`summary`: credible intervals labelled
  as such, ROPE decomposition summing to 1, threshold probabilities
  and R-hat/ESS diagnostics (missing diagnostics declared, never a
  pass); numeric draws input is accepted and declared.
  `mixed_pp_check(ppp = TRUE)` adds posterior predictive p-values
  (diagnostic, not a causal test); `mixed_loo()` attaches a Pareto-k
  summary. Absent brms/Stan remains a clear error naming the engine;
  no frequentist substitute. Touched functions carry three
  discrepant self-contained examples and verified references.

# mixedFlowR 0.1.0.9056

* Fase F joint MET (no new exports; `mixed_joint_*` remains its own
  approval gate): `mixed_gxe()` gains `engine` (`sommer` default
  preserved, `glmmTMB` diagonal/unstructured GxE covariance, `lme4`
  compound symmetry), `residual = "heterogeneous"` (environment-specific
  dispersion via glmmTMB; choose by REML comparison, never by deleting
  environments) and a joint MET audit attached as `$met_audit` --
  genotype-environment connectivity, replication and missing cells
  (design gaps, not zeros), within-cell heterogeneity, descriptive
  environment flags with every environment retained (no CV/replication
  exclusion rule), leave-one-environment-out rank sensitivity,
  Finlay-Wilkinson slope, Wricke ecovalence and WAAS on cell means
  (labelled descriptive), WAASB from BLUP GxE effects when extractable
  (declared not computed when singular), named entry-mean/plot-basis
  heritability in the balanced-complete case (NA with reason otherwise;
  Cullis/Piepho-Moehring are not interchangeable), and a
  `few_environments` flag below 8 environments travelling into
  `glance()`. `mixed_met()` attaches the same audit when
  response/genotype/environment are declared. `tidy(component = "met")`
  and `mixed_table(component = "met")` expose the stability table.
  Factor-analytic reduced rank remains sommer-only with a clear error
  elsewhere.

# mixedFlowR 0.1.0.9055

* Fase E bootstrap/coverage: `mixed_boot()` gains
  `interval = "transformed"` (pivotal on log/logit/atanh scale for
  SD/variance, ICC/VPC and correlations; identity declared otherwise)
  and `interval = "t"` (transformed percentile widened by qt/qnorm,
  df = smallest grouping levels - 1); the percentile default is
  unchanged and BCa stays on the legacy confintROB route. Boundary
  estimates fall back to percentile, declared per estimand in the new
  `ci_info` table (kind, method used, fallback, boundary proportion,
  Monte Carlo SE per endpoint); boundary replicates are kept and
  counted, as are failures and singular refits (ledger denominator =
  requested B). Native wild cluster bootstrap for fixed effects of a
  Gaussian LMM (`method = "wild"`, explicit `cluster`, Webb six-point
  weights below 10 clusters, Rademacher otherwise, sign stability
  recorded) replaces the unverified legacy route for that estimand.
  `few_blocks` flag (smallest grouping factor < 8 levels) travels with
  the object into print, tidy/glance and bootstrap tables: known-truth
  calibration (balanced RCBD, 5 treatments, 2000 trials x B = 499)
  shows nominal 95% percentile coverage for block variance of
  0.79/0.88/0.91 at 4/8/20 blocks (ICC 0.5), transformed 0.88/0.95/0.97
  and t 0.92/0.92/0.93 -- no universal calibration, hence the flag
  instead of a plain "95%" label. `mixed_boot_predict()` gains the
  same interval argument (identity scale, declared).

# mixedFlowR 0.1.0.9054

* Fase D presentation: `mixed_plot()` gains `color` (NULL = Okabe-Ito
  default, palette name, single colour or user vector) with safeguards
  -- no silent recycling, monotonic-luminance continuous ramps,
  near-white diverging centres, colour never the sole encoding -- plus
  `caterpillar` and `shrinkage` plot types, alt text and a
  `mixedflow_plot_info` audit attribute on every plot, and an
  `.alt.txt` sidecar on export. `mixed_covariance_plot()` gains the
  same colour argument (diverging for correlations).
* New exported `tidy()`/`glance()` generics with methods for fits,
  bootstrap, diagnostics, tables and batches; uncertainty is labelled
  in the row and glance carries the singularity pattern and bootstrap
  ledger counts (failures counted, never discarded silently).
* `mixed_table(style = "journal")`: booktabs rules and, in rendered
  formats, estimate and interval combined in one `Estimate [CI]`
  column; the data-frame output keeps separate numeric columns.
  Exports 80 -> 82 (tidy, glance).

# mixedFlowR 0.1.0.9053

* Fase C interpretation of random effects (API of 80 exports preserved):
  conditional predictions are named empirical BLUP (conditional mean)
  under Gaussian identity and conditional mode on the link scale (not a
  strict BLUP) in a GLMM, with plug-in `pev`, `term.variance`,
  `reliability` and `accuracy` columns; VPC/pair ICC rows carry named
  adjusted estimands (conditional on fixed effects, not null-model
  shares) and their scale; singular fits name the boundary pattern
  (zero variance / correlation at +-1) in warnings, tables and
  diagnostics instead of a bare flag; table notes (pt/en) declare
  typical (median-unit) versus population means for GLMM marginal
  means, unit-specific fixed coefficients, and that heritability
  definitions (Cullis generalized h2, Piepho-Moehring, variance ratio)
  are not interchangeable.

# mixedFlowR 0.1.0.9052

* Fase B corrections (API of 80 exports preserved): Bayesian downstream
  functions reject non-Bayesian objects before checking the optional
  brms dependency; restricted glmmTMB bootstrap refits no longer
  re-evaluate the caller's data symbol; nonlinear nlme fits gain a
  verified analysis-row/residual adapter; likelihood comparison reports
  convergence detail instead of a bare non-finite log likelihood; the
  nonexistent glmmTMB::checkDepPackageVersion call is replaced by a
  TMB build-version comparison; non-ASCII characters in R code use
  unicode escapes.
* Print and summary S3 methods for mixedflow_fit, mixedflow_boot,
  mixedflow_batch, mixedflow_audit, mixedflow_diagnostics,
  mixedflow_covariance, mixedflow_tour, mixedflow_table and
  mixedflow_legacy_splitplot replace raw list display.
* Vignette v12 compares converged nlme spatial candidates and declares
  the non-convergent glmmTMB Gaussian/Matern fits on the teaching field
  instead of comparing non-finite likelihoods.

# mixedFlowR 0.1.0.9051

* 10E: integrated local evidence runner, Windows launcher and 22-gate ledger. No statistical algorithms changed. All R execution pending; no automatic release promotion.

# mixedFlowR 0.1.0.9050

* 10D: distinguish missing, unloadable and outdated optional packages; preserve original namespace diagnostics and expose loadability metadata through mixed_capabilities().
* Required formula dependencies no longer silently skip loading. Reject mock Bayesian fits; record the selected backend without substituting another one.
* Local dependency and S3 load-order preflight added. No R runtime tests or release approval.

# mixedFlowR 0.1.0.9049

* 10C: complete pkgdown navigation, bilingual release guide, self-contained batch example candidates and static API documentation audit.
* Corrects vignette titles and synchronizes version metadata. Adds local documentation regeneration and site validation scripts. No statistical algorithms changed.
* Rd regeneration, vignette compilation, rendered output and R CMD check remain pending on the local PC. No release approval.

# mixedFlowR 0.1.0.9048

* Adds batch integration and installed-package PSOCK validation fixtures.
* Consolidates candidate simulation execution for all 28 identifiers, with per-attempt ledgers and conservative Monte Carlo triage. Coverage of original targets remains partial.
* Adds differential tests with explicit absolute/relative tolerances for equivalent models and native inference. Runtime validation remains deferred.

# mixedFlowR 0.1.0.9045

* Adds `mixed_batch()`, `mixed_batch_table()` and `mixed_batch_plot()` without removing existing exports.
* Preserves response-specific experimental-unit audits, stage failures and predeclared omnibus families.
* Adds BY, BH, Holm and Bonferroni across responses; incomplete families are withheld. Within-response letters remain unchanged.
* Candidate PSOCK mode for installed lme4, selected-component Excel workbook and fixed-coefficient panels. R validation deferred.

# mixedFlowR 0.1.0.9042

* 08D: restricted Gaussian random-intercept prediction-error bootstrap, with simulated latent truth; adjusted pairwise rejection and agreement frequencies for factorial letter stability.
* 08E: independent per-replicate L'Ecuyer-CMRG streams, serial and installed lme4 PSOCK candidate routes, explicit failure without fallback. RNG draws change from previous development snapshots. nlme and sommer remain unsupported rather than dropping covariance terms.
* 08F: aligned interval tables and forest comparisons for BLUPs, audited contrasts and EMMs, in addition to the existing fixed-effect route. Bootstrap intervals remain pointwise. Variance analytic intervals remain unavailable. R validation deferred.

# mixedFlowR 0.1.0.9039

* 08A-08C: audited serial parametric simulation/refit with per-replicate status; fixed effects, native covariance parameters, restricted VPC/ICC, EMMs, contrasts, probabilities and mean predictions. Experimental glmmTMB refit restricted to eligible original data.
* Compatibility notice: small teaching runs retain draws but withhold intervals below 20 valid replicates. Audited output uses a ledger rather than a native bootMer object; legacy confintROB retains native output and requires version 1.2. Parallel settings beyond serial, unresolved design risks and unverified prediction groups fail explicitly. Local validation and migration review required.

# mixedFlowR 0.1.0.9036

* 07A-07C: audited factorial and contrast tables, long and wide publication views with separate response families, Word and Excel exports, bilingual metadata and publication notes. Numerical and export tests deferred to local R.

# mixedFlowR 0.1.0.9033

- Candidate 06C and 06D: audited forest plots for five components, keyed interval panels and overlay; fixed-effect analytic/bootstrap comparison on supported lme4 models.
- Candidate 06E: vector and raster export, named physical units, accessible colours and shapes, local visual snapshot tests.
- No R execution or approved visual snapshots; bootstrap for EMMs, contrasts and BLUPs remains deferred.

# mixedFlowR 0.1.0.9030

- Candidate 05C: BH and BY within declared families; raw-P pooled BH, BY, Holm and Bonferroni across slices of one focal factor.
- Candidate 06A and 06B: main and factorial mean plots with pointwise intervals, raw observations, three alphabets, facets and bilingual captions.
- Plot and inferential runtime verification, visual regression and cross-response FDR remain pending.

# mixedFlowR 0.1.0.9027

- Candidate 04D: global subject pairing screen and bilingual factorial contrast vignette.
- Candidate 05A: audited pairwise and single-control families, explicit adjustments and intervals.
- Candidate 05B: named planned contrasts, coefficient orthogonality and estimated contrast covariance. Legacy incompatible adjustments now warn or stop.
- FDR, R tests and statistical validation remain pending.

# mixedFlowR 0.1.0.9024

- Candidate 04A to 04C: explicit factorial simple effects, three alphabets, estimability and replication screens, family and contrast ledgers. Legacy calls retained.
- R tests and statistical validation deferred to the local PC.

# mixedFlowR 0.1.0.9021

- Candidate 03L: explicit paired three-axis Gaussian separable covariance, parameter and support screens.
- Candidate 03M: native conditional and coordinate covariance diagnostics, matrix conditioning, restricted nlme covariance-information comparison.
- Candidate 03N: repeated-measure simulation candidates and pseudoreplication fixtures, per-attempt ledger and local runner integration. SIM24 remains deferred.
- Strict sommer inference remains unverified. All R tests and simulations are deferred.

# mixedFlowR 0.1.0.9018

- Candidate 03I: joint residual variance strata, native nlme variance functions and explicit glmmTMB dispersion.
- Candidate 03J: spatial covariance fields, native residual correlations, fixed coordinate rotation and scaling, optional nlme nugget.
- Candidate 03K: explicit paired two-axis Gaussian separable covariance via sommer 4.5.32; strict inference remains unavailable until sample and stratum adapters are verified.
- Temporal-only legacy route retains ML default and requires numeric visit indices. Spatial duplicate keys are rejected. No automatic model simplification. Runtime checks deferred to local R.

# mixedFlowR 0.1.0.9015

- Candidate 03F: optional bilingual table notes.
- Candidate 03G: multidimensional support and fitted grouping partition audit.
- Candidate 03H: guarded AR1, CAR1 and Toeplitz wrappers, explicit nested nlme grouping and provenance.
- Discrete temporal helpers now reject ambiguous nonnumeric visit labels, duplicate keys and compressed calendars; encode visits explicitly. No automatic model simplification. Runtime validation deferred.

# mixedFlowR 0.1.0.9012

* Add opt-in standardized covariance component reports and restricted VPC/pair ICC for iid random-intercept LMMs (03C).
* Add conditional prediction tables with native standard deviations and plug-in intervals (03D).
* Add guarded single-component exact-RLRT via optional RLRsim (03E).
* Preserve existing public function names and default extraction; local R validation remains deferred.

# mixedFlowR 0.1.0.9009

* Define provisional numerical and simulation acceptance contracts (02C).
* Add opt-in fixed-effect inference reports with explicit df, Wald/profile/parametric bootstrap intervals where supported and conditional coefficient transformations (03A).
* Add explicit Wald omnibus routes and native nlme F tests; gate recent Gaussian glmmTMB small-sample methods by capability (03B).
* Retain native API and legacy fixed extraction; unsupported methods fail explicitly. Local R validation remains deferred.

# mixedFlowR 0.1.0.9006

* Add evidence-linked methodological requirements for small-sample inference, variance boundaries, ICC, hierarchical bootstrap, random-effect prediction and pseudoreplication.
* Document recent agricultural studies and validation targets. No R API changes.

# mixedFlowR 0.1.0.9005

* Document native engine capabilities, covariance layers and repeated-measures integration limits.
* Add pseudoreplication audit requirements and local validation targets. No R API changes.

# mixedFlowR 0.1.0.9004

* Record engine versions, native calls, R/platform and warning capture status.
* Check glmmTMB/TMB binary compatibility before fitting; do not substitute another engine.
* Align response residuals, cluster covariance and contamination summaries by verified observation IDs; report unavailable diagnostics explicitly.
* Distinguish unknown convergence from failure and singularity. Runtime validation deferred.

# mixedFlowR 0.1.0.9003

* Audit analysis rows and recheck replication after omission.
* Guard likelihood comparisons by engine, sample, response, weights, offsets and estimation method.
* Require strictly nested fixed effects and identical random structures for lmer tests.
* Align cluster covariance IDs to the fitted sample. Runtime validation deferred.
* Previously accepted unverified comparisons now stop explicitly; see audit/RELATORIO_01C.md.

# mixedFlowR 0.1.0.9002

* Explicit treatment-specific randomization units and observed replication counts.
* Optional structural design screening in mixed_fit and backend warning provenance.
* Up to three measurement axes and duplicate measurement-key checks. Runtime validation pending.

# mixedFlowR 0.1.0.9001

* Preserve requested model structures or stop with an explicit incompatibility message.
* Validate beta response without evaluating random-effect terms.
* Distinguish unknown convergence from success; check the glmmTMB optimizer code.
* Validate Bayesian fit inputs and retain the original Stan error.
* Preserve bootstrap parameter names and avoid duplicate residual standard deviations.
* Separate historical evidence from new validation. Runtime tests remain pending.

# mixedFlowR 0.1.0.9000

* Initial development implementation of blocks 1-70.

## Vignettes

* The vignette section is now organised as a Start Here overview followed by five
  progressive instructional blocks (foundations and core models; dependence,
  quantitative effects, diagnostics and robustness; advanced inference and
  distributional modelling; spatial, MET, publication and teaching; state of the
  art, validation and complete workflows). `_pkgdown.yml` publishes that order.
* The twenty focused tutorials were replaced by full teaching versions (14 to 41
  code chunks each, learning objectives, interpretation notes, exercises and
  references) and `v00-start-here-overview.Rmd` was added as the orientation map
  derived from the foundations-to-advanced tutorial.
* Vignette file names now begin with a letter (`v01-...` instead of `01-...`),
  which is required for the files installed under `inst/doc`.
* Vignette code is evaluated. The previous snapshot set `eval = FALSE` in every
  vignette, so "re-building of vignette outputs ... OK" proved only that the
  documents converted, never that the analyses ran. Optional engines are declared
  per chunk with `requireNamespace()`; the only non-evaluated blocks are Stan
  sampling, file-writing demonstrations and the release commands that cannot run
  inside the check they audit, and each says so in the text.

## Fixes during local validation (Windows, R 4.6.0)

* `R/block-registry.R` did not parse. The 70-block registry was written as
  `list(1 = list(...), 2 = list(...), ...)`, and a bare number is not a valid
  argument tag in R, so the file failed at `1 =` (line 3, column 5). Because
  nothing in the package could be parsed, `pkgload::load_all()`,
  `roxygen2::roxygenise()`, `R CMD build` and `R CMD check` were all blocked at
  the entry point. Root cause: the registry was authored in an environment
  without an R runtime and the static gate only balanced delimiters. Fix: quote
  the 70 tags (`"1" = list(...)`), which keeps the block numbers visible in the
  source while `mixed_blocks()` continues to read the registry by position
  (`seq_along()` plus `[[i]]`), so no behaviour changed.

* Fits are now recorded with a re-evaluable call. Estimation used to run as
  `lme4::lmer(formula, data = data, ...)` inside the wrapper, so the stored call
  referred to the internal variable names. Every backend that rebuilds the model
  from its call therefore failed: `lmerTest::as_lmerModLmerTest()` could not
  extract the deviance function, which removed both Satterthwaite and
  Kenward-Roger inference; `pbkrtest::PBmodcomp()` resolved `data` to
  `utils::data` and refused the parametric-bootstrap comparison; `emmeans` could
  not recover the data for models whose formula environment was a namespace. Fix:
  the data is bound under a stable name in an environment that travels with the
  formula (`.mf_fit()`), so the recorded call stays small and re-evaluable. All
  `lme4`, `nlme`, `glmmTMB` and `robustlmm` entry points use it.

* `mixed_anova()` called `lmerTest::anova()`, which `lmerTest` does not export;
  the S3 method is reached through `stats::anova()` on the converted fit.

* `mixed_anova(ddf = "Kenward-Roger")` now refuses an ML fit with the scientific
  reason (the correction uses the REML covariance of the variance components)
  instead of forwarding a backend message about deviance functions.

* `mixed_influence()` works again. `influence.ME` does not evaluate the model
  call: it takes the third element as text and looks the data up with `get()`,
  and it also expects `lme4` to be attached. The adapter renames the data
  argument to the name `influence.ME` reserves for model-frame data and attaches
  `lme4` for the duration of the call.

* `mixed_gxe()` was calling the previous reduced-rank interface. In the current
  stack `rrm()` is supplied by `enhancer`, takes a two-way table of identifiers
  by features, and must be wrapped in a structure function. The factor-analytic
  model now builds the genotype-by-environment table of observed means, refuses
  an incomplete grid or an impossible number of factors with a design-level
  message, and fits `vsm(usm(rrm(...)), ism(...))`. `sommer` and `enhancer` are
  attached for the call because `sommer` resolves its structure functions through
  the search path.

* `mixed_gamlss()` supports both random-effect routes again. `gamlss` resolves
  `re()` through the search path and reads the data argument of its own call in
  the global environment, so the package attaches `gamlss` for the fit and, on
  that route only, passes the data in the call itself.

* `mixed_spatial_field()` accepts design terms (`fixed`, `random`) as one-sided
  formulas or as column names, the string-first idiom used elsewhere in the
  package; an absent column is reported as a design error before estimation.
  Previously `"block"` reached `SpATS` as an invalid formula.

* `mixed_design_audit()` and `mixed_pseudorep()` work for repeated-measure
  designs with no treatment factor declared; the cluster screen used a
  length-one placeholder that made `table()` fail.

* Bootstrap intervals carry the name of the parameter they belong to, and
  `mixed_table(component = "bootstrap")` uses it. An unnamed interval matrix used
  to make the table fail outright.

## Documentation

* `man/` is generated by roxygen2 from the authoritative source comments. The
  snapshot shipped hand-written Rd files that roxygen skipped, so documentation
  and code could drift apart. Regeneration also removed every `\usage` line wider
  than 90 columns, and the long `@examples` lines were reflowed by re-parsing and
  deparsing each expression, so no example was broken by a blind text wrap.
* `\dontrun` is now used only where an example would sample with Stan or run a
  production-size bootstrap; everything else is `\donttest` and therefore runs
  under `R CMD check --as-cran`.

## Validation tooling

* `tools/static_audit.py` now parses the R sources through the R runtime when
  `Rscript` is available, instead of relying only on the lexical delimiter
  balance that let an unparseable `R/` tree pass. A check that cannot be
  performed is reported as `not performed` and no longer counts as a pass.
  The report no longer claims that R is unavailable when it is.
* `tests/testthat/test-registry-data.R` gained regression guards for the block
  registry: positional tags `"1"`..`"70"` in order, every registered function
  exported and existing, and shipped block metadata identical to the internal
  registry.
* `tests/testthat/test-backend-adapters.R` records one guard per defect above,
  each with the reason it matters: small-sample tests after a wrapped fit, the
  REML requirement of Kenward-Roger, parametric-bootstrap refitting, influence
  through `influence.ME`, audits of repeated-measure designs, named bootstrap
  intervals, the GxE covariance models with their design refusals, both GAMLSS
  random-effect routes, and spatial design terms.
