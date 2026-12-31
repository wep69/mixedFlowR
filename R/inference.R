#' Estimated marginal means for mixed models
#' @param object Fitted model.
#' @param specs `emmeans` specification.
#' @param ... Additional `emmeans::emmeans` arguments.
#' @return An `emmGrid`.
#' @details In a GLMM, response-scale marginal means at zero random effect are
#' typical (median-unit) means, not population means: the population mean
#' requires integrating over the random-effect distribution and is generally
#' farther from the null on the response scale. The two coincide under an
#' identity link or zero random-effect variance. Fixed-effect coefficients
#' in a GLMM are likewise unit-specific (conditional), not
#' population-averaged.
#' @export
#' @examples
#' # Example 1: Gaussian variety means (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(21)
#'   d1 <- expand.grid(block = factor(1:6), variety = factor(c("v1", "v2", "v3")))
#'   d1$y <- 10 + c(0, 2, 4)[d1$variety] + rnorm(6, 0, 1)[d1$block] +
#'     rnorm(nrow(d1), 0, 1)
#'   m1 <- mixed_fit(y ~ variety + (1 | block), d1)
#'   mixed_emmeans(m1, ~variety)
#' }
#' # Example 2: means at stated covariate values (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(22)
#'   d2 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 75, 150))
#'   d2$y <- 8 + 0.04 * d2$nitrogen + (d2$variety == "v2") * 1.5 +
#'     rnorm(8, 0, 0.8)[d2$block] + rnorm(nrow(d2), 0, 1)
#'   m2 <- mixed_fit(y ~ variety * nitrogen + (1 | block), d2)
#'   mixed_emmeans(m2, ~variety | nitrogen, at = list(nitrogen = c(0, 150)))
#' }
#' # Example 3: GLMM typical (median-unit) means on response scale
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(23)
#'   d3 <- expand.grid(block = factor(1:20), trt = factor(c("a", "b")))
#'   d3$dead <- rbinom(nrow(d3), 20, plogis(-1 + (d3$trt == "b") +
#'                                           rnorm(20, 0, 0.7)[d3$block]))
#'   d3$alive <- 20 - d3$dead
#'   m3 <- mixed_glmm(cbind(dead, alive) ~ trt + (1 | block), d3, binomial())
#'   mixed_emmeans(m3, ~trt, type = "response")
#' }
#' @references
#' Zeger, S. L., Liang, K.-Y. and Albert, P. S. (1988). Models for
#' longitudinal data: a generalized estimating equation approach.
#' *Biometrics*, 44(4), 1049--1060. \doi{10.2307/2531734}
#'
#' Bolker, B. M. et al. (2009). Generalized linear mixed models: a practical
#' guide for ecology and evolution. *Trends in Ecology & Evolution*, 24(3),
#' 127--135. \doi{10.1016/j.tree.2008.10.008}
#'
#' Lenth, R. V. (2016). Least-squares means: the R package lsmeans.
#' *Journal of Statistical Software*, 69(1), 1--33.
mixed_emmeans <- function(object,specs,...) { .mf_need("emmeans","estimated marginal means"); emmeans::emmeans(.mf_model(object),specs=specs,...) }

#' Contrasts among mixed-model estimated marginal means
#' @param object A fitted model or `emmGrid`.
#' @param specs `emmeans` specs when a fitted model is supplied.
#' @param method Contrast method.
#' @param adjust Multiplicity adjustment.
#' @param ... Additional legacy EMM arguments only.
#' @param factor Optional focal factor; enables audited family mode.
#' @param by Zero to two conditioning factors in audited mode.
#' @param control Single control level label for audited Dunnett contrasts.
#' @param ddf Degrees-of-freedom method in audited mode.
#' @param test_scale Link differences or response differences (asymptotic only).
#' @param alpha Two-sided rejection threshold.
#' @param level Confidence level.
#' @param emm_args Named EMM arguments in audited mode (weights, at, cov.reduce).
#' @param seed Seed for multivariate-t integration in audited mode.
#' @param family_scope `within` for each by slice or `pooled` for all slices of this focal factor (BH, BY, Holm or Bonferroni only).
#' @details Audited mode requires declared units and verified rows. A named list of planned contrasts must name all factor levels in every vector and sum to zero. Default adjustment is Tukey for pairwise, mvt for control and Holm for planned families. Orthogonality of coefficients does not establish independence. BH and BY control FDR under their respective dependence conditions. Pooled adjustment uses raw P values once. Holm, Sidak and FDR intervals are pointwise.
#' @return An `emmGrid` in legacy mode; an audited contrast data frame with family, coefficient, covariance and inference attributes when `factor` is supplied.
#' @export
#' @examples
#' # Example 1: Tukey pairwise variety contrasts (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(31)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2", "v3")))
#'   d1$y <- 10 + c(0, 2, 4)[d1$variety] + rnorm(8, 0, 0.8)[d1$block] +
#'     rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_fit(y ~ variety + (1 | block), d1)
#'   mixed_contrasts(m1, ~variety)
#' }
#' # Example 2: treatments versus the first-level control (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(32)
#'   d2 <- expand.grid(block = factor(1:10), dose = factor(c("ctrl", "low", "high")))
#'   d2$y <- 20 + c(0, 1.5, 3)[d2$dose] + rnorm(10, 0, 1)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.8)
#'   m2 <- mixed_fit(y ~ dose + (1 | block), d2)
#'   mixed_contrasts(m2, ~dose, "trt.vs.ctrl", adjust = "dunnettx")
#' }
#' # Example 3: planned contrasts from a precomputed EMM grid (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(33)
#'   d3 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2", "v3")))
#'   d3$y <- 10 + c(0, 2, 4)[d3$variety] + rnorm(8, 0, 0.8)[d3$block] +
#'     rnorm(nrow(d3), 0, 0.7)
#'   m3 <- mixed_fit(y ~ variety + (1 | block), d3)
#'   e3 <- mixed_emmeans(m3, ~variety)
#'   mixed_contrasts(e3, method = list("v3 vs mean(v1, v2)" = c(-0.5, -0.5, 1),
#'                                     "v2 - v1" = c(-1, 1, 0)), adjust = "holm")
#' }
#' @references
#' Bretz, F., Hothorn, T. and Westfall, P. (2011). *Multiple Comparisons
#' Using R*. CRC Press, Boca Raton.
#'
#' Dunnett, C. W. (1955). A multiple comparison procedure for comparing
#' several treatments with a control. *Journal of the American Statistical
#' Association*, 50(272), 1096--1121.
#'
#' Holm, S. (1979). A simple sequentially rejective multiple test procedure.
#' *Scandinavian Journal of Statistics*, 6(2), 65--70.
mixed_contrasts <- function(object,specs=NULL,method="pairwise",adjust="tukey",...,
                            factor=NULL,by=character(),control=NULL,ddf="auto",
                            test_scale=c("link","response"),alpha=.05,level=.95,
                            emm_args=list(),seed=123,family_scope=c("within","pooled")) {
  if(!is.null(factor)) {
    if(!is.null(specs) || length(list(...))) stop("Audited contrasts use factor, by and emm_args, not specs or legacy arguments.",call.=FALSE)
    if(missing(adjust)) adjust <- if(is.list(method)) "holm" else if(is.character(method) && length(method)==1L && method %in% c("dunnett","trt.vs.ctrl")) "mvt" else "tukey"
    return(.mf_audited_contrasts(object,factor,by,method,adjust,control,ddf,match.arg(test_scale),alpha,level,emm_args,seed,match.arg(family_scope)))
  }
  if(!missing(by) || !missing(control) || !missing(ddf) || !missing(test_scale) || !missing(alpha) || !missing(level) || !missing(emm_args) || !missing(seed) || !missing(family_scope)) stop("Audited arguments require factor.",call.=FALSE)
  .mf_need("emmeans","mixed-model contrasts")
  e <- if(inherits(object,"emmGrid")) object else mixed_emmeans(object,specs,...)
  if(missing(adjust) && is.list(method)) { warning("Planned legacy contrasts now default to Holm; specify adjustment explicitly.",call.=FALSE); adjust <- "holm" }
  if(missing(adjust) && is.character(method) && length(method)==1L && method %in% c("dunnett","trt.vs.ctrl","trt.vs.ctrl1","trt.vs.ctrlk")) { warning("Control legacy contrasts now default to dunnettx; use audited mode for explicit control and covariance-aware mvt.",call.=FALSE); adjust <- "dunnettx" }
  if(missing(adjust) && identical(adjust,"tukey") && is.character(method) && length(method)==1L && !method %in% c("pairwise","revpairwise","tukey")) { warning("Non-pairwise legacy contrasts now default to Holm; specify adjustment explicitly.",call.=FALSE); adjust <- "holm" }
  if(identical(adjust,"tukey") && (is.list(method) || (is.character(method) && length(method)==1L && !method %in% c("pairwise","revpairwise","tukey")))) stop("Tukey requires a complete pairwise family; select a suitable adjustment explicitly.",call.=FALSE)
  emmeans::contrast(e,method=method,adjust=adjust)
}

#' Compact-letter display for estimated marginal means
#' @param object Fitted model or `emmGrid`.
#' @param specs EMM specification when needed.
#' @param adjust Multiplicity adjustment.
#' @param alpha Rejection threshold for the declared adjustment (FDR target for BH/BY).
#' @param ... Additional `multcomp::cld` arguments in legacy mode only.
#' @param factors Optional ordered vector of one to three factor columns. Enables explicit simple-effect families and separate alphabets.
#' @param design_check Experimental-unit audit in factorial mode, strict by default.
#' @param ddf Factorial degrees-of-freedom method (`auto` selects Satterthwaite for lmer, containment for lme, asymptotic for GLMM).
#' @param scale Scale for displaying factorial means.
#' @param test_scale Link tests or response-difference tests (asymptotic only).
#' @param level Pointwise confidence level for means.
#' @param emm_args Named list of weights, at (non-factorial covariates only), cov.reduce for the factorial grid.
#' @details Factorial results include `families`, `contrasts`, `means_link` and `inference` attributes. Each alphabet is restricted to its own slice. Empty cells, nonestimable contrasts and insufficient replication withhold a family. Repeated comparisons require at least two shared subjects per contrast as a conservative support screen. No ANOVA-based selection. Factorial adjustment applies within each slice, not across slices. BH and BY control FDR, not FWER; letters indicate non-rejection only.
#' @return A compact-letter display. Letters encode non-rejection and should not be interpreted as proof of equality.
#' @export
#' @examples
#' # Example 1: Tukey variety grouping (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE) &&
#'     requireNamespace("multcomp", quietly = TRUE) &&
#'     requireNamespace("multcompView", quietly = TRUE)) {
#'   set.seed(41)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2", "v3", "v4")))
#'   d1$y <- 10 + c(0, 0.3, 2, 4)[d1$variety] + rnorm(8, 0, 0.8)[d1$block] +
#'     rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_fit(y ~ variety + (1 | block), d1)
#'   mixed_cld(m1, ~variety)
#' }
#' # Example 2: Sidak adjustment at alpha = 0.01 (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE) &&
#'     requireNamespace("multcomp", quietly = TRUE) &&
#'     requireNamespace("multcompView", quietly = TRUE)) {
#'   set.seed(42)
#'   d2 <- expand.grid(block = factor(1:10), trt = factor(c("a", "b", "c")))
#'   d2$y <- 15 + c(0, 1, 3)[d2$trt] + rnorm(10, 0, 0.9)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.8)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   mixed_cld(m2, ~trt, "sidak", alpha = 0.01)
#' }
#' # Example 3: Bonferroni letters from a precomputed EMM grid (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE) &&
#'     requireNamespace("multcomp", quietly = TRUE) &&
#'     requireNamespace("multcompView", quietly = TRUE)) {
#'   set.seed(43)
#'   d3 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2", "v3", "v4")))
#'   d3$y <- 10 + c(0, 0.3, 2, 4)[d3$variety] + rnorm(8, 0, 0.8)[d3$block] +
#'     rnorm(nrow(d3), 0, 0.7)
#'   m3 <- mixed_fit(y ~ variety + (1 | block), d3)
#'   e3 <- mixed_emmeans(m3, ~variety)
#'   mixed_cld(e3, adjust = "bonferroni")
#' }
#' @references
#' Piepho, H.-P. (2004). An algorithm for a letter-based representation of
#' all-pairwise comparisons. *Journal of Computational and Graphical
#' Statistics*, 13(2), 456--466.
#'
#' Bretz, F., Hothorn, T. and Westfall, P. (2011). *Multiple Comparisons
#' Using R*. CRC Press, Boca Raton.
mixed_cld <- function(object,specs=NULL,adjust="tukey",alpha=.05,...,factors=NULL,
                      design_check=c("error","warn"),ddf="auto",scale=c("link","response"),
                      test_scale=c("link","response"),level=.95,emm_args=list()) {
  if(!is.null(factors)) {
    if(!is.null(specs) || length(list(...))) stop("Factorial mode uses factors and emm_args, not specs or additional legacy arguments.",call.=FALSE)
    return(.mf_factorial_cld(object,factors,adjust,alpha,match.arg(design_check),ddf,
                             match.arg(scale),match.arg(test_scale),level,emm_args))
  }
  if(!missing(design_check)) .mf_inference_design(object,match.arg(design_check))
  else if(inherits(object,"mixedflow_fit")) .mf_inference_design(object,"warn")
  .mf_need("emmeans","compact-letter displays"); .mf_need("multcomp","compact-letter displays"); .mf_need("multcompView","compact-letter displays"); e<-if(inherits(object,"emmGrid")) object else mixed_emmeans(object,specs); multcomp::cld(e,adjust=adjust,alpha=alpha,...)
}

#' Estimate quantitative-factor trends
#' @param object Fitted model.
#' @param specs Factor(s) over which trends are compared.
#' @param var Quantitative predictor.
#' @param ... Additional `emmeans::emtrends` arguments.
#' @return An `emmGrid` of local slopes.
#' @export
#' @examples
#' # Example 1: nitrogen slope by variety (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(51)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 50, 100, 150))
#'   d1$y <- 8 + ifelse(d1$variety == "v2", 0.06, 0.03) * d1$nitrogen +
#'     rnorm(8, 0, 0.8)[d1$block] + rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_fit(y ~ variety * nitrogen + (1 | block), d1)
#'   mixed_trend(m1, ~variety, "nitrogen")
#' }
#' # Example 2: one common nitrogen slope (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(52)
#'   d2 <- expand.grid(block = factor(1:10), nitrogen = c(0, 50, 100, 150))
#'   d2$y <- 8 + 0.04 * d2$nitrogen + rnorm(10, 0, 0.8)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.7)
#'   m2 <- mixed_fit(y ~ nitrogen + (1 | block), d2)
#'   mixed_trend(m2, ~1, "nitrogen")
#' }
#' # Example 3: longitudinal growth slope by treatment, random slopes
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(53)
#'   d3 <- expand.grid(subject = factor(1:24), time = 0:4)
#'   d3$treatment <- factor(ifelse(as.integer(d3$subject) %% 2, "a", "b"))
#'   d3$y <- 10 + ifelse(d3$treatment == "b", 0.9, 0.5) * d3$time +
#'     rnorm(24, 0, 1)[d3$subject] + rnorm(24, 0, 0.15)[d3$subject] * d3$time +
#'     rnorm(nrow(d3), 0, 0.5)
#'   m3 <- mixed_fit(y ~ treatment * time + (time | subject), d3)
#'   mixed_trend(m3, ~treatment, "time")
#' }
#' @references
#' Lenth, R. V. (2016). Least-squares means: the R package lsmeans.
#' *Journal of Statistical Software*, 69(1), 1--33.
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_trend <- function(object,specs,var,...) { .mf_need("emmeans","estimated marginal trends"); emmeans::emtrends(.mf_model(object),specs=specs,var=var,...) }

#' Estimate a mixed-model response curve
#' @param object Fitted model.
#' @param variable Quantitative variable.
#' @param values Values at which predictions are requested.
#' @param by Optional factor defining separate curves.
#' @param type Prediction scale.
#' @param ... Additional `emmeans` arguments.
#' @return A data frame suitable for publication-ready plotting.
#' @export
#' @examples
#' # Example 1: nitrogen response curve by variety (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(61)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 0.5, 1, 1.5))  # 100 kg/ha units
#'   d1$y <- 8 + 8 * d1$nitrogen - 3 * d1$nitrogen^2 +
#'     (d1$variety == "v2") * 1.5 + rnorm(8, 0, 0.8)[d1$block] +
#'     rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_fit(y ~ variety * (nitrogen + I(nitrogen^2)) + (1 | block), d1)
#'   mixed_curve(m1, "nitrogen", seq(0, 1.5, 0.25), "variety")
#' }
#' # Example 2: longitudinal mean curves by treatment (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(62)
#'   d2 <- expand.grid(subject = factor(1:24), time = 0:5)
#'   d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#'   d2$y <- 10 + 0.7 * d2$time + (d2$treatment == "b") * 0.4 * d2$time +
#'     rnorm(24, 0, 1)[d2$subject] + rnorm(nrow(d2), 0, 0.5)
#'   m2 <- mixed_fit(y ~ treatment * time + (1 | subject), d2)
#'   mixed_curve(m2, "time", seq(0, 5, 0.5), "treatment")
#' }
#' # Example 3: single pooled dose curve, no grouping factor (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(63)
#'   d3 <- expand.grid(block = factor(1:10), dose = c(0, 0.25, 0.5, 0.75, 1))
#'   d3$y <- 5 + 12 * d3$dose - 6 * d3$dose^2 +
#'     rnorm(10, 0, 0.7)[d3$block] + rnorm(nrow(d3), 0, 0.6)
#'   m3 <- mixed_fit(y ~ dose + I(dose^2) + (1 | block), d3)
#'   mixed_curve(m3, "dose", seq(0, 1, 0.1))
#' }
#' @references
#' Lenth, R. V. (2016). Least-squares means: the R package lsmeans.
#' *Journal of Statistical Software*, 69(1), 1--33.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48.
mixed_curve <- function(object,variable,values,by=NULL,type="response",...) {
  .mf_need("emmeans","mixed-model curves"); at<-stats::setNames(list(values),variable); specs<-if(is.null(by)) stats::as.formula(paste("~",.mf_bt(variable))) else stats::as.formula(paste("~",.mf_bt(variable),"|",paste(vapply(by,.mf_bt,character(1)),collapse="+"))); as.data.frame(emmeans::emmeans(.mf_model(object),specs=specs,at=at,type=type,...))
}

#' Design-aware omnibus inference for mixed models
#' @param object Fitted mixed model.
#' @param ddf Explicit inferential method. Satterthwaite and Kenward-Roger for eligible lmer and recent Gaussian glmmTMB fits; asymptotic Wald Type II/III for lme4 and glmmTMB; native nlme marginal/sequential F; backend for legacy native output.
#' @param type Type I, II or III where supported. Omit for backend and explicit nlme tests.
#' @param design_check Warn for detected experimental-unit risks, or error for detected risks and undeclared units. Passing the audit does not certify model covariance.
#' @details No automatic refitting or recoding. Type III depends on fitted contrasts. Metadata in the inference attribute records the effective method and hypothesis. Use [mixed_compare()] for eligible fixed-effect likelihood comparisons.
#' @return An ANOVA-like table.
#' @export
#' @examples
#' # Example 1: Satterthwaite tests, split-plot strata (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE)) {
#'   set.seed(71)
#'   d1 <- expand.grid(block = factor(1:6), variety = factor(c("v1", "v2", "v3")),
#'                     nitrogen = c(0, 75, 150))
#'   d1$y <- 10 + c(0, 2, 4)[d1$variety] + 0.03 * d1$nitrogen +
#'     rnorm(6, 0, 0.8)[d1$block] +
#'     rnorm(18, 0, 0.6)[interaction(d1$block, d1$variety)] +
#'     rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_fit(y ~ variety * nitrogen + (1 | block) +
#'                     (1 | block:variety), d1)
#'   mixed_anova(m1)
#' }
#' # Example 2: Kenward-Roger tests, same design type (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("pbkrtest", quietly = TRUE)) {
#'   set.seed(72)
#'   d2 <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
#'   d2$y <- 12 + c(0, 1.5, 3)[d2$trt] + rnorm(8, 0, 1.5)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.6)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   mixed_anova(m2, "Kenward-Roger")
#' }
#' # Example 3: asymptotic Wald tests for a binomial GLMM (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("car", quietly = TRUE)) {
#'   set.seed(73)
#'   d3 <- expand.grid(block = factor(1:20), trt = factor(c("a", "b", "c")))
#'   d3$dead <- rbinom(nrow(d3), 20, plogis(-1 + c(0, 0.6, 1.2)[d3$trt] +
#'                                           rnorm(20, 0, 0.5)[d3$block]))
#'   d3$alive <- 20 - d3$dead
#'   m3 <- mixed_glmm(cbind(dead, alive) ~ trt + (1 | block), d3, binomial())
#'   mixed_anova(m3, "asymptotic")
#' }
#' @references
#' Satterthwaite, F. E. (1946). An approximate distribution of estimates of
#' variance components. *Biometrics Bulletin*, 2(6), 110--114.
#'
#' Kenward, M. G. and Roger, J. H. (1997). Small sample inference for fixed
#' effects from restricted maximum likelihood. *Biometrics*, 53(3),
#' 983--997.
#'
#' Luke, S. G. (2017). Evaluating significance in linear mixed-effects
#' models in R. *Behavior Research Methods*, 49(4), 1494--1502.
mixed_anova <- function(object,ddf=c("Satterthwaite","Kenward-Roger","backend","asymptotic","nlme-marginal","nlme-sequential"),type=3,design_check=c("warn","error")) {
  type_given <- !missing(type); ddf<-match.arg(ddf); design_check<-match.arg(design_check)
  m<-.mf_model(object); eng<-.mf_engine(object)
  status <- .mf_inference_design(object,design_check)
  type <- match.arg(as.character(type),c("1","2","3","I","II","III"))
  type <- match(type,c("1","2","3","I","II","III")); if(type>3L) type<-type-3L
  X <- NULL; effective <- ddf; hypothesis <- as.character(type)
  if (ddf=="backend") {
    if (type_given) warning("Backend ANOVA does not use the supplied type; use an explicit inference method.",call.=FALSE)
    # glmmTMB single-model anova is not a documented omnibus route.
    if (eng=="glmmTMB") stop("Use ddf='asymptotic' for glmmTMB omnibus Wald tests or mixed_compare for eligible model comparisons.",call.=FALSE)
    z <- stats::anova(m); hypothesis <- "backend native (not standardized)"
  } else {
    X <- .mf_fixed_design_guard(m)
    if (ddf %in% c("nlme-marginal","nlme-sequential")) {
      if (eng!="nlme" || !inherits(m,"lme") || inherits(m,"nlme")) stop("Requested native nlme test requires an lme fit.",call.=FALSE)
      if (type_given) stop("Use the explicit nlme marginal/sequential method without type; these hypotheses are not interchangeable with generic Type II/III.",call.=FALSE)
      hypothesis <- sub("nlme-","",ddf,fixed=TRUE)
      z <- stats::anova(m,type=hypothesis); effective <- "nlme native Wald F"
    } else if (ddf %in% c("Satterthwaite","Kenward-Roger") && eng=="lme4" && inherits(m,"lmerMod")) {
      z <- stats::anova(.mf_lmer_ddf(m,ddf),type=type,ddf=ddf)
    } else if (ddf %in% c("Satterthwaite","Kenward-Roger") && eng=="glmmTMB") {
      if (type==1L) stop("glmmTMB car::Anova supports only Type II/III.",call.=FALSE)
      .mf_tmb_ddf_guard(m,ddf,"Anova")
      z <- car::Anova(m,type=type,test.statistic="F",component="cond",ddf=tolower(ddf))
    } else if (ddf=="asymptotic" && (eng=="glmmTMB" || (eng=="lme4" && inherits(m,c("lmerMod","glmerMod"))))) {
      if (type==1L) stop("Asymptotic Wald route supports only Type II/III.",call.=FALSE)
      .mf_need("car","Wald omnibus tests")
      if (eng=="glmmTMB") {
        # Older releases lack ddf but provide an asymptotic-only Anova.
        method <- utils::getS3method("Anova","glmmTMB",optional=TRUE,envir=asNamespace("car"))
        if (is.null(method)) stop("glmmTMB Anova method unavailable.",call.=FALSE)
        args <- list(mod=m,type=type,test.statistic="Chisq",component="cond")
        if ("ddf" %in% names(formals(method))) args$ddf<-"asymptotic"
        z<-do.call(car::Anova,args)
      } else z <- car::Anova(m,type=type,test.statistic="Chisq")
      effective <- "asymptotic Wald chi-square"
    } else stop("Requested omnibus inference is unavailable for this engine/class; no fallback.",call.=FALSE)
    z <- as.data.frame(z)
    if (ddf %in% c("Satterthwaite","Kenward-Roger")) {
      nms <- tolower(gsub("[^a-zA-Z]","",names(z)))
      col <- which(nms %in% c("dendf","dfden","denominatordf"))
      if (length(col)!=1L || any(!is.finite(z[[col]])|z[[col]]<=0)) stop("Requested denominator df not returned; no fallback.",call.=FALSE)
    }
    if (type==3L && !ddf %in% c("nlme-marginal","nlme-sequential"))
      attr(z,"coding_note") <- "Type III tests depend on fitted contrasts and numeric reference values; inspect coding, centering and estimability. No recoding performed."
  }
  z <- as.data.frame(z)
  attr(z,"inference") <- list(engine=eng,method=effective,hypothesis=hypothesis,component="conditional",scale="link",design_status=status,contrasts=if(is.null(X)) NULL else attr(X,"contrasts"))
  z
}

#' Fit qualitative-by-quantitative mixed response models
#' @param data Data frame.
#' @param response Response column.
#' @param quantitative Quantitative predictor.
#' @param qualitative Optional qualitative factor.
#' @param group Random-intercept grouping factor.
#' @param degree Polynomial degree when `basis="polynomial"`.
#' @param basis `linear`, `polynomial`, or `spline`.
#' @param df Degrees of freedom for natural splines.
#' @param engine Mixed-model engine.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: linear nitrogen trends by variety (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(81)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 50, 100, 150))
#'   d1$y <- 8 + ifelse(d1$variety == "v2", 0.06, 0.03) * d1$nitrogen +
#'     rnorm(8, 0, 0.8)[d1$block] + rnorm(nrow(d1), 0, 0.7)
#'   mixed_quantitative(d1, "y", "nitrogen", "variety", "block",
#'                      basis = "linear")
#' }
#' # Example 2: quadratic nitrogen curves by variety (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(82)
#'   d2 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 0.5, 1, 1.5))  # 100 kg/ha units
#'   d2$y <- 8 + 9 * d2$nitrogen - 3.5 * d2$nitrogen^2 +
#'     (d2$variety == "v2") * 1.5 + rnorm(8, 0, 0.8)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.7)
#'   mixed_quantitative(d2, "y", "nitrogen", "variety", "block", degree = 2,
#'                      basis = "polynomial")
#' }
#' # Example 3: natural-spline growth trajectory by treatment (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(83)
#'   d3 <- expand.grid(subject = factor(1:20), time = 0:5)
#'   d3$treatment <- factor(ifelse(as.integer(d3$subject) %% 2, "a", "b"))
#'   d3$y <- 10 + 2 * log1p(d3$time) + (d3$treatment == "b") * 1.5 +
#'     rnorm(20, 0, 0.8)[d3$subject] + rnorm(nrow(d3), 0, 0.5)
#'   mixed_quantitative(d3, "y", "time", "treatment", "subject",
#'                      basis = "spline", df = 3)
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Hastie, T. J. and Tibshirani, R. J. (1990). *Generalized Additive
#' Models*. Chapman and Hall, London.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48.
mixed_quantitative <- function(data,response,quantitative,qualitative=NULL,group,degree=2,basis=c("polynomial","linear","spline"),df=4,engine="lme4",...) {
  basis<-match.arg(basis); q<-.mf_bt(quantitative)
  term<-switch(basis,linear=q,polynomial=paste0("poly(",q,",",degree,",raw=TRUE)"),spline={.mf_need("splines","natural-spline quantitative mixed models"); paste0("splines::ns(",q,",df=",df,")")})
  rhs<-if(is.null(qualitative)) term else paste0(.mf_bt(qualitative)," * ",term)
  f<-stats::as.formula(paste(.mf_bt(response),"~",rhs,"+ (1|",.mf_bt(group),")")); mixed_fit(f,data,engine=engine,...)
}

#' Locate an optimum on an estimated mixed-model response curve
#' @param object Fitted model.
#' @param variable Quantitative predictor.
#' @param range Numeric search interval.
#' @param by Optional qualitative factor.
#' @param objective `max` or `min`.
#' @param n Grid resolution.
#' @param ... Additional arguments passed to `mixed_curve`.
#' @return A data frame with the grid-based optimum for each `by` group.
#' @details This is an estimand derived from a finite prediction grid, not a claim of a global mathematical optimum outside the declared range.
#' @export
#' @examples
#' # Example 1: nitrogen dose maximising yield, by variety (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(91)
#'   d1 <- expand.grid(block = factor(1:8), variety = factor(c("v1", "v2")),
#'                     nitrogen = c(0, 0.5, 1, 1.5))  # 100 kg/ha units
#'   d1$y <- 8 + 9 * d1$nitrogen - 3.5 * d1$nitrogen^2 +
#'     (d1$variety == "v2") * (1 + d1$nitrogen) +
#'     rnorm(8, 0, 0.8)[d1$block] + rnorm(nrow(d1), 0, 0.7)
#'   m1 <- mixed_quantitative(d1, "y", "nitrogen", "variety", "block",
#'                            degree = 2)
#'   mixed_optimum(m1, "nitrogen", c(0, 1.5), "variety")
#' }
#' # Example 2: dose minimising a U-shaped response, pooled (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(92)
#'   d2 <- expand.grid(block = factor(1:10), dose = c(0, 0.25, 0.5, 0.75, 1))
#'   d2$y <- 20 - 15 * d2$dose + 15 * d2$dose^2 +
#'     rnorm(10, 0, 0.7)[d2$block] + rnorm(nrow(d2), 0, 0.6)
#'   m2 <- mixed_quantitative(d2, "y", "dose", group = "block", degree = 2)
#'   mixed_optimum(m2, "dose", c(0, 1), objective = "min")
#' }
#' # Example 3: dose maximising mortality probability, by treatment
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(93)
#'   d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")),
#'                     dose = c(0, 0.5, 1, 1.5))
#'   eta <- -2 + 5 * d3$dose - 2 * d3$dose^2 +
#'     (d3$trt == "b") * 0.5 + rnorm(16, 0, 0.4)[d3$block]
#'   d3$dead <- rbinom(nrow(d3), 20, plogis(eta))
#'   d3$alive <- 20 - d3$dead
#'   m3 <- mixed_glmm(cbind(dead, alive) ~ trt * (dose + I(dose^2)) +
#'                      (1 | block), d3, binomial())
#'   mixed_optimum(m3, "dose", c(0, 1.5), "trt")
#' }
#' @references
#' Lenth, R. V. (2016). Least-squares means: the R package lsmeans.
#' *Journal of Statistical Software*, 69(1), 1--33.
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_optimum <- function(object,variable,range,by=NULL,objective=c("max","min"),n=201,...) {
  objective<-match.arg(objective); vals<-seq(range[1],range[2],length.out=n); d<-mixed_curve(object,variable,vals,by=by,...)
  ycol<-intersect(c("emmean","response","prob","rate"),names(d))[1]; if(is.na(ycol)||is.null(ycol)) stop("Could not identify the estimated-response column.",call.=FALSE)
  if(is.null(by)) {i<-if(objective=="max") which.max(d[[ycol]]) else which.min(d[[ycol]]); return(d[i,,drop=FALSE])}
  key<-interaction(d[by],drop=TRUE); idx<-split(seq_len(nrow(d)),key); do.call(rbind,lapply(idx,function(ii){j<-if(objective=="max") ii[which.max(d[[ycol]][ii])] else ii[which.min(d[[ycol]][ii])]; d[j,,drop=FALSE]}))
}
