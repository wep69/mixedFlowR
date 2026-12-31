# GLMM layer (Fase G): fitted parts are declared, never silent.
# A glmmTMB fit has up to three submodels -- conditional (cond),
# zero-inflation (zi) and dispersion (disp) -- each possibly with its
# own fixed and random terms. The wrapper records them in $parts (and
# $specification$parts) so tables, glance() and interpretation can
# name the part a number belongs to instead of presenting conditional
# coefficients as if they were the whole model.

# Latent (linear-predictor) variance support by family/link. "full"
# means a standard latent-scale variance decomposition exists
# (Nakagawa & Schielzeth 2013); "partial" means random-effect
# variances are still read and reported, but no distribution-specific
# latent variance is invented for ICC/R2-style shares.
.mf_latent_support <- function(family) {
  fam <- family$family; link <- family$link
  full <- (identical(fam, "gaussian") && identical(link, "identity")) ||
    (identical(fam, "binomial") && link %in% c("logit", "probit", "cloglog")) ||
    (fam %in% c("poisson", "nbinom1", "nbinom2", "Gamma", "gamma") &&
       identical(link, "log"))
  if (full)
    return(list(support = "full",
                note = paste0("Latent-scale variance decomposition is defined for ",
                              fam, " with ", link, " link (Nakagawa & Schielzeth 2013).")))
  list(support = "partial",
       note = paste0("Partial support: random-effect variances for family '", fam,
                     "' (", link, " link) are reported as fitted, but no ",
                     "distribution-specific latent variance is invented; ",
                     "ICC/R2-style shares need an explicit estimand for this family."))
}

.mf_glmm_parts <- function(m) {
  if (!inherits(m, "glmmTMB")) return(NULL)
  fam <- stats::family(m)
  fe <- glmmTMB::fixef(m)
  vc <- glmmTMB::VarCorr(m)
  forms <- m$modelInfo$allForm
  zi <- length(fe$zi) > 0L
  disp_terms <- names(fe$disp)
  disp_modelled <- length(disp_terms) > 1L ||
    !identical(disp_terms, "(Intercept)") || length(vc$disp) > 0L
  support <- .mf_latent_support(fam)
  list(
    family = fam$family, link = fam$link,
    conditional_formula = if (!is.null(forms$formula))
      .mf_formula_text(forms$formula) else NA_character_,
    ziformula = if (!is.null(forms$ziformula))
      .mf_formula_text(forms$ziformula) else "~0",
    dispformula = if (!is.null(forms$dispformula))
      .mf_formula_text(forms$dispformula) else "~1",
    zero_inflation = zi,
    dispersion_modelled = disp_modelled,
    random_groups = lapply(vc[intersect(c("cond", "zi", "disp"), names(vc))],
                           names),
    latent_variance_support = support$support,
    note = paste(
      if (zi) paste("Zero-inflation part fitted: conditional coefficients",
                    "describe the count/continuous component only; the zi",
                    "part models the structural-zero probability (a point",
                    "mass at zero). Report both parts.") else
        "No zero-inflation part fitted.",
      if (disp_modelled) paste("Dispersion is modelled (dispformula): there is",
                               "no single residual sigma; dispersion",
                               "coefficients are on the log-dispersion scale.") else
        "Homogeneous dispersion (single disp intercept).",
      support$note))
}

.mf_glmmtmb_only_families <- c("nbinom1", "nbinom2", "beta", "ordbeta",
                               "tweedie", "genpois", "compois",
                               "truncated_poisson", "truncated_nbinom1",
                               "truncated_nbinom2", "truncated_genpois",
                               "truncated_compois")

#' Fit a generalized linear mixed model
#'
#' @details The fitted parts are declared in `$parts`: for `glmmTMB`
#'   fits the conditional, zero-inflation and dispersion submodels
#'   (formulas, random groups, family/link) and the latent-variance
#'   support of the family. Families that only `glmmTMB` implements
#'   (negative binomial, beta, tweedie, truncated, ...) are refused
#'   with `engine = "lme4"` instead of failing inside the backend.
#'   Zero-inflation and dispersion formulas require `glmmTMB` (see
#'   [mixed_zero_inflated()]).
#' @param formula Mixed-model formula.
#' @param data Data frame.
#' @param family Family specification.
#' @param engine `lme4` or `glmmTMB`.
#' @param ... Additional backend arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: Poisson GLMM via lme4 (own simulated data)
#' library(mixedFlowR)
#' set.seed(61)
#' d1 <- expand.grid(plot = factor(1:20), trt = factor(c("a", "b")))
#' d1$count <- rpois(nrow(d1), exp(1 + 0.5 * (d1$trt == "b") +
#'                                 rnorm(20, 0, 0.4)[d1$plot]))
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_glmm(count ~ trt + (1 | plot), d1, poisson())
#' }
#' # Example 2: binomial incidence via glmmTMB, fitted parts declared
#' library(mixedFlowR)
#' set.seed(62)
#' d2 <- expand.grid(block = factor(1:12), trt = factor(c("a", "b")))
#' d2$total <- 30L
#' d2$diseased <- rbinom(nrow(d2), d2$total,
#'                       plogis(-1 + 0.8 * (d2$trt == "b") +
#'                              rnorm(12, 0, 0.5)[d2$block]))
#' d2$healthy <- d2$total - d2$diseased
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f2 <- mixed_glmm(cbind(diseased, healthy) ~ trt + (1 | block), d2,
#'                    binomial(), engine = "glmmTMB")
#'   f2$parts$latent_variance_support
#' }
#' # Example 3: negative-binomial GLMM (glmmTMB-only family)
#' library(mixedFlowR)
#' set.seed(63)
#' d3 <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b", "c")))
#' d3$count <- rnbinom(nrow(d3), mu = exp(1.2 + c(0, 0.4, 0.9)[d3$trt] +
#'                                        rnorm(24, 0, 0.3)[d3$plot]),
#'                     size = 2)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_glmm(count ~ trt + (1 | plot), d3, glmmTMB::nbinom2(),
#'              engine = "glmmTMB")
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
mixed_glmm <- function(formula,data,family,engine=c("lme4","glmmTMB"),...) {
  engine<-match.arg(engine)
  fam <- .mf_family(family)
  if (engine == "lme4" && inherits(fam, "family") &&
      fam$family %in% .mf_glmmtmb_only_families)
    stop("Family '", fam$family, "' is implemented by glmmTMB, not lme4; ",
         "use engine = \"glmmTMB\". No substitute family was fitted.",
         call. = FALSE)
  mixed_fit(formula,data,family=family,engine=engine,REML=FALSE,...)
}

#' Fit a binomial mixed model
#' @param data Data frame.
#' @param successes,failures Success and failure count columns.
#' @param fixed Fixed-effect RHS text.
#' @param group Grouping variable.
#' @param engine Backend.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: treatment incidence, block random intercept (lme4)
#' library(mixedFlowR)
#' set.seed(64)
#' d1 <- expand.grid(block = factor(1:12), trt = factor(c("a", "b")))
#' d1$total <- 40L
#' d1$diseased <- rbinom(nrow(d1), d1$total,
#'                       plogis(-1.2 + 0.9 * (d1$trt == "b") +
#'                              rnorm(12, 0, 0.5)[d1$block]))
#' d1$healthy <- d1$total - d1$diseased
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_binomial(d1, "diseased", "healthy", "trt", "block")
#' }
#' # Example 2: plot grouping and a quantitative dose covariate (glmmTMB)
#' library(mixedFlowR)
#' set.seed(65)
#' d2 <- expand.grid(plot = factor(1:30), dose = c(0, 1, 2))
#' d2$total <- 25L
#' d2$diseased <- rbinom(nrow(d2), d2$total,
#'                       plogis(-0.5 - 0.6 * d2$dose +
#'                              rnorm(30, 0, 0.4)[d2$plot]))
#' d2$healthy <- d2$total - d2$diseased
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_binomial(d2, "diseased", "healthy", "dose", "plot",
#'                  engine = "glmmTMB")
#' }
#' # Example 3: factorial fixed part, environment grouping (lme4)
#' library(mixedFlowR)
#' set.seed(66)
#' d3 <- expand.grid(env = factor(1:10), trt = factor(c("a", "b")),
#'                   cultivar = factor(c("x", "y")))
#' d3$total <- 30L
#' d3$diseased <- rbinom(nrow(d3), d3$total,
#'                       plogis(-1 + 0.7 * (d3$trt == "b") +
#'                              0.5 * (d3$cultivar == "y") +
#'                              rnorm(10, 0, 0.6)[d3$env]))
#' d3$healthy <- d3$total - d3$diseased
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_binomial(d3, "diseased", "healthy", "trt * cultivar", "env")
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
mixed_binomial <- function(data,successes,failures,fixed,group,engine="lme4",...) {
  lhs<-paste0("cbind(",.mf_bt(successes),",",.mf_bt(failures),")")
  f<-stats::as.formula(paste(lhs,"~",fixed,"+ (1|",.mf_bt(group),")")); mixed_glmm(f,data,stats::binomial(),engine=engine,...)
}

#' Fit a count mixed model
#'
#' @details Negative-binomial variants are `glmmTMB` families; asking
#'   for them with `engine = "lme4"` is a clear error, never a silent
#'   Poisson substitution. Overdispersion relative to Poisson is a
#'   modelling choice to declare, not a significance test.
#' @param formula Mixed-model formula.
#' @param data Data frame.
#' @param family One of `poisson`, `nbinom1`, or `nbinom2`.
#' @param engine Backend; negative-binomial variants use `glmmTMB`.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: Poisson counts over time, treatment by time (lme4)
#' library(mixedFlowR)
#' set.seed(67)
#' d1 <- expand.grid(plot = factor(1:20), time = 0:3,
#'                   trt = factor(c("a", "b")))
#' d1$count <- rpois(nrow(d1), exp(0.8 + 0.3 * d1$time +
#'                                 0.5 * (d1$trt == "b") +
#'                                 rnorm(20, 0, 0.4)[d1$plot]))
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_count(count ~ trt * time + (1 | plot), d1, "poisson", "lme4")
#' }
#' # Example 2: negative-binomial 2 (quadratic variance) via glmmTMB
#' library(mixedFlowR)
#' set.seed(68)
#' d2 <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b", "c")))
#' d2$count <- rnbinom(nrow(d2), mu = exp(1.1 + c(0, 0.4, 0.8)[d2$trt] +
#'                                        rnorm(24, 0, 0.3)[d2$plot]),
#'                     size = 1.5)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_count(count ~ trt + (1 | plot), d2, "nbinom2")
#' }
#' # Example 3: negative-binomial 1 with dispersion modelled by treatment
#' library(mixedFlowR)
#' set.seed(69)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' d3$count <- rnbinom(nrow(d3), mu = exp(1 + 0.6 * (d3$trt == "b") +
#'                                        rnorm(16, 0, 0.4)[d3$block]),
#'                     size = 3)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f3 <- mixed_count(count ~ trt + (1 | block), d3, "nbinom1",
#'                     dispformula = ~trt)
#'   f3$parts$dispersion_modelled
#' }
#' @references
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_count <- function(formula,data,family=c("nbinom2","nbinom1","poisson"),engine=NULL,...) {
  family<-match.arg(family)
  if (!is.null(engine) && !engine %in% c("lme4", "glmmTMB"))
    stop("engine must be \"lme4\" or \"glmmTMB\".", call. = FALSE)
  if (family != "poisson" && identical(engine, "lme4"))
    stop("Negative-binomial family '", family, "' requires engine = \"glmmTMB\"; ",
         "lme4 does not implement it and no Poisson substitute was fitted.",
         call. = FALSE)
  if(family=="poisson") {if(is.null(engine)) engine<-"lme4"; fam<-stats::poisson()}
  else {.mf_need("glmmTMB","negative-binomial GLMMs"); if(is.null(engine)) engine<-"glmmTMB"; fam<-if(family=="nbinom2") glmmTMB::nbinom2() else glmmTMB::nbinom1()}
  mixed_glmm(formula,data,fam,engine=engine,...)
}

#' Fit a beta mixed model
#'
#' @details The response must lie strictly inside `(0, 1)`; boundary
#'   values are refused rather than squeezed, because squeezing
#'   changes the estimand. Use an ordered-beta or zero/one-inflated
#'   model (via `glmmTMB` directly) when exact 0/1 values are real.
#'   Beta is a partial-support family for latent variance shares
#'   (declared in `$parts`).
#' @param formula Mixed-model formula for a response strictly inside `(0,1)`.
#' @param data Data frame.
#' @param link Link function: `logit`, `probit`, `cloglog` or `cauchit`.
#' @param ... Additional `glmmTMB` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: disease severity proportion in (0, 1), logit link
#' library(mixedFlowR)
#' set.seed(70)
#' d1 <- expand.grid(block = factor(1:14), trt = factor(c("a", "b")))
#' mu1 <- plogis(-0.8 + 0.9 * (d1$trt == "b") + rnorm(14, 0, 0.4)[d1$block])
#' d1$severity <- rbeta(nrow(d1), mu1 * 12, (1 - mu1) * 12)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_beta(severity ~ trt + (1 | block), d1)
#' }
#' # Example 2: ground cover with a dose covariate, probit link
#' library(mixedFlowR)
#' set.seed(71)
#' d2 <- expand.grid(plot = factor(1:30), dose = c(0, 1, 2))
#' mu2 <- pnorm(-0.4 + 0.5 * d2$dose + rnorm(30, 0, 0.3)[d2$plot])
#' d2$cover <- rbeta(nrow(d2), mu2 * 15, (1 - mu2) * 15)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_beta(cover ~ dose + (1 | plot), d2, "probit")
#' }
#' # Example 3: precision (dispersion) modelled by treatment
#' library(mixedFlowR)
#' set.seed(72)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' mu3 <- plogis(-0.5 + 0.7 * (d3$trt == "b") + rnorm(16, 0, 0.4)[d3$block])
#' phi3 <- ifelse(d3$trt == "b", 6, 20)
#' d3$severity <- rbeta(nrow(d3), mu3 * phi3, (1 - mu3) * phi3)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f3 <- mixed_beta(severity ~ trt + (1 | block), d3,
#'                    dispformula = ~trt)
#'   f3$parts$note
#' }
#' @references
#' Ferrari, S. and Cribari-Neto, F. (2004). Beta regression for
#' modelling rates and proportions. *Journal of Applied Statistics*,
#' 31(7), 799--815. \doi{10.1080/00949650412331287861}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
mixed_beta <- function(formula,data,link="logit",...) {
  if (!link %in% c("logit", "probit", "cloglog", "cauchit"))
    stop("Beta link must be one of \"logit\", \"probit\", \"cloglog\", ",
         "\"cauchit\"; got \"", link, "\".", call. = FALSE)
  .mf_need("glmmTMB","beta mixed models"); y<-stats::model.response(stats::model.frame(stats::as.formula(call("~", formula[[2L]], 1), env=environment(formula)),data=data,na.action=stats::na.pass))
  if(any(y<=0|y>=1,na.rm=TRUE)) stop("Beta mixed models require responses strictly between 0 and 1; use an appropriate boundary model instead of silently squeezing data.",call.=FALSE)
  mixed_fit(formula,data,family=glmmTMB::beta_family(link=link),engine="glmmTMB",REML=FALSE,...)
}

#' Fit a zero-inflated or hurdle-style mixed model
#'
#' @details The zero-inflation part models the structural-zero
#'   probability (a point mass at zero); conditional coefficients
#'   describe the remaining component only, so both parts must be
#'   reported (`tidy()` and `mixed_table()` carry a `part` column).
#'   A hurdle model is a truncated family (e.g.
#'   `glmmTMB::truncated_nbinom2()`) plus a zero-inflation formula.
#'   `ziformula = ~0` is refused: that is not a zero-inflated model.
#'   Dispersion can be modelled with `dispformula`, including random
#'   terms; then there is no single residual sigma (declared in
#'   `$parts`).
#' @param formula Conditional mixed-model formula.
#' @param data Data frame.
#' @param family `glmmTMB` family object; defaults to negative-binomial 2.
#' @param ziformula Formula for structural-zero probability.
#' @param dispformula Formula for dispersion.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: constant structural-zero probability, NB2 counts
#' library(mixedFlowR)
#' set.seed(73)
#' d1 <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b")))
#' mu1 <- exp(1.3 + 0.5 * (d1$trt == "b") + rnorm(24, 0, 0.3)[d1$plot])
#' d1$count <- ifelse(runif(nrow(d1)) < 0.3, 0L,
#'                    rnbinom(nrow(d1), mu = mu1, size = 2))
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f1 <- mixed_zero_inflated(count ~ trt + (1 | plot), d1, ziformula = ~1)
#'   tidy(f1)
#' }
#' # Example 2: treatment-dependent zero inflation, Poisson component
#' library(mixedFlowR)
#' set.seed(74)
#' d2 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' pz2 <- ifelse(d2$trt == "b", 0.1, 0.45)
#' d2$count <- ifelse(runif(nrow(d2)) < pz2, 0L,
#'                    rpois(nrow(d2), exp(1.1 + rnorm(16, 0, 0.3)[d2$block])))
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   mixed_zero_inflated(count ~ trt + (1 | block), d2,
#'                       family = poisson(), ziformula = ~trt)
#' }
#' # Example 3: hurdle model (truncated NB2) with modelled dispersion
#' library(mixedFlowR)
#' set.seed(75)
#' d3 <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b")))
#' mu3 <- exp(1.2 + 0.4 * (d3$trt == "b") + rnorm(24, 0, 0.3)[d3$plot])
#' pos3 <- rnbinom(nrow(d3), mu = mu3, size = 2)
#' d3$count <- ifelse(runif(nrow(d3)) < 0.35, 0L, pmax(pos3, 1L))
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f3 <- mixed_zero_inflated(count ~ trt + (1 | plot), d3,
#'                             family = glmmTMB::truncated_nbinom2(),
#'                             ziformula = ~trt, dispformula = ~trt)
#'   f3$parts$zero_inflation
#' }
#' @references
#' Lambert, D. (1992). Zero-inflated Poisson regression, with an
#' application to defects in manufacturing. *Technometrics*, 34(1),
#' 1--14. \doi{10.1080/00401706.1992.10485228}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
mixed_zero_inflated <- function(formula,data,family=NULL,ziformula=~1,dispformula=~1,...) {
  if (!inherits(ziformula, "formula") || length(ziformula) != 2L)
    stop("ziformula must be a one-sided formula (for example ~1 or ~treatment).",
         call. = FALSE)
  if (isTRUE(all.equal(ziformula[[2L]], 0)))
    stop("ziformula = ~0 fits no zero-inflation part; use mixed_count()/mixed_glmm() ",
         "for a plain GLMM, or a truncated family plus a ziformula for a hurdle model.",
         call. = FALSE)
  if (!inherits(dispformula, "formula") || length(dispformula) != 2L)
    stop("dispformula must be a one-sided formula (for example ~1 or ~treatment).",
         call. = FALSE)
  .mf_need("glmmTMB","zero-inflated mixed models"); if(is.null(family)) family<-glmmTMB::nbinom2()
  mixed_fit(formula,data,family=family,engine="glmmTMB",ziformula=ziformula,dispformula=dispformula,REML=FALSE,...)
}
