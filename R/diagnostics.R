#' Diagnose a mixed-model fit
#' @param object Fitted model.
#' @param simulate If TRUE and DHARMa supports the model, compute simulation-based residual diagnostics.
#' @param nsim Number of DHARMa simulations.
#' @param covariance If TRUE, request native residual covariance diagnostics for eligible nlme or sommer fits.
#' @param max_dim Maximum covariance matrix dimension for the optional diagnostics.
#' @return A `mixedflow_diagnostics` list with convergence, singularity, residual data and optional simulation diagnostics. Response residuals are aligned by observation ID when supported; otherwise `residual_status` and `residual_error` explain the unavailable result. Unknown convergence is NA.
#' @export
#' @examples
#' # Scenario 1: diagnostics for a nonlinear nlme growth fit
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   d1 <- mixed_data("growth")
#'   m1 <- mixed_growth(d1, "biomass", "time", "plant", "logistic")
#'   print(mixed_diagnose(m1))
#' }
#' # Scenario 2: random-slope singularity screen (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(41)
#'   d2 <- expand.grid(subject = factor(1:12), time = 0:4)
#'   d2$y <- 5 + 0.4 * d2$time + rnorm(12, 0, 1)[d2$subject] +
#'     rnorm(nrow(d2), 0, 0.4)
#'   m2 <- mixed_fit(y ~ time + (time | subject), d2)
#'   print(mixed_diagnose(m2))
#' }
#' # Scenario 3: simulation-based residuals for a glmmTMB count model
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE) &&
#'     requireNamespace("DHARMa", quietly = TRUE)) {
#'   set.seed(42)
#'   d3 <- expand.grid(plot = factor(1:15), trt = factor(c("a", "b")))
#'   d3$count <- rpois(nrow(d3), exp(1 + 0.5 * (d3$trt == "b") +
#'                                     rnorm(15, 0, 0.4)[d3$plot]))
#'   m3 <- mixed_count(count ~ trt + (1 | plot), d3, "poisson")
#'   x3 <- mixed_diagnose(m3, simulate = TRUE, nsim = 50)
#'   x3$converged
#'   class(x3$simulation)
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects
#' Models in S and S-PLUS*. Springer, New York.
mixed_diagnose <- function(object,simulate=FALSE,nsim=250,covariance=FALSE,max_dim=200L) {
  m<-.mf_model(object); eng<-.mf_engine(object); conv<-NA; msg<-character(); singular<-NA
  if(eng=="lme4") {singular<-lme4::isSingular(m); oi<-m@optinfo; msg<-as.character(oi$conv$lme4$messages); conv<-if(is.null(oi$conv$opt)) NA else isTRUE(oi$conv$opt == 0) && !length(msg[!grepl("boundary (singular)",msg,fixed=TRUE)])}
  if(eng=="glmmTMB") {conv<-if(is.null(m$sdr$pdHess)||is.null(m$fit$convergence)) NA else isTRUE(m$sdr$pdHess) && isTRUE(m$fit$convergence == 0); if(identical(conv,FALSE)) msg<-c("Non-positive-definite Hessian or nonzero optimizer convergence code.", as.character(m$fit$message))}
  residual_error <- NULL
  rd <- tryCatch(.mf_residual_data(object),error=function(e) {
    residual_error <<- conditionMessage(e)
    data.frame(index=integer(),observation_id=character(),fitted=numeric(),residual=numeric())
  })
  sim <- NULL; simulation_error <- NULL
  if (simulate) {
    .mf_need("DHARMa","simulation-based residual diagnostics")
    sim <- tryCatch(DHARMa::simulateResiduals(fittedModel=m,n=nsim,plot=FALSE),error=function(e) {
      simulation_error <<- conditionMessage(e); NULL
    })
    if (!is.null(simulation_error)) warning("Simulation diagnostics failed: ",simulation_error,call.=FALSE)
  }
  variance_error <- NULL
  variance <- tryCatch(.mf_tidy_varcorr(object),error=function(e) {
    variance_error <<- conditionMessage(e); data.frame()
  })
  covdiag <- if(isTRUE(covariance)) tryCatch(.mf_covariance_diagnostics(object,max_dim),error=function(e) list(status="unavailable",reason=conditionMessage(e))) else NULL
  if(eng=="sommer" && inherits(m,"mmes") && is.logical(m$convergence) && length(m$convergence)==1L) conv <- m$convergence
  pattern <- tryCatch(.mf_singularity_pattern(m),error=function(e) NA_character_)
  structure(list(engine=eng,converged=conv,convergence_messages=msg,singular=singular,singular_pattern=pattern,
    residuals=rd,residual_status=if(is.null(residual_error)) "aligned" else "unavailable",
    residual_error=residual_error,residual_type="response",simulation=sim,
    simulation_error=simulation_error,variance=variance,variance_error=variance_error,covariance=covdiag,
    fit_warnings=if(inherits(object,"mixedflow_fit")) object$warnings else NULL,
    provenance=if(inherits(object,"mixedflow_fit")) object$audit$provenance else NULL),class="mixedflow_diagnostics")
}

#' Influence diagnostics for grouped mixed models
#' @param object Fitted mixed model.
#' @param group Grouping factor for deletion diagnostics.
#' @param ... Additional `influence.ME::influence` arguments.
#' @return Native influence object when supported, otherwise a residual sensitivity screen.
#' @export
#' @examples
#' # Scenario 1: subject deletion diagnostics via influence.ME (if installed)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("influence.ME", quietly = TRUE)) {
#'   d1 <- mixed_data("longitudinal")
#'   m1 <- mixed_fit(height ~ treatment * time + (1 | subject), d1)
#'   mixed_influence(m1, "subject")
#' }
#' # Scenario 2: nlme fit, residual sensitivity screen by subject
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   d2 <- mixed_data("longitudinal")
#'   m2 <- mixed_fit(height ~ treatment * time, d2, engine = "nlme",
#'                   random = ~1 | subject)
#'   head(mixed_influence(m2, "subject"))
#' }
#' # Scenario 3: glmmTMB counts with one contaminated plot
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(401)
#'   d3 <- expand.grid(plot = factor(1:20), trt = factor(c("a", "b")))
#'   d3$count <- rpois(nrow(d3), exp(1 + 0.5 * (d3$trt == "b") +
#'                                     rnorm(20, 0, 0.4)[d3$plot]))
#'   d3$count[d3$plot == "1"] <- d3$count[d3$plot == "1"] + 25
#'   m3 <- mixed_fit(count ~ trt + (1 | plot), d3, family = poisson(),
#'                   engine = "glmmTMB")
#'   head(mixed_influence(m3, "plot"))
#' }
#' @references
#' Nieuwenhuis, R., te Grotenhuis, M. and Pelzer, B.
#' (2012). influence.ME: tools for detecting influential data in
#' mixed effects models. *The R Journal*, 4(2), 38--47.
#' \doi{10.32614/RJ-2012-011}
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_influence <- function(object,group,...) {
  eng<-.mf_engine(object); if(eng=="lme4") { .mf_need("influence.ME","mixed-model influence diagnostics"); m<-.mf_influence_ready(.mf_model(object)); return(.mf_with_attached("lme4", influence.ME::influence(m,group=group,...))) }
  mixed_robust_influence(object,cluster=group)
}

.mf_fixed_signature <- function(x) {
  m<-.mf_model(x); eng<-.mf_engine(x)
  f<-tryCatch(stats::formula(m),error=function(e) NULL); if(is.null(f)) return(NA_character_)
  if(eng=="lme4" && requireNamespace("reformulas",quietly=TRUE)) f<-reformulas::nobars(f)
  .mf_formula_text(f)
}

#' Compare mixed models with design-aware safeguards
#' @param ... Fitted models.
#' @param method `information`, `LRT`, `Kenward-Roger`, `parametric-bootstrap`, `exact-RLRT`, `covariance-information`, or `auto`.
#' @param nsim Number of simulations for parametric-bootstrap or exact-RLRT comparison.
#' @param seed Reproducible seed for simulation-based comparisons.
#' @param design_check Warn or error on experimental design risk for exact-RLRT or covariance-information.
#' @return A comparison table, likelihood-ratio ANOVA, or native exact-RLRT test with metadata.
#' @details Information comparisons require the same engine, verified analysis rows, response, family, link, weights, offsets and likelihood method. REML information comparisons require identical fixed design matrices. Fixed-effect tests currently require two strictly nested lmer models with identical random structures: ML for LRT/bootstrap and REML for Kenward-Roger. The exact-RLRT route requires one REML Gaussian lmer model with a single eligible random-intercept variance and independent homogeneous residuals. It delegates to RLRsim. Other variance-boundary tests are rejected rather than applying an unverified reference distribution. Never use this test to remove a design-required error stratum solely on the basis of P. Information criteria are descriptors, not a selection rule. The covariance-information route restricts comparisons to nlme fits with identical fixed and random specifications and provides descriptive delta AIC and BIC, not LRT P values.
#' @export
#' @examples
#' # Scenario 1: information criteria for nested ML fits (simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(51)
#'   d1 <- expand.grid(subject = factor(1:12), time = 0:3)
#'   d1$y <- 5 + 0.4 * d1$time + rnorm(12, 0, 1)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.4)
#'   a1 <- mixed_fit(y ~ 1 + (1 | subject), d1, REML = FALSE)
#'   b1 <- mixed_fit(y ~ time + (1 | subject), d1, REML = FALSE)
#'   mixed_compare(Null = a1, Time = b1)
#' }
#' # Scenario 2: fixed-effect likelihood-ratio test under ML (simulated)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(52)
#'   d2 <- expand.grid(block = factor(1:10), trt = factor(c("a", "b")))
#'   d2$y <- 10 + 2 * (d2$trt == "b") + rnorm(10, 0, 1)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.5)
#'   a2 <- mixed_fit(y ~ 1 + (1 | block), d2, REML = FALSE)
#'   b2 <- mixed_fit(y ~ trt + (1 | block), d2, REML = FALSE)
#'   mixed_compare(a2, b2, method = "LRT")
#' }
#' # Scenario 3: Kenward-Roger F test for REML fits (simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("pbkrtest", quietly = TRUE)) {
#'   set.seed(53)
#'   d3 <- expand.grid(subject = factor(1:12), time = 0:3)
#'   d3$y <- 5 + 0.4 * d3$time + rnorm(12, 0, 1)[d3$subject] +
#'     rnorm(nrow(d3), 0, 0.4)
#'   a3 <- mixed_fit(y ~ 1 + (1 | subject), d3)
#'   b3 <- mixed_fit(y ~ time + (1 | subject), d3)
#'   mixed_compare(a3, b3, method = "Kenward-Roger")
#' }
#' @references
#' Burnham, K. P. and Anderson, D. R. (2002). *Model
#' Selection and Multimodel Inference*, 2nd edition. Springer,
#' New York.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_compare <- function(...,method=c("auto","information","LRT","Kenward-Roger","parametric-bootstrap","exact-RLRT","covariance-information"),nsim=999,seed=123,design_check=c("warn","error")) {
  xs <- list(...); method <- match.arg(method)
  if(method=="exact-RLRT") {
    if(length(xs)!=1L) stop("Supply exactly one eligible REML model for exact-RLRT.",call.=FALSE)
    return(.mf_rlrt(xs[[1L]],nsim,seed,match.arg(design_check)))
  }
  if (length(xs)<2L) stop("Supply at least two fitted models.",call.=FALSE)
  if (method=="auto") method <- "information"
  rs <- .mf_comparison_guard(xs,allow_reml_fixed=method=="Kenward-Roger")
  if (method=="covariance-information") return(.mf_covariance_information(xs,rs,match.arg(design_check)))
  if (method!="information") {
    pair <- .mf_fixed_test_guard(rs)
    small <- pair$small; large <- pair$large
    if (method=="Kenward-Roger") {
      .mf_need("pbkrtest","Kenward-Roger comparison")
      if (!small$reml) stop("Kenward-Roger comparison requires explicit REML fits.",call.=FALSE)
      return(pbkrtest::KRmodcomp(large$model,small$model))
    }
    if (small$reml) stop("Fixed-effect likelihood tests require ML fits.",call.=FALSE)
    if (method=="parametric-bootstrap") {
      .mf_need("pbkrtest","parametric-bootstrap comparison")
      return(pbkrtest::PBmodcomp(large$model,small$model,nsim=nsim,seed=seed))
    }
    if (large$df-small$df != ncol(large$X)-ncol(small$X))
      stop("Parameter counts do not agree with a fixed-effect-only LRT.",call.=FALSE)
    if (large$ll < small$ll-1e-7) stop("Nested larger model has lower log likelihood; review optimization.",call.=FALSE)
    return(stats::anova(small$model,large$model,refit=FALSE))
  }
  nm <- names(xs); if (is.null(nm)) nm <- rep("",length(xs))
  nm[nm==""] <- paste0("model",which(nm==""))
  do.call(rbind,lapply(seq_along(rs),function(i) {
    r <- rs[[i]]; m <- r$model
    data.frame(model=nm[i],engine=r$engine,fixed=.mf_fixed_signature(xs[[i]]),
      npar=r$df,logLik=r$ll,AIC=stats::AIC(m),BIC=stats::BIC(m),
      likelihood=if(r$reml) "REML" else "ML", n_used=r$sample$n,
      convergence=r$convergence,singular=r$singular)
  }))
}
