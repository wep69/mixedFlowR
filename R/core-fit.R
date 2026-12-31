#' Fit a mixed model through an appropriate engine
#'
#' Provides a common entry point for `lme4`, `nlme` and `glmmTMB` while retaining the original backend object.
#' Automatic routing is conservative: Gaussian models with residual correlation/variance structures go to `nlme`;
#' zero-inflation and dispersion submodels go to `glmmTMB`; otherwise Gaussian and standard GLMM formulas go to `lme4`. Incompatible structures are rejected.
#'
#' @param formula Model formula. For `lme4`/`glmmTMB`, random effects may use `|` terms.
#' @param data Data frame.
#' @param family A base-R family object or family name.
#' @param engine One of `auto`, `lme4`, `nlme`, or `glmmTMB`.
#' @param random `nlme` random-effects formula/list when applicable.
#' @param correlation Optional `nlme` correlation structure.
#' @param weights Prior weights for lme4/glmmTMB or an nlme residual variance function/formula.
#' @param REML Logical; use REML for Gaussian `lme4`/`nlme` fits.
#' @param ziformula,dispformula `glmmTMB` zero-inflation and dispersion formulas.
#' @param ... Additional backend arguments.
#' @param design Optional named list of arguments to [mixed_design_audit()] except data and response.
#' @param design_action Warn or stop on structural risk in the declared design. Neither option certifies the fitted covariance structure.
#' @return A `mixedflow_fit` wrapper retaining the native fitted model.
#' @export
#' @examples
#' # Scenario 1: Gaussian split-plot LMM routed to lme4
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("splitplot")
#'   mixed_fit(yield ~ variety * nitrogen + (1 | block) + (1 | block:variety), d1)
#' }
#' # Scenario 2: longitudinal model with AR(1) residuals routed to nlme
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   d2 <- mixed_data("longitudinal")
#'   mixed_fit(height ~ treatment * time, d2, engine = "nlme",
#'             random = ~1 | subject,
#'             correlation = nlme::corAR1(form = ~time | subject))
#' }
#' # Scenario 3: zero-inflated counts routed to glmmTMB
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(201)
#'   d3 <- expand.grid(plot = factor(1:24), trt = factor(c("a", "b")))
#'   d3$count <- rpois(nrow(d3), exp(0.8 + 0.5 * (d3$trt == "b") +
#'                                     rnorm(24, 0, 0.4)[d3$plot])) *
#'     (runif(nrow(d3)) > 0.25)
#'   mixed_fit(count ~ trt + (1 | plot), d3, family = poisson(),
#'             engine = "glmmTMB", ziformula = ~1)
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J.,
#' Magnusson, A., Berg, C. W., Nielsen, A., Skaug, H. J.,
#' Maechler, M. and Bolker, B. M. (2017). glmmTMB balances speed
#' and flexibility among packages for zero-inflated generalized
#' linear mixed modeling. *The R Journal*, 9(2), 378--400.
#' \doi{10.32614/RJ-2017-066}
mixed_fit <- function(formula, data, family=stats::gaussian(), engine=c("auto","lme4","nlme","glmmTMB"), random=NULL,
                      correlation=NULL, weights=NULL, REML=TRUE, ziformula=~0, dispformula=~1, ..., design=NULL, design_action=c("warn","error")) {
  design_action <- match.arg(design_action)
  design_audit <- NULL
  if (!is.null(design)) {
    allowed <- setdiff(names(formals(mixed_design_audit)), c("data", "response"))
    if (!is.list(design) || is.null(names(design)) || anyDuplicated(names(design)) ||
        !all(names(design) %in% allowed)) stop("design must contain named design-audit arguments.", call.=FALSE)
    lhs <- all.vars(formula[[2L]])
    if (length(lhs)!=1L || !is.symbol(formula[[2L]])) stop("Design auditing requires a single untransformed response column.", call.=FALSE)
    design_audit <- do.call(mixed_design_audit, c(list(data=data, response=lhs), design))
    risks <- vapply(design_audit$replication_by_treatment, function(x)
      isTRUE(x$assignment_conflict) || isTRUE(x$unreplicated), logical(1))
    if (any(risks) || length(design_audit$measurement_keys$duplicate_rows) || is.null(design$randomization) ||
        length(design_audit$undeclared_treatments) ||
        (length(design_audit$repeat_axes) && is.null(design$subject))) {
      message <- paste(c("Declared design requires review.", design_audit$warnings), collapse=" ")
      if (design_action=="error") stop(message, call.=FALSE)
      warning(message, call.=FALSE)
    }
  }
  engine <- match.arg(engine); family <- .mf_family(family)
  identity_gaussian <- inherits(family, "family") &&
    identical(family$family, "gaussian") && identical(family$link, "identity")
  zi <- !isTRUE(all.equal(ziformula[[length(ziformula)]], 0))
  disp <- !isTRUE(all.equal(dispformula[[length(dispformula)]], 1))
  residual_structure <- !is.null(correlation) || !is.null(random) ||
    inherits(weights, "varFunc") || inherits(weights, "formula")
  if (engine == "auto") {
    if (residual_structure && (zi || disp))
      stop("Residual correlation/random specification and glmmTMB submodels require an explicit compatible model.", call. = FALSE)
    engine <- if (residual_structure) "nlme" else if (zi || disp) "glmmTMB" else "lme4"
  }
  if (engine != "nlme" && residual_structure)
    stop("The requested random/correlation/residual variance structure is not supported by this interface for the selected engine; specify the structure in its native formula or choose nlme.", call. = FALSE)
  if (engine != "glmmTMB" && (zi || disp))
    stop("Zero-inflation and dispersion formulas require engine='glmmTMB'.", call. = FALSE)
  if (engine == "nlme") {
    if (!identity_gaussian) stop("nlme requires a Gaussian identity-link model.", call. = FALSE)
    if (.mf_has_random_bars(formula)) stop("For nlme supply random effects in 'random', not in the fixed formula.", call. = FALSE)
    if (!is.null(weights) && !inherits(weights, c("formula", "varFunc")))
      stop("nlme residual weights must be a variance function or formula, not prior weights.", call. = FALSE)
  }

  call <- match.call()
  fit_warnings <- character()
  m <- withCallingHandlers({
  if (engine=="lme4") {
    .mf_need("lme4","mixed-model fitting")
    if (identity_gaussian) {
      m <- .mf_fit(quote(lme4::lmer),formula,data,REML=REML,weights=weights,...)
    } else {
      m <- .mf_fit(quote(lme4::glmer),formula,data,family=family,weights=weights,...)
    }
  } else if (engine=="nlme") {
    .mf_need("nlme","residual covariance/heterogeneity models")
    if (!inherits(family,"family") || !identical(family$family,"gaussian")) stop("nlme::lme is Gaussian; use glmmTMB/brms/GAMLSS for non-Gaussian responses.",call.=FALSE)
    if (is.null(random)) stop("For engine='nlme', supply the random argument explicitly.",call.=FALSE)
    m <- .mf_fit(quote(nlme::lme),formula,data,formula_arg="fixed",random=random,
                 correlation=correlation, weights=weights,
                 method=if(REML) "REML" else "ML", ...)
  } else {
    .mf_need("glmmTMB","flexible generalized mixed models")
    m <- .mf_fit(quote(glmmTMB::glmmTMB),formula,data,family=family,ziformula=ziformula,dispformula=dispformula,REML=REML,weights=weights,...)
  }
  m
  }, warning=function(w) {fit_warnings <<- c(fit_warnings, conditionMessage(w))})
  out <- .mf_wrap(m,engine,call=call,data=data,design=design_audit,warnings=unique(fit_warnings),specification=list(formula=formula,family=family,REML=if(engine=="lme4" && !identity_gaussian) FALSE else REML, random=random,correlation=correlation,weights=weights,ziformula=ziformula,dispformula=dispformula))
  sample <- out$audit$sample
  out$audit$observation_rows <- if (isTRUE(sample$verified)) sample$ids else NULL
  out$audit$n_used <- tryCatch(stats::nobs(m), error=function(e) NA_integer_)
  out$audit$design_input_rows_only <- !is.null(design_audit)
  out$audit$design_screen <- if (is.null(design_audit)) "not_declared" else "declared_not_model_certified"
  if (!is.null(design_audit)) {
    idx <- if (isTRUE(sample$verified)) match(sample$ids,rownames(data)) else NA_integer_
    if (anyNA(idx) || anyDuplicated(idx) || is.na(out$audit$n_used) || length(idx)!=out$audit$n_used) {
      msg <- "Cannot map backend analysis rows to declared units; replication is not verified."
    } else {
      used <- data[idx,,drop=FALSE]
      # Retain originally declared levels even if every observation of a level was omitted.
      for (tr in names(design$randomization)) {
        if (!is.factor(used[[tr]])) used[[tr]] <- factor(used[[tr]],levels=unique(data[[tr]]))
      }
      out$audit$analysis_design <- do.call(mixed_design_audit,c(list(data=used,response=lhs),design))
      out$audit$stratum_check <- .mf_stratum_check(m,used,out$audit$analysis_design)
      out$audit$design_input_rows_only <- FALSE
      out$audit$omitted_rows <- setdiff(rownames(data),sample$ids)
      risks <- vapply(out$audit$analysis_design$replication_by_treatment,function(x)
        isTRUE(x$assignment_conflict) || isTRUE(x$unreplicated),logical(1))
      msg <- if (any(risks) || length(out$audit$analysis_design$measurement_keys$duplicate_rows))
        "Analysis sample has replication or measurement-key risks; review experimental units." else if(any(out$audit$stratum_check$status!="group_partition_present"))
        "Required grouping partition missing or unverified; review experimental strata." else NULL
    }
    if (!is.null(msg)) {
      if (design_action=="error") stop(msg,call.=FALSE)
      warning(msg,call.=FALSE); out$warnings <- unique(c(out$warnings,msg))
    }
  }
  out
}

#' Fit a random-intercept mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect right-hand-side expression as text.
#' @param group Grouping column.
#' @param engine Backend passed to [mixed_fit()].
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Scenario 1: repeated heights with a subject random intercept
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("longitudinal")
#'   mixed_random_intercepts(d1, "height", "treatment*time", "subject")
#' }
#' # Scenario 2: field trial with a block random intercept
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d2 <- mixed_data("splitplot")
#'   mixed_random_intercepts(d2, "yield", "variety*nitrogen", "block")
#' }
#' # Scenario 3: Poisson counts with a plot random intercept
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d3 <- mixed_data("counts")
#'   mixed_random_intercepts(d3, "count", "treatment*time", "plot",
#'                           family = poisson())
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Verbeke, G. and Molenberghs, G. (2000). *Linear Mixed
#' Models for Longitudinal Data*. Springer, New York.
mixed_random_intercepts <- function(data,response,fixed,group,engine="lme4",...) {
  f <- stats::as.formula(paste(.mf_bt(response),"~",fixed,"+ (1|",.mf_bt(group),")")); mixed_fit(f,data,engine=engine,...)
}

#' Fit a random-slope mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param slope Quantitative random-slope variable.
#' @param group Grouping variable.
#' @param correlated If `FALSE`, use separate intercept and slope variance terms.
#' @param ... Additional arguments to [mixed_fit()].
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Scenario 1: correlated intercept and slope over time
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("longitudinal")
#'   mixed_random_slopes(d1, "height", "treatment*time", "time", "subject")
#' }
#' # Scenario 2: diagonal (uncorrelated) intercept/slope covariance
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d2 <- mixed_data("longitudinal")
#'   mixed_random_slopes(d2, "height", "treatment*time", "time", "subject",
#'                       correlated = FALSE)
#' }
#' # Scenario 3: Poisson growth counts with random slopes via glmmTMB
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(211)
#'   d3 <- expand.grid(subject = factor(1:30), time = 0:5)
#'   d3$count <- rpois(nrow(d3), exp(1.2 + 0.15 * d3$time +
#'                                     rnorm(30, 0, 0.4)[d3$subject] +
#'                                     rnorm(30, 0, 0.12)[d3$subject] * d3$time))
#'   mixed_random_slopes(d3, "count", "time", "time", "subject",
#'                       family = poisson(), engine = "glmmTMB")
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects
#' Models in S and S-PLUS*. Springer, New York.
#'
#' Verbeke, G. and Molenberghs, G. (2000). *Linear Mixed
#' Models for Longitudinal Data*. Springer, New York.
mixed_random_slopes <- function(data,response,fixed,slope,group,correlated=TRUE,...) {
  rt <- if(correlated) paste0("(1 + ",.mf_bt(slope)," | ",.mf_bt(group),")") else paste0("(1 | ",.mf_bt(group),") + (0 + ",.mf_bt(slope)," | ",.mf_bt(group),")")
  f<-stats::as.formula(paste(.mf_bt(response),"~",fixed,"+",rt)); mixed_fit(f,data,...)
}

#' Fit nested random effects
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param groups Character vector ordered from outer to inner grouping factor.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Scenario 1: whole plots nested in blocks (split-plot strata)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("splitplot")
#'   d1$wp <- interaction(d1$block, d1$variety)
#'   mixed_nested(d1, "yield", "variety*nitrogen", c("block", "wp"))
#' }
#' # Scenario 2: three simulated nesting levels, site / block / plot
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(221)
#'   d2 <- expand.grid(site = factor(1:4), block = factor(1:3),
#'                     plot = factor(1:2), trt = factor(c("a", "b")))
#'   d2$y <- 10 + 2 * (d2$trt == "b") + rnorm(4, 0, 1.5)[d2$site] +
#'     rnorm(nrow(d2), 0, 1)
#'   mixed_nested(d2, "y", "trt", c("site", "block", "plot"))
#' }
#' # Scenario 3: unbalanced nested design with a quantitative covariate
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(222)
#'   d3 <- expand.grid(farm = factor(1:6), field = factor(1:3),
#'                     dose = c(0, 50, 100))
#'   d3$y <- 30 + 0.08 * d3$dose + rnorm(6, 0, 2)[d3$farm] +
#'     rnorm(nrow(d3), 0, 1.5)
#'   d3 <- d3[-c(3, 17, 40), ]
#'   mixed_nested(d3, "y", "dose", c("farm", "field"))
#' }
#' @references
#' Searle, S. R., Casella, G. and McCulloch, C. E. (1992).
#' *Variance Components*. Wiley, New York.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_nested <- function(data,response,fixed,groups,...) {
  if(!length(groups)) stop("groups must contain at least one grouping factor.",call.=FALSE)
  term<-paste0("(1|",paste(vapply(groups,.mf_bt,character(1)),collapse="/"),")")
  f<-stats::as.formula(paste(.mf_bt(response),"~",fixed,"+",term)); mixed_fit(f,data,...)
}

#' Fit crossed random effects
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param groups Character vector of crossed grouping factors.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Scenario 1: genotype and environment crossed in a MET
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("met")
#'   mixed_crossed(d1, "yield", "1", c("genotype", "environment"))
#' }
#' # Scenario 2: simulated raters crossed with items
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(231)
#'   d2 <- expand.grid(rater = factor(1:8), item = factor(1:10))
#'   d2$score <- 5 + rnorm(8, 0, 0.8)[d2$rater] + rnorm(10, 0, 1.2)[d2$item] +
#'     rnorm(nrow(d2), 0, 0.7)
#'   mixed_crossed(d2, "score", "1", c("rater", "item"))
#' }
#' # Scenario 3: three crossed sources, genotype / environment / year
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(232)
#'   d3 <- expand.grid(genotype = factor(1:6), environment = factor(1:4),
#'                     year = factor(1:3), rep = 1:2)
#'   d3$yield <- 45 + rnorm(6, 0, 3)[d3$genotype] +
#'     rnorm(4, 0, 4)[d3$environment] + rnorm(3, 0, 2)[d3$year] +
#'     rnorm(nrow(d3), 0, 2)
#'   mixed_crossed(d3, "yield", "1", c("genotype", "environment", "year"))
#' }
#' @references
#' Searle, S. R., Casella, G. and McCulloch, C. E. (1992).
#' *Variance Components*. Wiley, New York.
#'
#' Cullis, B. R., Smith, A. B. and Coombes, N. E. (2006). On
#' the design of early generation variety trials with correlated
#' data. *Journal of Agricultural, Biological, and Environmental
#' Statistics*, 11(4), 381--393. \doi{10.1198/108571106X154443}
mixed_crossed <- function(data,response,fixed,groups,...) {
  terms<-paste0("(1|",vapply(groups,.mf_bt,character(1)),")",collapse=" + ")
  f<-stats::as.formula(paste(.mf_bt(response),"~",fixed,"+",terms)); mixed_fit(f,data,...)
}

#' Extract conditional random-effect predictions (BLUPs/modes)
#' @param object Fitted object or `mixedflow_fit`.
#' @param group Optional grouping component.
#' @param format Native output (default) or a long table with conditional uncertainty.
#' @param level Pointwise conditional interval level for table output.
#' @param design_check Warn or error on design risk in table output.
#' @return Backend-specific random-effect table/list or a standardized conditional prediction table.
#' @details Table output uses the native lme4/glmmTMB conditional standard
#' deviations. Under Gaussian identity the prediction is an empirical BLUP
#' (conditional mean); in a GLMM it is a conditional mode on the link scale,
#' not a strict BLUP, and the `prediction` column says so. `pev` is the
#' plug-in conditional prediction-error variance, `reliability` is
#' `1 - pev/term.variance` and `accuracy` its square root (a generalized-h2
#' analogue only when the level is the selection unit; name the definition).
#' Shrinkage is partial pooling toward zero: the variance of the predictions
#' is smaller than the term variance and overlapping pointwise intervals do
#' not separate neighbouring levels. Pointwise normal plug-in intervals do
#' not include all parameter-estimation uncertainty.
#' @export
#' @examples
#' # Scenario 1: Gaussian BLUPs with PEV/reliability (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(11)
#'   d1 <- expand.grid(block = factor(1:6), trt = factor(c("a", "b", "c")))
#'   d1$y <- 10 + c(0, 2, 4)[d1$trt] + rnorm(6, 0, 1.5)[d1$block] +
#'     rnorm(nrow(d1), 0, 1)
#'   f1 <- mixed_fit(y ~ trt + (1 | block), d1)
#'   head(mixed_blup(f1, format = "table"))
#' }
#' # Scenario 2: random slopes, selected grouping factor (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(12)
#'   d2 <- expand.grid(subject = factor(1:15), time = 0:4)
#'   d2$y <- 5 + 0.5 * d2$time + rnorm(15, 0, 1)[d2$subject] +
#'     rnorm(15, 0, 0.2)[d2$subject] * d2$time + rnorm(nrow(d2), 0, 0.5)
#'   f2 <- mixed_fit(y ~ time + (time | subject), d2)
#'   head(mixed_blup(f2, "subject", format = "table"))
#' }
#' # Scenario 3: GLMM conditional modes, not strict BLUPs (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(13)
#'   d3 <- expand.grid(plot = factor(1:20), trt = factor(c("a", "b")))
#'   d3$count <- rpois(nrow(d3), exp(1 + 0.5 * (d3$trt == "b") +
#'                                     rnorm(20, 0, 0.4)[d3$plot]))
#'   f3 <- mixed_glmm(count ~ trt + (1 | plot), d3, family = poisson(),
#'                    engine = "glmmTMB")
#'   head(mixed_blup(f3, format = "table"))
#' }
#' @references
#' Robinson, G. K. (1991). That BLUP is a good thing: the
#' estimation of random effects. *Statistical Science*, 6(1),
#' 15--32. \doi{10.1214/ss/1177011926}
#'
#' Cullis, B. R., Smith, A. B. and Coombes, N. E. (2006). On
#' the design of early generation variety trials with correlated
#' data. *Journal of Agricultural, Biological, and Environmental
#' Statistics*, 11(4), 381--393. \doi{10.1198/108571106X154443}
mixed_blup <- function(object,group=NULL,format=c("native","table"),level=.95,design_check=c("warn","error")) {
  format <- match.arg(format)
  if(format=="table") return(.mf_blup_report(object,group,level,match.arg(design_check)))
  eng<-.mf_engine(object); m<-.mf_model(object)
  if(eng%in%c("lme4","robustlmm")){x<-lme4::ranef(m,condVar=TRUE); if(is.null(group)) x else x[[group]]}
  else if(eng=="nlme"){x<-nlme::ranef(m); x}
  else if(eng=="glmmTMB"){x<-glmmTMB::ranef(m)$cond; if(is.null(group)) x else x[[group]]}
  else if(eng=="brms"){x<-brms::ranef(m,summary=TRUE); if(is.null(group)) x else x[[group]]}
  else stop("BLUP/random-effect extraction is unavailable for this engine.",call.=FALSE)
}
