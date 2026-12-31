.mf_boot_fun <- function(statistic=c("fixed","variance")) {
  statistic<-match.arg(statistic)
  if(statistic=="fixed") return(function(x) lme4::fixef(x))
  function(x) {v<-as.data.frame(lme4::VarCorr(x)); keep<-is.na(v$var2) & v$grp!="Residual"; out<-stats::setNames(v$sdcor[keep],paste(v$grp[keep],v$var1[keep],"sd",sep=":")); if(any(v$grp=="Residual")) out<-c(out,residual_sd=stats::sigma(x)); out}
}

#' Bootstrap inference for mixed models
#' @param object Fitted supported mixed model or wrapped fit.
#' @param statistic `fixed` (conditional coefficients), `variance` (legacy SDs),
#'   `covariance` (variance, SD, covariance and correlation), `vpc`, `icc`,
#'   `emmeans`, `contrast`, `probability`, `blup` (prediction-error bootstrap) or
#'   `letter_stability` (pairwise rejection frequencies).
#' @param B Number of bootstrap replicates.
#' @param method `parametric`, or `wild` (native wild cluster bootstrap
#'   for fixed effects of a Gaussian LMM; requires `cluster`).
#' @param interval `percentile` (default, unchanged), `transformed`
#'   (pivotal on log/logit/atanh scale for bounded estimands, identity
#'   declared otherwise), `t` (transformed percentile widened by
#'   qt/qnorm with df = smallest grouping levels - 1), or `BCa`
#'   (legacy confintROB route).
#' @param level Confidence level.
#' @param cluster Cluster variable name or vector; required for
#'   `method = "wild"`, where whole clusters share one weight (Webb
#'   six-point weights when fewer than 10 clusters, Rademacher
#'   otherwise).
#' @param seed Reproducible seed.
#' @param ... Legacy confintROB arguments or audited `parallel='no'`, `ncpus=1`,
#'   or `parallel='snow'`, `ncpus>=2` (installed lme4 route).
#' @param specs,by Explicit EMM specifications and by variables.
#' @param contrast_method Explicit emmeans contrast method or named coefficient list.
#' @param emm_args Named reference-grid arguments; see vignette.
#' @param scale Link or response scale. Response contrasts are differences of
#'   back-transformed EMMs, not back-transformed link contrasts.
#' @param factors,adjust,alpha,ddf,test_scale Explicit factorial settings for letter stability.
#' @param shared_groups Explicit random-intercept groups shared by a pair for ICC.
#' @param min_valid Minimum valid fraction for percentile intervals (at least 20 draws).
#' @param design_check Warn or error on absent design declaration; unresolved risks always stop.
#' @return A `mixedflow_boot` object with estimates, draws, intervals and a per-replicate
#'   ledger for the audited parametric route; native output only for legacy confintROB.
#'   Audited objects also carry `ci_info` (transform kind, method actually
#'   used per estimand, boundary fallback and boundary proportion, Monte
#'   Carlo SE per endpoint), `group_levels`, `min_levels` and
#'   `few_blocks` (smallest grouping factor below 8 levels): with few
#'   blocks percentile intervals for variance/ICC undercover at nominal
#'   level, so the flag travels with the object into print, tidy/glance
#'   and tables instead of labelling the interval plain "95%".
#'   Failed and singular replicates are counted in the ledger with the
#'   requested B as denominator, never discarded silently.
#' @export
#' @examples
#' # Example 1: fixed-effect parametric bootstrap (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(21)
#'   d1 <- expand.grid(subject = factor(1:10), time = 0:3)
#'   d1$y <- 5 + 0.4 * d1$time + rnorm(10, 0, 1)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.4)
#'   m1 <- mixed_fit(y ~ time + (1 | subject), d1)
#'   print(suppressWarnings(mixed_boot(m1, "fixed", B = 25, seed = 1)))
#' }
#' # Example 2: variance with few blocks, transformed interval + flag
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(22)
#'   d2 <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
#'   d2$y <- 10 + 2 * (d2$trt == "b") + rnorm(6, 0, 1.5)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.5)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   b2 <- suppressWarnings(mixed_boot(m2, "variance", B = 49, seed = 2,
#'                                     interval = "transformed"))
#'   b2$few_blocks; b2$ci_info
#' }
#' # Example 3: wild cluster bootstrap for fixed effects (Webb weights)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(23)
#'   d3 <- expand.grid(block = factor(1:8), trt = factor(c("a", "b")))
#'   d3$y <- 10 + 2 * (d3$trt == "b") + rnorm(8, 0, 1)[d3$block] +
#'     rnorm(nrow(d3), 0, 0.5)
#'   m3 <- mixed_fit(y ~ trt + (1 | block), d3)
#'   b3 <- suppressWarnings(mixed_boot(m3, "fixed", B = 49, seed = 3,
#'                                     method = "wild", cluster = "block"))
#'   b3$wild; b3$confint
#' }
#' @references
#' Davison, A. C. and Hinkley, D. V. (1997). *Bootstrap Methods and
#' Their Application*. Cambridge University Press.
#'
#' Efron, B. and Tibshirani, R. J. (1993). *An Introduction to the
#' Bootstrap*. Chapman and Hall, New York.
#'
#' Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2008).
#' Bootstrap-based improvements for inference with clustered errors.
#' *Review of Economics and Statistics*, 90(3), 414--427.
#' \doi{10.1162/rest.90.3.414}
#'
#' Webb, M. D. (2023). Reworking wild bootstrap based inference for
#' clustered errors. *Canadian Journal of Economics*, 56(3), 839--858.
#' \doi{10.1111/caje.12661}
#'
#' MacKinnon, J. G. and Webb, M. D. (2018). The wild bootstrap for
#' few (treated) clusters. *Econometrics Journal*, 21(2), 114--135.
#' \doi{10.1111/ectj.12107}
mixed_boot <- function(object,statistic=c("fixed","variance","covariance","vpc","icc","emmeans","contrast","probability","blup","letter_stability"),B=999,method=c("parametric","wild"),interval=c("percentile","BCa","transformed","t"),level=.95,cluster=NULL,seed=123,...,
                       specs=NULL,by=NULL,contrast_method=NULL,emm_args=list(),scale=c("link","response"),shared_groups=NULL,min_valid=.95,design_check=c("warn","error"),
                       factors=NULL,adjust="tukey",alpha=.05,ddf="auto",test_scale=c("link","response")) {
  statistic<-match.arg(statistic); method<-match.arg(method); interval<-match.arg(interval)
  scale<-match.arg(scale); design_check<-match.arg(design_check)
  B<-.mf_boot_integer(B,"B"); seed<-.mf_boot_integer(seed,"seed",0); .mf_probability_level(level); .mf_probability_level(min_valid)
  m<-.mf_model(object); eng<-.mf_engine(object); dots<-list(...)
  if(statistic!="letter_stability" && (!is.null(factors)||!missing(adjust)||!missing(alpha)||!missing(ddf)||!missing(test_scale))) stop("Factorial arguments require letter_stability.",call.=FALSE)
  test_scale<-match.arg(test_scale)
  if(interval=="BCa" || eng=="robustlmm") {
    if(statistic!="fixed"||!is.null(specs)||!is.null(by)||!is.null(contrast_method)||length(emm_args)||scale!="link"||!is.null(shared_groups))
      stop("Legacy confintROB route is restricted to fixed coefficients; audited nonparametric estimands are not available.",call.=FALSE)
    status<-.mf_inference_design(object,design_check)
    if(status %in% c("replication_risk","analysis_units_unverified","stratum_unverified")) stop("Bootstrap withheld for unresolved design risk.",call.=FALSE)
    .mf_need_version("confintROB","1.2","wild or BCa mixed-model bootstrap intervals"); .mf_need("withr","local reproducible RNG")
    if(!inherits(m,c("lmerMod","rlmerMod"))) stop("confintROB route requires a Gaussian lmer or rlmer model.",call.=FALSE)
    .mf_need("lme4","fixed parameter names")
    dat <- .mf_fit_sample(object)
    cl <- if(is.null(cluster)) NULL else {
      if(!isTRUE(dat$verified)) stop("Cluster IDs require verified rows.",call.=FALSE)
      .mf_cluster_ids(object,cluster,dat$ids)
    }
    warning("Legacy confintROB route: per-replicate status and resampling hierarchy are not certified; review native output locally.",call.=FALSE)
    if(!is.null(cl)) {
      groups <- lme4::getME(m,"flist")
      if(!length(groups)||any(vapply(groups,function(g) any(vapply(split(cl,g),function(x) length(unique(x))>1L,logical(1))),logical(1))))
        stop("Cluster would split a fitted grouping factor; independent clusters are not verified.",call.=FALSE)
      if(length(unique(cl))<5L) warning("Fewer than five candidate clusters; wild and BCa inference may be unstable.",call.=FALSE)
    }
    reserved <- c("object","parm","level","method","nsim","boot.type","clusterID","verify.saved")
    if(length(dots)&&(is.null(names(dots))||anyDuplicated(names(dots))||any(names(dots)%in%reserved))) stop("Invalid or conflicting confintROB arguments.",call.=FALSE)
    args <- c(list(object=m,parm=names(lme4::fixef(m)),level=level,method=if(interval=="BCa") "BCa" else "boot",nsim=B,boot.type=method),dots)
    if(!is.null(cl)) args$clusterID <- cl
    native<-withr::with_seed(seed,do.call(confintROB::confintROB,args))
    return(structure(list(call=match.call(),engine="confintROB",statistic=statistic,B=B,method=method,interval=interval,level=level,native=native,seed=seed,design_status=status,audit_status="legacy_unverified"),class="mixedflow_boot"))
  }
  workers <- .mf_boot_parallel(dots)
  wild <- NULL; simulate_y <- NULL
  if(method=="wild") {
    if(statistic!="fixed") stop("Wild cluster bootstrap is implemented for fixed effects only; variance/ICC estimands keep the parametric route with the few-blocks flag.",call.=FALSE)
    if(is.null(cluster)) stop("Wild cluster bootstrap requires an explicit cluster variable.",call.=FALSE)
    if(!inherits(m,"lmerMod")) stop("Wild cluster bootstrap requires a Gaussian lmer model.",call.=FALSE)
    if(!is.null(specs)||!is.null(by)||!is.null(contrast_method)||length(emm_args)||scale!="link"||!is.null(shared_groups))
      stop("Wild cluster bootstrap takes no EMM arguments.",call.=FALSE)
    ctx0 <- .mf_boot_context(object,design_check)
    cl <- .mf_cluster_ids(object,cluster,ctx0$sample$ids)
    if(anyNA(cl)) stop("Cluster IDs contain missing values.",call.=FALSE)
    lev <- unique(cl); G <- length(lev)
    if(G<3L) stop("Wild cluster bootstrap needs at least 3 clusters.",call.=FALSE)
    if(G<10L) warning("Fewer than 10 clusters: Webb six-point weights used; treat wild intervals as sensitivity, not calibration.",call.=FALSE)
    X <- ctx0$X; beta <- lme4::fixef(m)
    xb <- as.numeric(X %*% beta[colnames(X)])
    resid_m <- as.numeric(ctx0$sample$response) - xb
    idx <- match(cl,lev)
    weights <- if(G<10L) "Webb" else "Rademacher"
    simulate_y <- function(mm) {
      w <- if(weights=="Webb") sample(c(-sqrt(1.5),-1,-sqrt(0.5),sqrt(0.5),1,sqrt(1.5)),G,replace=TRUE)
           else sample(c(-1,1),G,replace=TRUE)
      xb + w[idx]*resid_m
    }
    wild <- list(clusters=G,weights=weights,
      note="marginal residuals reweighted by whole cluster; refit of the same model; percentile interval on fixed effects")
  } else if(!is.null(cluster)) stop("Parametric bootstrap preserves fitted groups; cluster resampling is not supported on this route.",call.=FALSE)
  emm_stat <- statistic %in% c("emmeans","contrast","probability")
  if(!emm_stat&&(!is.null(specs)||!is.null(by)||!is.null(contrast_method)||(length(emm_args)&&statistic!="letter_stability")||scale!="link")) stop("EMM arguments and response scale require an EMM estimand.",call.=FALSE)
  if(statistic!="contrast"&&!is.null(contrast_method)) stop("contrast_method requires statistic='contrast'.",call.=FALSE)
  if(statistic=="icc"&&is.null(shared_groups)) stop("ICC requires explicit shared_groups.",call.=FALSE)
  if(statistic!="icc"&&!is.null(shared_groups)) stop("shared_groups requires statistic='icc'.",call.=FALSE)
  if(statistic=="probability") scale <- "response"
  ctx <- .mf_boot_context(object,design_check)
  simulator <- NULL
  if(statistic=="blup") {
    if(ctx$engine!="lme4" || !.mf_iid_intercepts(ctx$model)) stop("BLUP prediction-error bootstrap requires iid Gaussian random intercepts in lme4.",call.=FALSE)
    fn <- .mf_boot_blup_values; simulator <- .mf_boot_blup_simulate
  } else if(statistic=="letter_stability") {
    if(!identical(ctx$design_status,"declared_not_model_certified")) stop("Letter stability requires verified declared experimental units and strata.",call.=FALSE)
    if(is.null(factors)) stop("Declare factors for letter stability.",call.=FALSE)
    fn <- .mf_boot_stability_fn(object,factors,adjust,alpha,ddf,test_scale,emm_args,level)
  } else fn <- .mf_boot_extract(statistic,scale,specs,by,contrast_method,emm_args,shared_groups)
  b <- .mf_boot_run(ctx,fn,B,level,seed,min_valid,workers,simulator,decision=statistic=="letter_stability",interval=interval,statistic=statistic,simulate_y=simulate_y)
  if(statistic=="letter_stability") b$stability <- .mf_boot_stability_summary(b)
  if(isTRUE(b$few_blocks)) warning("Few blocks (smallest grouping factor has ",b$min_levels,
    " levels < 8): nominal ",round(100*level),"% bootstrap intervals for variance/ICC can undercover; ",
    "the few_blocks flag travels with this object -- prefer interval='transformed' or 't' and report the flag.",call.=FALSE)
  if(!is.null(wild)) {
    wild$sign_stability <- colMeans(sign(b$t)==sign(rep(b$t0,each=nrow(b$t))),na.rm=TRUE)
    b$wild <- wild
  }
  scope <- switch(statistic,blup="pointwise prediction error; new latent effects simulated jointly with responses; unconditional model-based coverage, not conditional on the observed group effect",letter_stability="pairwise adjusted rejection frequencies under fitted model; not equivalence, error control or literal letter frequencies", "pointwise; new random effects simulated; no future-observation interval")
  structure(c(list(call=match.call(),engine=eng,statistic=statistic,B=B,method=method,interval=if(statistic=="blup") "prediction-error" else if(statistic=="letter_stability") "none" else interval,level=level,seed=seed,
    scale=if(emm_stat||statistic=="fixed") scale else if(statistic=="blup") "linear predictor" else if(statistic=="letter_stability") "binary decision" else "native covariance scale",design_status=ctx$design_status,
    scope=scope,specs=specs,by=by,contrast_method=contrast_method,
    emm_args=emm_args,shared_groups=shared_groups,min_valid=min_valid,provenance=.mf_provenance(m,eng),analysis_ids=ctx$sample$ids,
    factors=factors,adjust=if(statistic=="letter_stability") adjust else NULL,alpha=if(statistic=="letter_stability") alpha else NULL,ddf=if(statistic=="letter_stability") ddf else NULL,test_scale=if(statistic=="letter_stability") test_scale else NULL,
    original_status=ctx$original_status,native=NULL),b),class="mixedflow_boot")
}

#' Bootstrap fixed effects
#' @param object Fitted mixed model.
#' @param ... Arguments passed to `mixed_boot` (including
#'   `interval = "transformed"`/`"t"` and `method = "wild"` with
#'   `cluster`).
#' @return A `mixedflow_boot` with ledger, `ci_info` and few-blocks flag.
#' @export
#' @examples
#' # Example 1: parametric percentile (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(31); d1 <- expand.grid(subject = factor(1:12), time = 0:3)
#'   d1$y <- 5 + 0.4*d1$time + rnorm(12,0,1)[d1$subject] + rnorm(nrow(d1),0,0.4)
#'   print(suppressWarnings(mixed_boot_fixed(
#'     mixed_fit(y ~ time + (1|subject), d1), B = 49, seed = 1)))
#' }
#' # Example 2: t-widened interval with few blocks (flag travels)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(32); d2 <- expand.grid(block = factor(1:6), trt = factor(c("a","b")))
#'   d2$y <- 10 + 2*(d2$trt=="b") + rnorm(6,0,1.5)[d2$block] + rnorm(nrow(d2),0,0.5)
#'   b2 <- suppressWarnings(mixed_boot_fixed(
#'     mixed_fit(y ~ trt + (1|block), d2), B = 49, seed = 2, interval = "t"))
#'   b2$few_blocks; b2$ci_info
#' }
#' # Example 3: wild cluster bootstrap, Webb weights (8 clusters)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(33); d3 <- expand.grid(block = factor(1:8), trt = factor(c("a","b")))
#'   d3$y <- 10 + 2*(d3$trt=="b") + rnorm(8,0,1)[d3$block] + rnorm(nrow(d3),0,0.5)
#'   b3 <- suppressWarnings(mixed_boot_fixed(
#'     mixed_fit(y ~ trt + (1|block), d3), B = 49, seed = 3,
#'     method = "wild", cluster = "block"))
#'   b3$wild$weights; b3$confint
#' }
#' @references
#' Cameron, A. C., Gelbach, J. B. and Miller, D. L. (2008).
#' Bootstrap-based improvements for inference with clustered errors.
#' *Review of Economics and Statistics*, 90(3), 414--427.
#' \doi{10.1162/rest.90.3.414}
#'
#' Webb, M. D. (2023). Reworking wild bootstrap based inference for
#' clustered errors. *Canadian Journal of Economics*, 56(3), 839--858.
#' \doi{10.1111/caje.12661}
mixed_boot_fixed <- function(object,...) mixed_boot(object,statistic="fixed",...)

#' Bootstrap variance components
#' @param object Fitted mixed model.
#' @param ... Arguments passed to `mixed_boot`; use
#'   `interval = "transformed"` (log scale) or `"t"` with few blocks.
#' @return A `mixedflow_boot` with ledger, `ci_info` (boundary
#'   proportion, MCSE per endpoint) and few-blocks flag.
#' @export
#' @examples
#' # Example 1: percentile SD intervals, 12 subjects (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(41); d1 <- expand.grid(subject = factor(1:12), time = 0:3)
#'   d1$y <- 5 + 0.4*d1$time + rnorm(12,0,1)[d1$subject] + rnorm(nrow(d1),0,0.4)
#'   print(suppressWarnings(mixed_boot_variance(
#'     mixed_fit(y ~ time + (1|subject), d1), B = 49, seed = 1)))
#' }
#' # Example 2: transformed (log) interval, only 6 blocks: flag on
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(42); d2 <- expand.grid(block = factor(1:6), trt = factor(c("a","b")))
#'   d2$y <- 10 + 2*(d2$trt=="b") + rnorm(6,0,1.5)[d2$block] + rnorm(nrow(d2),0,0.5)
#'   b2 <- suppressWarnings(mixed_boot_variance(
#'     mixed_fit(y ~ trt + (1|block), d2), B = 49, seed = 2,
#'     interval = "transformed"))
#'   b2$few_blocks; b2$ci_info; b2$confint
#' }
#' # Example 3: t-widened interval, random-slope SDs (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(43); d3 <- expand.grid(subject = factor(1:10), time = 0:4)
#'   d3$y <- 5 + 0.4*d3$time + rnorm(10,0,1)[d3$subject] +
#'     rnorm(10,0,0.2)[d3$subject]*d3$time + rnorm(nrow(d3),0,0.4)
#'   b3 <- suppressWarnings(mixed_boot_variance(
#'     mixed_fit(y ~ time + (time|subject), d3), B = 49, seed = 3,
#'     interval = "t"))
#'   b3$ci_info
#' }
#' @references
#' Davison, A. C. and Hinkley, D. V. (1997). *Bootstrap Methods and
#' Their Application*. Cambridge University Press.
#'
#' Efron, B. and Tibshirani, R. J. (1993). *An Introduction to the
#' Bootstrap*. Chapman and Hall, New York.
mixed_boot_variance <- function(object,...) mixed_boot(object,statistic="variance",...)

#' Bootstrap mean predictions from a mixed model
#' @param object Fitted supported mixed model.
#' @param newdata Prediction data.
#' @param B Number of bootstrap replicates.
#' @param level Confidence level.
#' @param re.form Random-effects prediction specification passed to `predict`.
#' @param seed Seed.
#' @param ... Audited serial or installed lme4 PSOCK bootstrap options.
#' @param scale Link or response mean.
#' @param interval `percentile` (default), `transformed` or `t`
#'   (identity scale for mean predictions, declared in `ci_info`).
#' @param min_valid Minimum valid fraction for percentile intervals.
#' @param design_check Experimental-unit audit policy.
#' @return Prediction table with pointwise percentile intervals and a bootstrap audit attribute.
#' @export
#' @examples
#' # Example 1: population mean predictions (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(51); d1 <- expand.grid(subject = factor(1:12), time = 0:3)
#'   d1$y <- 5 + 0.4*d1$time + rnorm(12,0,1)[d1$subject] + rnorm(nrow(d1),0,0.4)
#'   m1 <- mixed_fit(y ~ time + (1|subject), d1)
#'   print(suppressWarnings(mixed_boot_predict(
#'     m1, data.frame(time = c(0,3), subject = d1$subject[1]), B = 49, seed = 1)))
#' }
#' # Example 2: conditional predictions, t interval, few subjects
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(52); d2 <- expand.grid(subject = factor(1:6), time = 0:3)
#'   d2$y <- 5 + 0.4*d2$time + rnorm(6,0,1)[d2$subject] + rnorm(nrow(d2),0,0.4)
#'   m2 <- mixed_fit(y ~ time + (1|subject), d2)
#'   print(suppressWarnings(mixed_boot_predict(
#'     m2, d2[1:3,], B = 49, seed = 2, re.form = NULL, interval = "t")))
#' }
#' # Example 3: 90 percent interval, treatment by time (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(53)
#'   d3 <- expand.grid(subject = factor(1:14), time = 0:3)
#'   d3$trt <- factor(rep(c("a","b"), each = 28))
#'   d3$y <- 5 + 0.4*d3$time + (d3$trt=="b") + rnorm(14,0,1)[d3$subject] +
#'     rnorm(nrow(d3),0,0.4)
#'   m3 <- mixed_fit(y ~ trt*time + (1|subject), d3)
#'   print(suppressWarnings(mixed_boot_predict(
#'     m3, d3[1:4,], B = 49, seed = 3, level = 0.9)))
#' }
#' @references
#' Davison, A. C. and Hinkley, D. V. (1997). *Bootstrap Methods and
#' Their Application*. Cambridge University Press.
#'
#' Efron, B. and Tibshirani, R. J. (1993). *An Introduction to the
#' Bootstrap*. Chapman and Hall, New York.
mixed_boot_predict <- function(object,newdata,B=999,level=.95,re.form=NA,seed=123,...,
                               scale=c("link","response"),min_valid=.95,design_check=c("warn","error"),
                               interval=c("percentile","transformed","t")) {
  scale<-match.arg(scale); design_check<-match.arg(design_check); interval<-match.arg(interval); dots<-list(...)
  if(!is.data.frame(newdata)||!nrow(newdata)||any(c("estimate","lower","upper","valid.replicates","failed.replicates") %in% names(newdata))) stop("newdata must be nonempty with no reserved result columns.",call.=FALSE)
  workers <- .mf_boot_parallel(dots)
  ctx <- .mf_boot_context(object,design_check)
  if(ctx$engine=="glmmTMB"&&!identical(re.form,NA)) stop("glmmTMB bootstrap predictions currently require re.form=NA.",call.=FALSE)
  if(!identical(re.form,NA)) warning("Conditional predictions refer to newly simulated random effects in each replicate, not uncertainty for the same latent effect.",call.=FALSE)
  fn <- function(m) {
    v <- if(ctx$engine=="glmmTMB") stats::predict(m,newdata=newdata,re.form=re.form,type=scale,allow.new.levels=FALSE) else
      stats::predict(m,newdata=newdata,re.form=re.form,type=scale,allow.new.levels=FALSE)
    .mf_boot_vector(v,rownames(newdata))
  }
  b <- .mf_boot_run(ctx,fn,B,level,seed,min_valid,workers,statistic="predict",interval=interval)
  z <- data.frame(newdata,estimate=unname(b$t0),lower=b$confint[,1L],upper=b$confint[,2L],valid.replicates=unname(b$valid),failed.replicates=unname(b$failed),check.names=FALSE)
  attr(z,"bootstrap") <- c(list(B=B,seed=seed,level=level,scale=scale,interval=interval,design_status=ctx$design_status,
    scope=if(identical(re.form,NA)) "mean at zero random effects, not marginal over random effects or future observations" else "refitted conditional means with newly simulated random effects, not fixed latent-effect coverage"),b)
  z
}
