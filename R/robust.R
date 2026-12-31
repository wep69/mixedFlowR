#' Fit a robust linear mixed model
#' @param formula Mixed-model formula.
#' @param data Data frame.
#' @param ... Additional `robustlmm::rlmer` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: robust random-intercept fit, clean data (own data) (requires robustlmm; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(171)
#' d1 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#' d1$y <- 10 + 0.5 * d1$time + (d1$treatment == "b") +
#'   rnorm(24, 0, 0.8)[d1$subject] + rnorm(nrow(d1), 0, 0.6)
#' mixed_robust(y ~ treatment * time + (1 | subject), d1)
#' }
#' # Example 2: robust random-slope fit (own simulated data) (requires robustlmm; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(172)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:4)
#' d2$y <- 10 + 0.6 * d2$time + rnorm(24, 0, 1)[d2$subject] +
#'   rnorm(24, 0, 0.2)[d2$subject] * d2$time + rnorm(nrow(d2), 0, 0.5)
#' mixed_robust(y ~ time + (time | subject), d2)
#' }
#' # Example 3: one grossly contaminated observation (own data) (requires robustlmm; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(173)
#' d3 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d3$y <- 10 + 0.5 * d3$time + rnorm(24, 0, 0.8)[d3$subject] +
#'   rnorm(nrow(d3), 0, 0.6)
#' d3$y[1] <- d3$y[1] + 30
#' mixed_robust(y ~ time + (1 | subject), d3)
#' }
#' @references
#' Koller, M. (2016). robustlmm: an R package for robust estimation
#' of linear mixed-effects models. *Journal of Statistical Software*,
#' 75(6), 1--24.
#'
#' Huber, P. J. and Ronchetti, E. M. (2009). *Robust Statistics*,
#' 2nd edition. Wiley, Hoboken.
mixed_robust <- function(formula,data,...) {
  .mf_need("robustlmm","robust linear mixed models"); fit<-.mf_fit(quote(robustlmm::rlmer),formula,data,...)
  .mf_wrap(fit,"robustlmm",match.call(),data,specification=list(estimation="robust"))
}

#' Screen influence in a robust mixed-model fit
#' @param object Robust or classical fitted model.
#' @param cluster Optional cluster column name.
#' @return Observation-level residual scores, or cluster summaries.
#' @export
#' @examples
#' # Example 1: observation screen flags the planted outlier (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(82)
#'   d1 <- expand.grid(subject = factor(1:20), time = 0:3)
#'   d1$y <- 10 + 0.5 * d1$time + rnorm(20, 0, 1)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.6)
#'   d1$y[3] <- d1$y[3] + 8
#'   m1 <- mixed_fit(y ~ time + (1 | subject), d1)
#'   head(mixed_robust_influence(m1))
#' }
#' # Example 2: cluster screen summarises by subject (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(182)
#'   d2 <- expand.grid(subject = factor(1:16), time = 0:3)
#'   d2$y <- 10 + 0.5 * d2$time + rnorm(16, 0, 1)[d2$subject] +
#'     rnorm(nrow(d2), 0, 0.6)
#'   d2$y[d2$subject == "5"] <- d2$y[d2$subject == "5"] + 6
#'   m2 <- mixed_fit(y ~ time + (1 | subject), d2)
#'   mixed_robust_influence(m2, "subject")
#' }
#' # Example 3: screen after a blocked variety trial (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(183)
#'   d3 <- expand.grid(block = factor(1:10), variety = factor(c("v1", "v2", "v3")))
#'   d3$y <- 10 + c(0, 2, 4)[d3$variety] + rnorm(10, 0, 0.8)[d3$block] +
#'     rnorm(nrow(d3), 0, 0.7)
#'   m3 <- mixed_fit(y ~ variety + (1 | block), d3)
#'   head(mixed_robust_influence(m3))
#' }
#' @references
#' Cook, R. D. (1977). Detection of influential observation in linear
#' regression. *Technometrics*, 19(1), 15--18.
#'
#' Koller, M. (2016). robustlmm: an R package for robust estimation
#' of linear mixed-effects models. *Journal of Statistical Software*,
#' 75(6), 1--24.
mixed_robust_influence <- function(object,cluster=NULL) {
  d <- .mf_residual_data(object)
  r <- d$residual
  s <- stats::mad(r,constant=1.4826,na.rm=TRUE)
  if (!is.finite(s) || s==0) s <- stats::sd(r,na.rm=TRUE)
  if (!is.finite(s) || s==0) stop("Residual scale is zero or unavailable; robust scores are undefined.",call.=FALSE)
  d$robust_z <- r/s; d$abs_robust_z <- abs(d$robust_z)
  d$fitted <- NULL
  if (is.null(cluster)) return(d[order(-d$abs_robust_z),,drop=FALSE])
  cl <- .mf_cluster_ids(object,cluster,d$observation_id)
  a <- stats::aggregate(d$abs_robust_z,list(cluster=cl),function(x)c(max=max(x),mean=mean(x)))
  data.frame(cluster=a$cluster,max_abs_z=a$x[,1L],mean_abs_z=a$x[,2L])
}

#' Compare classical and robust mixed-model estimates
#' @param classical Classical `lmer` or `mixedflow_fit` object.
#' @param robust Optional `rlmer` fit. If omitted, it is refitted from the classical formula and stored data.
#' @return Matched fixed-effect estimates and shifts.
#' @export
#' @examples
#' # Example 1: classical-robust pair (requires robustlmm)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(191)
#' d1 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d1$y <- 10 + 0.5 * d1$time + rnorm(24, 0, 0.8)[d1$subject] +
#'   rnorm(nrow(d1), 0, 0.6)
#' a1 <- mixed_fit(y ~ time + (1 | subject), d1)
#' b1 <- mixed_robust(y ~ time + (1 | subject), d1)
#' mixed_compare_robust(a1, b1)
#' }
#' # Example 2: automatic robust refit (requires robustlmm)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(192)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#' d2$y <- 10 + 0.5 * d2$time + (d2$treatment == "b") +
#'   rnorm(24, 0, 0.8)[d2$subject] + rnorm(nrow(d2), 0, 0.6)
#' a2 <- mixed_fit(y ~ treatment * time + (1 | subject), d2)
#' mixed_compare_robust(a2)
#' }
#' # Example 3: contaminated data (requires robustlmm)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(193)
#' d3 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d3$y <- 10 + 0.5 * d3$time + rnorm(24, 0, 0.8)[d3$subject] +
#'   rnorm(nrow(d3), 0, 0.6)
#' d3$y[1] <- d3$y[1] + 25
#' a3 <- mixed_fit(y ~ time + (1 | subject), d3)
#' b3 <- mixed_robust(y ~ time + (1 | subject), d3)
#' mixed_compare_robust(a3, b3)
#' }
#' @references
#' Koller, M. (2016). robustlmm: an R package for robust estimation
#' of linear mixed-effects models. *Journal of Statistical Software*,
#' 75(6), 1--24.
#'
#' Huber, P. J. and Ronchetti, E. M. (2009). *Robust Statistics*,
#' 2nd edition. Wiley, Hoboken.
mixed_compare_robust <- function(classical,robust=NULL) {
  if (is.null(robust)) {
    .mf_need("robustlmm","automatic robust sensitivity refitting")
    if (!inherits(classical,"mixedflow_fit") || is.null(classical$data)) stop("Automatic robust refitting requires a mixedflow_fit with stored data.",call.=FALSE)
    robust<-mixed_robust(stats::formula(.mf_model(classical)),classical$data)
  }
  a<-.mf_tidy_fixed(classical); b<-.mf_tidy_fixed(robust)
  z<-merge(a[,c("term","estimate")],b[,c("term","estimate")],by="term",suffixes=c(".classical",".robust"))
  z$shift<-z$estimate.robust-z$estimate.classical
  z$relative_shift<-ifelse(abs(z$estimate.classical)>.Machine$double.eps,z$shift/abs(z$estimate.classical),NA_real_)
  z
}

#' Flag observations or clusters for contamination sensitivity
#' @param object Fitted model.
#' @param cluster Optional cluster column.
#' @param threshold Absolute robust residual threshold.
#' @return A sensitivity table. Rows are flagged for review, never automatically deleted.
#' @export
#' @examples
#' # Example 1: observation flags at the default threshold (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(82)
#'   d1 <- expand.grid(subject = factor(1:20), time = 0:3)
#'   d1$y <- 10 + 0.5 * d1$time + rnorm(20, 0, 1)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.6)
#'   d1$y[3] <- d1$y[3] + 8
#'   m1 <- mixed_fit(y ~ time + (1 | subject), d1)
#'   head(mixed_contamination(m1))
#' }
#' # Example 2: stricter threshold, clean blocked trial (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(202)
#'   d2 <- expand.grid(block = factor(1:12), trt = factor(c("a", "b", "c")))
#'   d2$y <- 15 + c(0, 1.5, 3)[d2$trt] + rnorm(12, 0, 0.9)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.8)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   head(mixed_contamination(m2, threshold = 3))
#' }
#' # Example 3: flags aggregated by cluster (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(203)
#'   d3 <- expand.grid(subject = factor(1:16), time = 0:3)
#'   d3$y <- 10 + 0.5 * d3$time + rnorm(16, 0, 1)[d3$subject] +
#'     rnorm(nrow(d3), 0, 0.6)
#'   d3$y[d3$subject == "5"] <- d3$y[d3$subject == "5"] + 6
#'   m3 <- mixed_fit(y ~ time + (1 | subject), d3)
#'   mixed_contamination(m3, "subject", threshold = 3)
#' }
#' @references
#' Cook, R. D. (1977). Detection of influential observation in linear
#' regression. *Technometrics*, 19(1), 15--18.
#'
#' Rousseeuw, P. J. and Leroy, A. M. (1987). *Robust Regression and
#' Outlier Detection*. Wiley, New York.
mixed_contamination <- function(object,cluster=NULL,threshold=2.5) {
  d<-mixed_robust_influence(object,cluster=NULL); d$flag<-d$abs_robust_z>=threshold
  if(is.null(cluster)) return(d)
  cl <- .mf_cluster_ids(object,cluster,d$observation_id)
  counts <- stats::aggregate(as.integer(d$flag),list(cluster=cl),sum)
  maxima <- stats::aggregate(d$abs_robust_z,list(cluster=cl),max)
  names(counts)[2L] <- "flag"; names(maxima)[2L] <- "abs_robust_z"
  merge(counts,maxima,by="cluster",sort=FALSE)
}

#' Cluster-robust covariance for fixed effects
#' @param object Supported mixed model.
#' @param cluster Independent cluster column name or vector in original input order (if its length matches input rows), otherwise in analysis-row order.
#' @param type `clubSandwich` covariance type, commonly `CR2`.
#' @return A cluster-robust covariance matrix.
#' @export
#' @examples
#' # Example 1: CR2 covariance clustered by subject (own data) (requires clubSandwich; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(211)
#' d1 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d1$y <- 10 + 0.5 * d1$time + rnorm(24, 0, 0.8)[d1$subject] +
#'   rnorm(nrow(d1), 0, 0.6)
#' m1 <- mixed_fit(y ~ time + (1 | subject), d1)
#' mixed_robust_vcov(m1, "subject")
#' }
#' # Example 2: CR1 covariance clustered by subject (own data) (requires clubSandwich; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(212)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:3)
#' d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#' d2$y <- 10 + 0.5 * d2$time + (d2$treatment == "b") +
#'   rnorm(24, 0, 0.8)[d2$subject] + rnorm(nrow(d2), 0, 0.6)
#' m2 <- mixed_fit(y ~ treatment * time + (1 | subject), d2)
#' mixed_robust_vcov(m2, "subject", "CR1")
#' }
#' # Example 3: cluster IDs supplied as a vector (own simulated data) (requires clubSandwich; not run without that engine)
#' \dontrun{
#' library(mixedFlowR)
#' set.seed(213)
#' d3 <- expand.grid(block = factor(1:20), trt = factor(c("a", "b")))
#' d3$y <- 12 + (d3$trt == "b") * 2 + rnorm(20, 0, 0.9)[d3$block] +
#'   rnorm(nrow(d3), 0, 0.7)
#' m3 <- mixed_fit(y ~ trt + (1 | block), d3)
#' mixed_robust_vcov(m3, d3$block)
#' }
#' @references
#' Pustejovsky, J. E. and Tipton, E. (2018). Small-sample methods for
#' cluster-robust variance estimation and hypothesis testing in fixed
#' effects models. *Journal of Business & Economic Statistics*, 36(4),
#' 672--683.
#'
#' Cameron, A. C. and Miller, D. L. (2015). A practitioner's guide to
#' cluster-robust inference. *Journal of Human Resources*, 50(2),
#' 317--372.
mixed_robust_vcov <- function(object,cluster,type="CR2") {
  .mf_need("clubSandwich","cluster-robust covariance estimation")
  m <- .mf_model(object); sample <- .mf_fit_sample(object)
  if (!isTRUE(sample$verified)) stop("Cannot establish analysis-row alignment for cluster covariance.",call.=FALSE)
  cl <- .mf_cluster_ids(object,cluster,sample$ids)
  if (length(cl)!=sample$n || anyNA(cl) || length(unique(cl))<2L)
    stop("Supply nonmissing, row-aligned IDs for at least two independent clusters.",call.=FALSE)
  clubSandwich::vcovCR(m,cluster=cl,type=type)
}
