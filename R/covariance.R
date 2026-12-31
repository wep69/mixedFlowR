#' Specify a covariance structure
#' @param type Covariance structure.
#' @param time Time or ordered coordinate variable.
#' @param group Grouping variable.
#' @param spatial Optional two-dimensional coordinate names.
#' @return A `mixedflow_covariance` specification.
#' @export
#' @examples
#' # Example 1: discrete AR(1) specification for visit data (own data)
#' library(mixedFlowR)
#' set.seed(101)
#' d1 <- expand.grid(subject = factor(1:10), visit = 0:4)
#' d1$y <- rnorm(nrow(d1))
#' mixed_covariance("ar1", "visit", "subject")
#' # Example 2: continuous-time AR(1) for irregular days (own data)
#' library(mixedFlowR)
#' set.seed(102)
#' d2 <- expand.grid(plant = factor(1:10), day = c(0, 2, 5, 9))
#' d2$y <- rnorm(nrow(d2))
#' mixed_covariance("car1", "day", "plant")
#' # Example 3: Matern spatial specification for a field grid (own data)
#' library(mixedFlowR)
#' set.seed(103)
#' d3 <- expand.grid(row = 1:5, col = 1:5)
#' d3$field <- factor(1)
#' d3$yield <- rnorm(nrow(d3), 20, 2)
#' mixed_covariance("mat", group = "field", spatial = c("row", "col"))
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Verbeke, G. and Molenberghs, G. (2000). *Linear Mixed Models for
#' Longitudinal Data*. Springer, New York.
mixed_covariance <- function(type=c("ar1","car1","cs","arma","toep","us","diag","ou","exp","gau","mat"), time=NULL, group=NULL, spatial=NULL) {
  type <- match.arg(type)
  if (type %in% c("ar1","car1","cs","arma","toep","us","diag","ou") && is.null(time)) stop("A time/order variable is required for this covariance structure.", call.=FALSE)
  if (is.null(group)) stop("A grouping variable is required.", call.=FALSE)
  if (type %in% c("exp","gau","mat") && (is.null(spatial) || length(spatial)!=2L)) stop("Spatial structures require two coordinate variables.", call.=FALSE)
  structure(list(type=type,time=time,group=group,spatial=spatial),class="mixedflow_covariance")
}

#' Fit a heterogeneous-residual linear mixed model
#' @param formula Fixed-effect formula.
#' @param data Data frame.
#' @param random `nlme` random-effects formula.
#' @param variance_group One or more columns defining joint residual variance strata for nlme.
#' @param correlation Optional `nlme` correlation structure.
#' @param ... Additional backend arguments, including design and design_action.
#' @param variance_function Optional native nlme varFunc (including varComb). Mutually exclusive with variance_group.
#' @param engine Residual variance in nlme or family-specific dispersion in glmmTMB.
#' @param dispformula Explicit one-sided dispersion formula for glmmTMB.
#' @param family Response family; nlme requires Gaussian identity.
#' @param REML Likelihood choice; defaults to TRUE for Gaussian identity and FALSE otherwise.
#' @param method Legacy nlme likelihood choice (ML or REML); do not combine with REML.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: treatment-specific residual variance, nlme (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(111)
#'   d1 <- expand.grid(subject = factor(1:24), time = 0:3)
#'   d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#'   d1$y <- 10 + 0.5 * d1$time + (d1$treatment == "b") +
#'     rnorm(24, 0, 0.8)[d1$subject] +
#'     rnorm(nrow(d1), 0, ifelse(d1$treatment == "b", 1.5, 0.6))
#'   mixed_heterogeneity(y ~ treatment * time, d1, ~1 | subject, "treatment")
#' }
#' # Example 2: occasion-specific residual variance, nlme (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(112)
#'   d2 <- expand.grid(subject = factor(1:24), time = 0:3)
#'   d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#'   d2$timef <- factor(d2$time)
#'   d2$y <- 10 + 0.5 * d2$time + (d2$treatment == "b") +
#'     rnorm(24, 0, 0.8)[d2$subject] +
#'     rnorm(nrow(d2), 0, c(0.5, 0.8, 1.2, 1.6)[d2$timef])
#'   mixed_heterogeneity(y ~ treatment * time, d2, ~1 | subject, "timef")
#' }
#' # Example 3: glmmTMB dispersion model instead of nlme strata (own data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(113)
#'   d3 <- expand.grid(subject = factor(1:24), time = 0:3)
#'   d3$treatment <- factor(ifelse(as.integer(d3$subject) %% 2, "a", "b"))
#'   d3$y <- 10 + 0.5 * d3$time + (d3$treatment == "b") +
#'     rnorm(24, 0, 1)[d3$subject] +
#'     rnorm(nrow(d3), 0, ifelse(d3$treatment == "b", 1.6, 0.6))
#'   mixed_heterogeneity(y ~ treatment * time + (1 | subject), d3,
#'                       engine = "glmmTMB", dispformula = ~treatment)
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Zuur, A. F., Ieno, E. N., Walker, N. J., Saveliev, A. A. and Smith,
#' G. M. (2009). *Mixed Effects Models and Extensions in Ecology with R*.
#' Springer, New York.
mixed_heterogeneity <- function(formula,data,random=NULL,variance_group=NULL,correlation=NULL,...,
                               variance_function=NULL,engine=c("nlme","glmmTMB"),dispformula=NULL,
                               family=stats::gaussian(),REML=NULL,method=NULL) {
  engine <- match.arg(engine); family <- .mf_family(family)
  if(!is.null(method)) {
    if(engine!="nlme"||!is.null(REML)) stop("Legacy method is only for nlme and cannot be combined with REML.",call.=FALSE)
    REML <- identical(match.arg(method,c("REML","ML")),"REML")
  }
  if(is.null(REML)) REML <- identical(family$family,"gaussian") && identical(family$link,"identity")
  if(engine=="glmmTMB") {
    if(!is.null(random)||!is.null(correlation)||!is.null(variance_group)||!is.null(variance_function))
      stop("For glmmTMB specify random terms in formula and dispersion in dispformula; nlme variance/correlation arguments are not interchangeable.",call.=FALSE)
    if(!inherits(dispformula,"formula")||length(dispformula)!=2L || identical(dispformula[[2L]],0) || identical(dispformula[[2L]],1))
      stop("Supply a one-sided nonconstant dispersion formula.",call.=FALSE)
    fit <- mixed_fit(formula,data,family=family,engine=engine,dispformula=dispformula,REML=REML,...)
    fit$specification$variance_level <- "family_specific_dispersion"
    return(fit)
  }
  if(!is.null(dispformula)) stop("dispformula is a glmmTMB argument, not nlme residual variance.",call.=FALSE)
  if(is.null(variance_group)==is.null(variance_function)) stop("Specify exactly one of variance_group or variance_function.",call.=FALSE)
  if(is.null(random)) stop("Supply the scientific random-effects specification for nlme.",call.=FALSE)
  if(!is.null(variance_group)) {
    .mf_design_columns(data,variance_group,"variance strata")
    if(".mf_var_stratum" %in% names(data)) stop("Reserved column .mf_var_stratum already exists.",call.=FALSE)
    data$.mf_var_stratum <- .mf_design_id(data,variance_group)
    if(nlevels(data$.mf_var_stratum)<2L) stop("At least two observed variance strata are required.",call.=FALSE)
    if(any(table(data$.mf_var_stratum)<2L)) warning("Some variance strata have fewer than two rows; variance parameters may be unidentified. Rows are not independent replicates.",call.=FALSE)
    .mf_need("nlme","heterogeneous residual mixed models")
    variance_function <- nlme::varIdent(form=~1|.mf_var_stratum)
  } else if(!inherits(variance_function,"varFunc")) stop("variance_function must be a native nlme varFunc object.",call.=FALSE)
  fit <- mixed_fit(formula,data,family=family,engine="nlme",random=random,weights=variance_function,correlation=correlation,REML=REML,...)
  fit$specification$variance_group <- variance_group
  fit$specification$variance_level <- "residual"
  fit$specification$variance_function <- variance_function
  if(!is.null(variance_group)) {
    sample <- fit$audit$sample
    if(!isTRUE(sample$verified)) stop("Cannot verify variance strata after fitting.",call.=FALSE)
    idx <- match(sample$ids,rownames(data))
    if(anyNA(idx)||!setequal(data$.mf_var_stratum[idx],data$.mf_var_stratum)) stop("A declared variance stratum was lost after exclusions.",call.=FALSE)
    fit$specification$variance_strata <- unique(data[c(".mf_var_stratum",variance_group)])
  }
  fit
}

#' Fit a discrete AR(1) mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param time Finite integer visit index. For structured random terms, globally observed visits must be consecutive.
#' @param group Grouping variable.
#' @param engine `nlme`, `lme4`, or `glmmTMB`.
#' @param family Response family for `glmmTMB`/`lme4`.
#' @param random Optional explicit nlme random-effects specification; default is an intercept by group.
#' @param REML Likelihood choice; AR1 defaults to REML for Gaussian families, CAR1 to TRUE.
#' @param correlation_group Optional nlme nested grouping columns from outermost to innermost; last must be group.
#' @param ... Additional backend arguments.
#' @return A `mixedflow_fit`.
#' @details With `nlme`, AR(1) is a residual correlation. With `lme4` or `glmmTMB`, the structured term represents a structured random component and should not be interpreted as identical to a residual AR(1).
#' @export
#' @examples
#' # Example 1: residual AR(1) correlation, nlme (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(121)
#'   d1 <- expand.grid(subject = factor(1:24), time = 0:4)
#'   d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#'   d1$y <- 10 + 0.5 * d1$time + (d1$treatment == "b") +
#'     rnorm(24, 0, 0.8)[d1$subject] + rnorm(nrow(d1), 0, 0.7)
#'   mixed_ar1(d1, "y", "treatment*time", "time", "subject")
#' }
#' # Example 2: structured AR(1) random component, lme4 (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(34)
#'   d2 <- expand.grid(time = 0:4, subject = factor(1:30))
#'   d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#'   S <- 0.7^abs(outer(0:4, 0:4, "-"))
#'   err <- as.vector(t(matrix(rnorm(30 * 5), 30) %*% chol(S)))
#'   d2$y <- 10 + 0.5 * d2$time + (d2$treatment == "b") + err
#'   mixed_ar1(d2, "y", "treatment*time", "time", "subject", engine = "lme4")
#' }
#' # Example 3: structured AR(1) for Poisson counts, glmmTMB (own data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(33)
#'   d3 <- expand.grid(time = 0:4, plot = factor(1:30))
#'   d3$treatment <- factor(ifelse(as.integer(d3$plot) %% 2, "a", "b"))
#'   S <- 0.35^2 * 0.6^abs(outer(0:4, 0:4, "-"))
#'   err <- as.vector(t(matrix(rnorm(30 * 5), 30) %*% chol(S)))
#'   d3$count <- rpois(nrow(d3), exp(1.2 + 0.15 * d3$time +
#'                                   (d3$treatment == "b") * 0.3 + err))
#'   mixed_ar1(d3, "count", "treatment*time", "time", "plot",
#'             engine = "glmmTMB", family = poisson())
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Diggle, P. J., Heagerty, P., Liang, K.-Y. and Zeger, S. L. (2002).
#' *Analysis of Longitudinal Data*, 2nd edition. Oxford University
#' Press, Oxford.
mixed_ar1 <- function(data,response,fixed,time,group,engine=c("nlme","lme4","glmmTMB"),family=stats::gaussian(),...,random=NULL,REML=NULL,correlation_group=NULL) {
  engine<-match.arg(engine); family <- .mf_family(family)
  .mf_temporal_guard(data,time,group,discrete=TRUE,structured=engine!="nlme")
  if(is.null(REML)) REML <- identical(family$family,"gaussian")
  if(engine!="nlme" && (!is.null(random) || !is.null(correlation_group))) stop("For structured random components specify additional random terms in fixed RHS; random is reserved for nlme.",call.=FALSE)
  if(engine=="nlme") {
    .mf_need("nlme","residual AR(1) models")
    cf<-.mf_temporal_formula(data,time,group,correlation_group)
    rf<-if(is.null(random)) stats::as.formula(paste("~1|",.mf_bt(group))) else random
    fit <- mixed_fit(.mf_fixed_formula(response,fixed),data,family=family,engine="nlme",random=rf,correlation=nlme::corAR1(form=cf),REML=REML,...)
    return(.mf_temporal_result(fit,"AR1","residual",time,group))
  }
  f<-.mf_formula_with_struct(response,fixed,time,group,"ar1",engine)
  .mf_temporal_result(mixed_fit(f,data,family=family,engine=engine,REML=REML,...),"AR1","structured_random",time,group)
}

#' Fit a continuous-time AR(1) mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param time Numeric time variable, including irregular spacing.
#' @param group Grouping variable.
#' @param random Optional explicit nlme random-effects specification; default is an intercept by group.
#' @param REML Likelihood choice; AR1 defaults to REML for Gaussian families, CAR1 to TRUE.
#' @param correlation_group Optional nlme nested grouping columns from outermost to innermost; last must be group.
#' @param ... Additional `nlme::lme` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: regular visits, continuous-time AR(1) (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(131)
#'   d1 <- expand.grid(subject = factor(1:24), time = 0:4)
#'   d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#'   d1$y <- 10 + 0.5 * d1$time + (d1$treatment == "b") +
#'     rnorm(24, 0, 0.8)[d1$subject] + rnorm(nrow(d1), 0, 0.7)
#'   mixed_car1(d1, "y", "treatment*time", "time", "subject")
#' }
#' # Example 2: irregular spacing with a missing visit (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(802)
#'   tt <- c(0, 1, 3, 6, 10)
#'   d2 <- expand.grid(time = tt, subject = factor(1:24))
#'   d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#'   S <- 0.7^2 * 0.85^abs(outer(tt, tt, "-"))
#'   err <- as.vector(t(matrix(rnorm(24 * 5), 24) %*% chol(S)))
#'   d2$y <- 10 + 0.3 * d2$time + (d2$treatment == "b") * 1.5 +
#'     rnorm(24, 0, 0.8)[d2$subject] + err
#'   d2 <- d2[!(d2$subject == "1" & d2$time == 3), ]
#'   mixed_car1(d2, "y", "treatment*time", "time", "subject")
#' }
#' # Example 3: reduced mean model fitted by ML (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(133)
#'   d3 <- expand.grid(subject = factor(1:24), time = c(0, 2, 5, 9))
#'   d3$y <- 10 + 0.4 * d3$time + rnorm(24, 0, 0.8)[d3$subject] +
#'     rnorm(nrow(d3), 0, 0.7)
#'   mixed_car1(d3, "y", "time", "time", "subject", REML = FALSE)
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Diggle, P. J., Heagerty, P., Liang, K.-Y. and Zeger, S. L. (2002).
#' *Analysis of Longitudinal Data*, 2nd edition. Oxford University
#' Press, Oxford.
mixed_car1 <- function(data,response,fixed,time,group,...,random=NULL,REML=TRUE,correlation_group=NULL) {
  .mf_need("nlme","continuous-time AR(1) models")
  .mf_temporal_guard(data,time,group,discrete=FALSE)
  cf<-.mf_temporal_formula(data,time,group,correlation_group)
  rf<-if(is.null(random)) stats::as.formula(paste("~1|",.mf_bt(group))) else random
  fit <- mixed_fit(.mf_fixed_formula(response,fixed),data,engine="nlme",random=rf,correlation=nlme::corCAR1(form=cf),REML=REML,...)
  .mf_temporal_result(fit,"CAR1","residual",time,group)
}

#' Fit a Toeplitz structured mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param time Finite consecutive integer visit index.
#' @param group Grouping variable.
#' @param family `glmmTMB` family.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: Gaussian Toeplitz, treatment by visit (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(760)
#'   d1 <- expand.grid(time = 0:2, subject = factor(1:40))
#'   d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#'   S <- 0.9^2 * 0.6^abs(outer(0:2, 0:2, "-"))
#'   err <- as.vector(t(matrix(rnorm(40 * 3), 40) %*% chol(S)))
#'   d1$y <- 10 + 0.8 * d1$time + (d1$treatment == "b") * 1.5 + err
#'   mixed_toeplitz(d1, "y", "treatment*time", "time", "subject")
#' }
#' # Example 2: negative-binomial counts on ordered visits (own data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(75)
#'   d2 <- expand.grid(plot = factor(1:30), time = 0:2)
#'   d2$treatment <- factor(ifelse(as.integer(d2$plot) %% 2, "a", "b"))
#'   d2$count <- rnbinom(nrow(d2), size = 3,
#'                       mu = exp(1.5 + 0.2 * d2$time +
#'                                (d2$treatment == "b") * 0.4 +
#'                                rnorm(30, 0, 0.3)[d2$plot]))
#'   mixed_toeplitz(d2, "count", "treatment*time", "time", "plot",
#'                  glmmTMB::nbinom2())
#' }
#' # Example 3: simpler mean, time trend only (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(770)
#'   d3 <- expand.grid(time = 0:2, subject = factor(1:40))
#'   S <- 0.9^2 * 0.5^abs(outer(0:2, 0:2, "-"))
#'   err <- as.vector(t(matrix(rnorm(40 * 3), 40) %*% chol(S)))
#'   d3$y <- 10 + 0.8 * d3$time + err
#'   mixed_toeplitz(d3, "y", "time", "time", "subject")
#' }
#' @references
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
#'
#' Verbeke, G. and Molenberghs, G. (2000). *Linear Mixed Models for
#' Longitudinal Data*. Springer, New York.
mixed_toeplitz <- function(data,response,fixed,time,group,family=stats::gaussian(),...) {
  .mf_temporal_guard(data,time,group,discrete=TRUE,structured=TRUE)
  .mf_need("glmmTMB","Toeplitz covariance models")
  f<-.mf_formula_with_struct(response,fixed,time,group,"toep","glmmTMB")
  .mf_temporal_result(mixed_fit(f,data,family=family,engine="glmmTMB",REML=identical(family$family,"gaussian"),...),"TOEP","structured_random",time,group)
}

#' Compare candidate covariance structures
#' @param ... Fitted mixed models.
#' @return A data frame of likelihood-based descriptors, without automatically declaring a winner.
#' @details Requires identical fixed design matrices and comparable analysis samples and likelihoods. The function does not test variance components.
#' @export
#' @examples
#' # Example 1: AR(1) versus continuous-time AR(1) residuals (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(141)
#'   d1 <- expand.grid(subject = factor(1:24), time = 0:4)
#'   d1$y <- 10 + 0.5 * d1$time + rnorm(24, 0, 0.8)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.7)
#'   a1 <- mixed_ar1(d1, "y", "time", "time", "subject")
#'   b1 <- mixed_car1(d1, "y", "time", "time", "subject")
#'   mixed_covariance_compare(AR1 = a1, CAR1 = b1)
#' }
#' # Example 2: exponential versus Gaussian spatial residuals (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(142)
#'   d2 <- expand.grid(row = 1:6, col = 1:6)
#'   d2$genotype <- factor(rep(c("g1", "g2", "g3"), length.out = nrow(d2)))
#'   d2$block <- factor(rep(1:3, each = 12))
#'   d2$field <- factor(1)
#'   d2$yield <- 20 + c(0, 2, 4)[d2$genotype] + rnorm(nrow(d2), 0, 1)
#'   e2 <- mixed_spatial_covariance(d2, "yield", "genotype + block",
#'           "col", "row", structure = "exp", engine = "nlme",
#'           random = ~1 | field, group = "field")
#'   g2 <- mixed_spatial_covariance(d2, "yield", "genotype + block",
#'           "col", "row", structure = "gau", engine = "nlme",
#'           random = ~1 | field, group = "field")
#'   mixed_covariance_compare(Exponential = e2, Gaussian = g2)
#' }
#' # Example 3: a single named candidate is reported, not selected (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(143)
#'   d3 <- expand.grid(subject = factor(1:24), time = 0:4)
#'   d3$y <- 10 + 0.5 * d3$time + rnorm(24, 0, 0.8)[d3$subject] +
#'     rnorm(nrow(d3), 0, 0.7)
#'   a3 <- mixed_ar1(d3, "y", "time", "time", "subject")
#'   mixed_covariance_compare(AR1 = a3)
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Burnham, K. P. and Anderson, D. R. (2002). *Model Selection and
#' Multimodel Inference*, 2nd edition. Springer, New York.
mixed_covariance_compare <- function(...) {
  xs <- list(...); if (!length(xs)) return(data.frame())
  rs <- .mf_comparison_guard(xs)
  if (length(rs)>1L && !all(vapply(rs[-1L],function(r) .mf_equal(rs[[1L]]$X,r$X),logical(1))))
    stop("Covariance comparison requires identical fixed design matrices.",call.=FALSE)
  nm <- names(xs); if (is.null(nm)) nm <- rep("",length(xs))
  nm[nm==""] <- paste0("model",which(nm==""))
  do.call(rbind,lapply(seq_along(rs),function(i) {
    r <- rs[[i]]; data.frame(model=nm[i],engine=r$engine,AIC=stats::AIC(r$model),
      BIC=stats::BIC(r$model),logLik=r$ll,likelihood=if(r$reml) "REML" else "ML",
      n_used=r$sample$n,convergence=r$convergence)
  }))
}

#' Fit temporal or separable two- or three-axis covariance mixed models
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param time Numeric time or first repeated axis for a separable fit.
#' @param group Globally unique subject or covariance-block column.
#' @param structure `ou` for irregular continuous time or `ar1` for ordered visits.
#' @param family `glmmTMB` family.
#' @param ... Additional mixed_fit arguments for the single-axis route; not accepted for the separable candidate.
#' @param second_axis Optional second repeat-axis column for a Gaussian sommer fit.
#' @param axis_structures Two or three covariance names (ar1, arh1, cs, us, diag, iid), in axis order.
#' @param third_axis Optional third repeat-axis column. Requires second_axis and three explicit structures.
#' @param random_groups Explicit random-intercept ID columns for the separable model (character(0) for none).
#' @param design Design-audit specification. Required for the separable route.
#' @param design_action Warn or stop on design risks in the single-axis route. The separable route always rejects declared replication and missing-stratum risks.
#' @param REML Optional likelihood choice for the single-axis route; default FALSE preserves the original ML fit. The separable route uses native Gaussian REML.
#' @details Single-axis fits are temporal only. The two- or three-axis candidate delegates a residual Kronecker product to sommer >= 4.5.32, using an explicit pairing key. MixedFlowR inference adapters for this candidate are not yet certified.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: OU component for irregular times (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(771)
#'   tt <- c(0, 2, 5, 9)
#'   d1 <- expand.grid(time = tt, subject = factor(1:30))
#'   d1$treatment <- factor(ifelse(as.integer(d1$subject) %% 2, "a", "b"))
#'   S <- 1.1^2 * 0.85^abs(outer(tt, tt, "-"))
#'   err <- as.vector(t(matrix(rnorm(30 * 4), 30) %*% chol(S)))
#'   d1$y <- 10 + 0.4 * d1$time + (d1$treatment == "b") * 2 + err
#'   mixed_spatiotemporal(d1, "y", "treatment*time", "time", "subject", "ou")
#' }
#' # Example 2: ordered-visit AR(1) component (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(772)
#'   d2 <- expand.grid(time = 0:4, subject = factor(1:30))
#'   S <- 0.6^abs(outer(0:4, 0:4, "-"))
#'   err <- as.vector(t(matrix(rnorm(30 * 5), 30) %*% chol(S)))
#'   d2$y <- 10 + 0.5 * d2$time + err
#'   mixed_spatiotemporal(d2, "y", "time", "time", "subject", "ar1")
#' }
#' # Example 3: OU component for repeated counts (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(761)
#'   tt <- c(0, 1.5, 4, 7)
#'   d3 <- expand.grid(time = tt, plot = factor(1:36))
#'   d3$treatment <- factor(ifelse(as.integer(d3$plot) %% 2, "a", "b"))
#'   S <- 0.45^2 * 0.8^abs(outer(tt, tt, "-"))
#'   err <- as.vector(t(matrix(rnorm(36 * 4), 36) %*% chol(S)))
#'   d3$count <- rnbinom(nrow(d3), size = 4,
#'                       mu = exp(1.4 + 0.08 * d3$time +
#'                                (d3$treatment == "b") * 0.4 + err))
#'   mixed_spatiotemporal(d3, "count", "treatment*time", "time", "plot",
#'                        "ou", glmmTMB::nbinom2())
#' }
#' @references
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
#'
#' Diggle, P. J., Heagerty, P., Liang, K.-Y. and Zeger, S. L. (2002).
#' *Analysis of Longitudinal Data*, 2nd edition. Oxford University
#' Press, Oxford.
mixed_spatiotemporal <- function(data,response,fixed,time,group,structure=c("ou","ar1"),family=stats::gaussian(),...,
                                second_axis=NULL,axis_structures=NULL,random_groups=NULL,design=NULL,design_action=c("warn","error"),REML=NULL,third_axis=NULL) {
  design_action <- match.arg(design_action)
  if(!is.null(third_axis) && is.null(second_axis)) stop("third_axis requires second_axis.",call.=FALSE)
  if(!is.null(second_axis)) {
    if(!missing(structure)) stop("Use axis_structures, not structure, for a separable fit.",call.=FALSE)
    if(length(list(...))||!is.null(REML)) stop("Additional backend arguments and REML overrides are not yet admitted for the separable candidate.",call.=FALSE)
    return(.mf_fit_separable(data,response,fixed,c(time,second_axis,third_axis),group,axis_structures,random_groups,design,family,match.call()))
  }
  if(!is.null(axis_structures)||!is.null(random_groups)) stop("axis_structures and random_groups require second_axis.",call.=FALSE)
  structure <- match.arg(structure)
  if(is.null(REML)) REML <- FALSE
  .mf_temporal_guard(data,time,group,discrete=structure=="ar1",structured=structure=="ar1")
  .mf_need("glmmTMB","continuous temporal covariance models")
  if(".mf_time" %in% names(data)) stop("Reserved column .mf_time already exists.",call.=FALSE)
  dat <- data; dat$.mf_time <- if(structure=="ou") glmmTMB::numFactor(dat[[time]]) else factor(dat[[time]],levels=sort(unique(dat[[time]])),ordered=TRUE)
  f <- .mf_add_covariance_term(response,fixed,paste0(structure,"(0 + .mf_time | ",.mf_bt(group),")"))
  fit <- mixed_fit(f,dat,family=family,engine="glmmTMB",REML=REML,design=design,design_action=design_action,...)
  .mf_temporal_result(fit,toupper(structure),"structured_random",time,group)
}

#' Fit a spatial covariance mixed model
#' @param data Data frame.
#' @param response Response column.
#' @param fixed Fixed-effect RHS text.
#' @param x,y Numeric spatial coordinates.
#' @param structure exp, gau or mat for glmmTMB; exp, gau, spher, lin or ratio for nlme.
#' @param family Response family; nlme requires Gaussian identity.
#' @param ... Additional mixed_fit arguments including design and design_action.
#' @param group Explicit independent field or covariance-block ID; NULL assumes one field with a warning.
#' @param engine Structured random component in glmmTMB or residual spatial correlation in nlme.
#' @param random Explicit nlme random-effects specification; not used with glmmTMB.
#' @param correlation_group Optional nested nlme correlation grouping, ending in group.
#' @param coordinate_scale Positive fixed coordinate divisors, after rotation.
#' @param angle Rotation in degrees, fixed by the analyst.
#' @param nugget Estimate an nlme residual nugget; for glmmTMB specify dispersion explicitly instead.
#' @param REML Likelihood choice; default FALSE for glmmTMB (legacy ML), TRUE for nlme.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: exponential structured-random covariance (own field data)
#' library(mixedFlowR)
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   set.seed(711)
#'   d1 <- expand.grid(row = 1:5, col = 1:5)
#'   d1$genotype <- factor(rep(c("g1", "g2", "g3"), length.out = nrow(d1)))
#'   d1$field <- factor(1)
#'   d1$yield <- 20 + c(0, 2, 4)[d1$genotype] + 0.4 * sin(d1$row) +
#'     0.3 * d1$col + rnorm(nrow(d1), 0, 0.7)
#'   mixed_spatial_covariance(d1, "yield", "genotype", "col", "row",
#'                            structure = "exp", group = "field")
#' }
#' # Example 2: Gaussian residual spatial correlation, nlme (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(152)
#'   d2 <- expand.grid(row = 1:6, col = 1:6)
#'   d2$genotype <- factor(rep(c("g1", "g2", "g3"), length.out = nrow(d2)))
#'   d2$block <- factor(rep(1:3, each = 12))
#'   d2$field <- factor(1)
#'   d2$yield <- 20 + c(0, 2, 4)[d2$genotype] + rnorm(nrow(d2), 0, 1)
#'   mixed_spatial_covariance(d2, "yield", "genotype + block", "col", "row",
#'                            structure = "gau", engine = "nlme",
#'                            random = ~1 | field, group = "field")
#' }
#' # Example 3: spherical residual correlation with nugget, nlme (own data)
#' library(mixedFlowR)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   set.seed(153)
#'   d3 <- expand.grid(row = 1:6, col = 1:6)
#'   d3$genotype <- factor(rep(c("g1", "g2", "g3"), length.out = nrow(d3)))
#'   d3$block <- factor(rep(1:3, each = 12))
#'   d3$field <- factor(1)
#'   d3$yield <- 20 + c(0, 2, 4)[d3$genotype] + rnorm(nrow(d3), 0, 1)
#'   mixed_spatial_covariance(d3, "yield", "genotype + block", "col", "row",
#'                            structure = "spher", engine = "nlme",
#'                            random = ~1 | field, group = "field",
#'                            nugget = TRUE)
#' }
#' @references
#' Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A.,
#' Berg, C. W., Nielsen, A., Skaug, H. J., Maechler, M. and Bolker,
#' B. M. (2017). glmmTMB balances speed and flexibility among packages
#' for zero-inflated generalized linear mixed modeling. *The R
#' Journal*, 9(2), 378--400. \doi{10.32614/RJ-2017-066}
#'
#' Cressie, N. A. C. (1993). *Statistics for Spatial Data*, revised
#' edition. Wiley, New York.
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_spatial_covariance <- function(data,response,fixed,x,y,structure=c("exp","gau","mat"),family=stats::gaussian(),...,
                                     group=NULL,engine=c("glmmTMB","nlme"),random=NULL,correlation_group=NULL,
                                     coordinate_scale=c(1,1),angle=0,nugget=FALSE,REML=NULL) {
  engine <- match.arg(engine); family <- .mf_family(family)
  structure <- if(missing(structure)) "exp" else match.arg(structure,if(engine=="nlme") c("exp","gau","spher","lin","ratio") else c("exp","gau","mat"))
  if(is.null(REML)) REML <- engine=="nlme"
  if(!is.logical(nugget)||length(nugget)!=1L||is.na(nugget)) stop("nugget must be TRUE or FALSE.",call.=FALSE)
  if(engine=="glmmTMB" && (!is.null(random)||!is.null(correlation_group)||nugget)) stop("For glmmTMB use formula random terms and explicit dispersion rather than nlme random/correlation_group/nugget.",call.=FALSE)
  if(engine=="nlme" && (is.null(random)||is.null(group))) stop("Supply random and group explicitly for nlme spatial residuals.",call.=FALSE)
  z <- .mf_spatial_prepare(data,x,y,group,coordinate_scale,angle)
  dat <- z$data; group <- z$group
  if(engine=="nlme") {
    .mf_need("nlme","spatial residual correlation")
    cols <- if(is.null(correlation_group)) group else correlation_group
    .mf_design_columns(dat,cols,"spatial correlation grouping")
    if(!identical(utils::tail(cols,1L),group)||any(cols %in% c(x,y))) stop("Nested correlation groups must end in the field ID.",call.=FALSE)
    for(n in setdiff(cols,group)) if(anyDuplicated(unique(dat[c(group,n)])[[group]])) stop("Field IDs must be globally unique across parent strata.",call.=FALSE)
    cf <- stats::as.formula(paste("~ .mf_x + .mf_y |",paste(.mf_bt(cols),collapse="/")))
    constructor <- switch(structure,exp=nlme::corExp,gau=nlme::corGaus,spher=nlme::corSpher,lin=nlme::corLin,ratio=nlme::corRatio)
    fit <- mixed_fit(.mf_fixed_formula(response,fixed),dat,family=family,engine=engine,random=random,correlation=constructor(form=cf,nugget=nugget),REML=REML,...)
  } else {
    .mf_need("glmmTMB","spatial covariance models")
    dat$.mf_pos <- glmmTMB::numFactor(dat$.mf_x,dat$.mf_y)
    f <- .mf_add_covariance_term(response,fixed,paste0(structure,"(0 + .mf_pos | ",.mf_bt(group),")"))
    fit <- mixed_fit(f,dat,family=family,engine=engine,REML=REML,...)
  }
  fit$specification$spatial <- list(covariance=structure,coordinates=c(x,y),group=group,level=if(engine=="nlme") "residual" else "structured_random",coordinate_scale=coordinate_scale,angle=angle,anisotropy="fixed_not_estimated",nugget=if(engine=="nlme") nugget else NA)
  fit$specification$covariance <- structure
  fit$specification$coordinates <- c(x,y)
  fit
}

#' Build a regular prediction grid for repeated measurements
#' @param data Data frame.
#' @param time Numeric variable.
#' @param by Optional grouping variables retained at observed levels.
#' @param n Number of grid points.
#' @return A data frame.
#' @export
#' @examples
#' # Example 1: plain time grid over the observed range (own data)
#' library(mixedFlowR)
#' set.seed(161)
#' d1 <- expand.grid(subject = factor(1:10), time = c(0, 2, 5, 9))
#' d1$y <- rnorm(nrow(d1))
#' mixed_temporal_grid(d1, "time", n = 20)
#' # Example 2: separate grid per treatment level (own data)
#' library(mixedFlowR)
#' set.seed(162)
#' d2 <- expand.grid(subject = factor(1:20), time = 0:5)
#' d2$treatment <- factor(ifelse(as.integer(d2$subject) %% 2, "a", "b"))
#' d2$y <- rnorm(nrow(d2))
#' mixed_temporal_grid(d2, "time", "treatment", 20)
#' # Example 3: grid retaining two grouping variables (own data)
#' library(mixedFlowR)
#' set.seed(163)
#' d3 <- expand.grid(block = factor(1:4), treatment = factor(c("a", "b")),
#'                   time = c(0, 3, 6))
#' d3$y <- rnorm(nrow(d3))
#' mixed_temporal_grid(d3, "time", c("treatment", "block"), 10)
#' @references
#' Lenth, R. V. (2016). Least-squares means: the R package lsmeans.
#' *Journal of Statistical Software*, 69(1), 1--33.
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_temporal_grid <- function(data,time,by=NULL,n=100) {
  if(!time %in% names(data)) stop("Unknown time variable.",call.=FALSE)
  tg<-seq(min(data[[time]],na.rm=TRUE),max(data[[time]],na.rm=TRUE),length.out=n)
  if(is.null(by)) return(stats::setNames(data.frame(tg),time))
  lev<-lapply(by,function(v) unique(data[[v]])); names(lev)<-by; g<-do.call(expand.grid,c(list(tg),lev,stringsAsFactors=FALSE)); names(g)[1]<-time; g
}

#' Plot an estimated random-effect covariance matrix
#' @param object Fitted model.
#' @param group Optional grouping factor.
#' @param correlation If TRUE, convert covariance to correlation.
#' @param color Palette name or colours; correlations use a diverging
#'   scale with near-white centre (default `blue_white_vermillion`),
#'   covariances a sequential scale with monotonic luminance. See
#'   [mixed_plot()] for the safeguards.
#' @return A publication-ready `ggplot` object with alt text and a
#'   `mixedflow_plot_info` audit attribute.
#' @export
#' @examples
#' # Example 1: correlation, diverging palette (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(61)
#'   d1 <- expand.grid(subject = factor(1:20), time = 0:4)
#'   u <- rnorm(20, 0, 1); v <- 0.3 * u + rnorm(20, 0, 0.3)
#'   d1$y <- 5 + 0.5 * d1$time + u[d1$subject] +
#'     v[d1$subject] * d1$time + rnorm(nrow(d1), 0, 0.5)
#'   m1 <- mixed_fit(y ~ time + (time | subject), d1)
#'   mixed_covariance_plot(m1, "subject", color = "rdbu")
#' }
#' # Example 2: covariance on a sequential scale (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(62)
#'   d2 <- expand.grid(plot = factor(1:16), dose = c(0, 1, 2, 3))
#'   d2$y <- 8 + 1.2 * d2$dose + rnorm(16, 0, 1.2)[d2$plot] +
#'     rnorm(16, 0, 0.4)[d2$plot] * d2$dose + rnorm(nrow(d2), 0, 0.6)
#'   m2 <- mixed_fit(y ~ dose + (dose | plot), d2)
#'   mixed_covariance_plot(m2, "plot", correlation = FALSE,
#'                         color = "viridis")
#' }
#' # Example 3: user diverging colours, white centre (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(63)
#'   d3 <- expand.grid(animal = factor(1:18), week = 0:3)
#'   d3$y <- 30 + 2 * d3$week + rnorm(18, 0, 3)[d3$animal] +
#'     rnorm(18, 0, 0.8)[d3$animal] * d3$week + rnorm(nrow(d3), 0, 1)
#'   m3 <- mixed_fit(y ~ week + (week | animal), d3)
#'   mixed_covariance_plot(m3, "animal",
#'                         color = c("#2166AC", "#F7F7F7", "#B2182B"))
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48.
mixed_covariance_plot <- function(object,group=NULL,correlation=TRUE,color=NULL) {
  z<-.mf_varcorr_matrix(object,group); if(correlation) z<-stats::cov2cor(z)
  d<-as.data.frame(as.table(z),stringsAsFactors=FALSE); names(d)<-c("row","column","value")
  cols<-.mf_resolve_color(color,kind=if(correlation) "diverging" else "continuous")
  lim<-if(correlation) c(-1,1) else range(d$value,finite=TRUE)
  p<-ggplot2::ggplot(d,ggplot2::aes(x=.data$column,y=.data$row,fill=.data$value))+ggplot2::geom_tile()+ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",.data$value)),size=3)+ggplot2::scale_fill_gradientn(colours=cols$values,limits=lim)+ggplot2::coord_equal()+.mf_theme()+ggplot2::labs(x=NULL,y=NULL,fill=if(correlation) "Correlation" else "Covariance",caption=if(correlation) "Diverging scale centred at zero (near-white); cell labels carry the values." else "Sequential scale; cell labels carry the values.")
  attr(p,"mixedflow_plot_audit")<-list(data=d,color=cols$label)
  .mf_finish_plot(p,"covariance",cols$label,sprintf("Heat map of the fitted %s matrix (%d by %d), values labelled in each cell.",if(correlation) "correlation" else "covariance",length(unique(d$row)),length(unique(d$column))))
}
