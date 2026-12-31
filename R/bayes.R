# Existing posterior draws need not require a working compiler.
.mf_bayes_fit <- function(object) {
  # Reject non-Bayesian objects before checking the optional brms
  # dependency: the class mismatch is knowable without brms installed,
  # and must not be masked by a missing-package error.
  m <- .mf_model(object)
  if (!inherits(m, "brmsfit"))
    stop("A fitted brmsfit with posterior draws is required; fit or load a Bayesian model first.", call. = FALSE)
  .mf_need("brms","Bayesian fitted-object operations")
  if (identical(m$backend,"mock")) stop("Mock backend is not a fitted Bayesian model.",call.=FALSE)
  if (is.null(m$fit)) stop("The brmsfit contains no fitted Stan object; sampling is required.", call. = FALSE)
  m
}
.mf_stan_run <- function(expr) {
  tryCatch(force(expr), error = function(e) {
    stop("Stan operation failed. Check the original error, model/prior/data, selected Stan backend, compatible C++17 toolchain and backend installation. No model was substituted. Original error: ", conditionMessage(e), call. = FALSE)
  })
}

#' Fit a Bayesian multilevel model
#'
#' @details Priors are part of the model: when `prior = NULL` the
#'   `brms` default (weakly informative) priors are used and that fact
#'   is recorded in `$specification$prior_note`; inspect them with
#'   [mixed_prior()] before sampling and justify them on the response
#'   scale. The sampler configuration (chains, iterations, seed,
#'   backend) is recorded in `$specification`. Convergence is not
#'   assumed: check R-hat/ESS with `mixed_posterior(..., summary =
#'   TRUE)` and predictive adequacy with [mixed_pp_check()] /
#'   [mixed_loo()]. An absent `brms`/Stan toolchain is a clear error
#'   naming the missing engine; no frequentist substitute is fitted.
#' @param formula `brms` model formula.
#' @param data Data frame.
#' @param family Response family.
#' @param prior Optional `brms` prior specification.
#' @param chains Number of chains.
#' @param iter Iterations per chain.
#' @param backend Optional Stan backend.
#' @param seed Reproducible seed.
#' @param ... Additional `brms::brm` arguments.
#' @return A `mixedflow_fit` wrapping a `brmsfit`.
#' @export
#' @examples
#' # Example 1: invalid backend, sampler and prior refused before Stan
#' library(mixedFlowR)
#' set.seed(76)
#' d1 <- expand.grid(subject = factor(1:12), time = 0:3)
#' d1$height <- 20 + 1.5 * d1$time + rnorm(12, 0, 2)[d1$subject] +
#'   rnorm(nrow(d1), 0, 1)
#' tryCatch(mixed_bayes(height ~ time + (1 | subject), d1,
#'                      backend = "mock"),
#'          error = function(e) conditionMessage(e))
#' tryCatch(mixed_bayes(height ~ time + (1 | subject), d1, chains = 0),
#'          error = function(e) conditionMessage(e))
#' tryCatch(mixed_bayes(height ~ time + (1 | subject), d1,
#'                      prior = "normal(0, 1)"),
#'          error = function(e) conditionMessage(e))
#' # Example 2: Gaussian random intercept, declared priors
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(77)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:4,
#'                   trt = factor(c("a", "b")))
#' d2$height <- 20 + 1.5 * d2$time + 2 * (d2$trt == "b") +
#'   rnorm(24, 0, 2)[d2$subject] + rnorm(nrow(d2), 0, 1)
#' \dontrun{
#'   mixed_bayes(height ~ trt * time + (1 | subject), d2,
#'               prior = c(brms::prior(normal(20, 10), class = "Intercept"),
#'                         brms::prior(normal(0, 3), class = "b"),
#'                         brms::prior(exponential(1), class = "sd")),
#'               chains = 2, iter = 1000, seed = 77)
#' }
#' # Example 3: binomial multilevel model, default priors recorded
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(78)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' d3$total <- 40L
#' d3$diseased <- rbinom(nrow(d3), d3$total,
#'                       plogis(-1 + 0.8 * (d3$trt == "b") +
#'                              rnorm(16, 0, 0.5)[d3$block]))
#' \dontrun{
#'   f3 <- mixed_bayes(diseased | trials(total) ~ trt + (1 | block), d3,
#'                     family = binomial(), chains = 2, iter = 1000,
#'                     seed = 78)
#'   f3$specification$prior_note
#' }
#' @references
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Gelman, A., Simpson, D. and Betancourt, M. (2017). The prior can
#' often only be understood in the context of the likelihood.
#' *Entropy*, 19(10), 555. \doi{10.3390/e19100555}
mixed_bayes <- function(formula,data,family=stats::gaussian(),prior=NULL,chains=4,iter=2000,backend=NULL,seed=123,...) {
  # Validate what is knowable without brms first, so a mock backend or
  # an impossible sampler is refused with its own reason even when the
  # optional engine is absent.
  selected <- if(is.null(backend)) getOption("brms.backend","rstan") else backend
  if(identical(selected,"mock")) stop("Mock backend cannot be used for scientific fitting.",call.=FALSE)
  pos_int <- function(v, nm) {
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) ||
        v != floor(v) || v < 1)
      stop(nm, " must be a positive integer.", call. = FALSE)
    as.integer(v)
  }
  chains <- pos_int(chains, "chains"); iter <- pos_int(iter, "iter")
  if (!is.null(prior) && !inherits(prior, c("brmsprior", "data.frame")))
    stop("prior must be NULL (brms defaults, recorded) or a brms prior ",
         "specification (brms::prior()/brms::set_prior()); got ",
         class(prior)[1L], ".", call. = FALSE)
  .mf_need("brms","Bayesian mixed models")
  # brms owns backend availability and compiler requirements; do not replace it.
  args<-list(formula=formula,data=data,family=family,prior=prior,chains=chains,iter=iter,seed=seed); if(!is.null(backend)) args$backend<-backend; args<-c(args,list(...)); fit<-.mf_capture_fit(.mf_stan_run(do.call(brms::brm,args)))
  .mf_bayes_fit(fit)
  .mf_wrap(fit,"brms",match.call(),data,specification=list(
    family=family,prior=prior,
    prior_note=if (is.null(prior))
      "brms default weakly informative priors (prior = NULL); inspect with mixed_prior() and justify on the response scale"
    else "user-supplied prior specification recorded in $specification$prior",
    chains=chains,iter=iter,seed=seed,backend=selected))
}

#' Inspect or design priors for a Bayesian mixed model
#' @param formula Model formula or a fitted `brmsfit`/`mixedflow_fit`.
#' @param data Data frame when a formula is supplied.
#' @param family Family when a formula is supplied.
#' @param ... Additional `brms::get_prior` arguments.
#' @return Prior table.
#' @export
#' @examples
#' # Example 1: a fitted frequentist model is rejected before any brms check
#' library(mixedFlowR)
#' set.seed(79)
#' d1 <- expand.grid(subject = factor(1:20), time = 0:4)
#' d1$height <- 20 + 1.5 * d1$time + rnorm(20, 0, 2)[d1$subject] +
#'   rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   m1 <- mixed_fit(height ~ time + (1 | subject), d1)
#'   tryCatch(mixed_prior(m1), error = function(e) conditionMessage(e))
#' }
#' # Example 2: prior classes for a Gaussian random-intercept formula
#' # (needs brms; no sampling and no Stan compilation)
#' library(mixedFlowR)
#' set.seed(80)
#' d2 <- expand.grid(subject = factor(1:20), time = 0:4,
#'                   trt = factor(c("a", "b")))
#' d2$height <- 20 + 1.5 * d2$time + 2 * (d2$trt == "b") +
#'   rnorm(20, 0, 2)[d2$subject] + rnorm(nrow(d2), 0, 1)
#' if (requireNamespace("brms", quietly = TRUE)) {
#'   mixed_prior(height ~ trt * time + (1 | subject), d2)
#' }
#' # Example 3: prior classes for a binomial model with trials
#' # (needs brms; no sampling and no Stan compilation)
#' library(mixedFlowR)
#' set.seed(81)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' d3$total <- 40L
#' d3$diseased <- rbinom(nrow(d3), d3$total,
#'                       plogis(-1 + 0.8 * (d3$trt == "b") +
#'                              rnorm(16, 0, 0.5)[d3$block]))
#' if (requireNamespace("brms", quietly = TRUE)) {
#'   mixed_prior(diseased | trials(total) ~ trt + (1 | block), d3,
#'               family = binomial())
#' }
#' @references
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Gelman, A., Simpson, D. and Betancourt, M. (2017). The prior can
#' often only be understood in the context of the likelihood.
#' *Entropy*, 19(10), 555. \doi{10.3390/e19100555}
mixed_prior <- function(formula,data=NULL,family=stats::gaussian(),...) {
  if(inherits(formula,"mixedflow_fit")||inherits(formula,"brmsfit")) { .mf_bayes_fit(formula); return(brms::prior_summary(.mf_model(formula))) }
  .mf_need("brms","Bayesian prior specification")
  brms::get_prior(formula=formula,data=data,family=family,...)
}

#' Run prior predictive simulation
#' @param formula Model formula or fitted Bayesian model.
#' @param data Data frame for a new model.
#' @param family Response family.
#' @param prior Prior specification.
#' @param chains,iter Stan sampling controls.
#' @param seed Seed.
#' @param ... Additional arguments.
#' @return A `mixedflow_fit` whose posterior draws are generated from the prior only.
#' @export
#' @examples
#' # Example 1: a fitted frequentist model is rejected before any brms check
#' library(mixedFlowR)
#' set.seed(82)
#' d1 <- expand.grid(subject = factor(1:20), time = 0:4)
#' d1$height <- 20 + 1.5 * d1$time + rnorm(20, 0, 2)[d1$subject] +
#'   rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   m1 <- mixed_fit(height ~ time + (1 | subject), d1)
#'   tryCatch(mixed_prior_predictive(m1),
#'            error = function(e) conditionMessage(e))
#' }
#' # Example 2: prior-only sampling, Gaussian growth, declared priors
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(83)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:4)
#' d2$height <- 20 + 1.5 * d2$time + rnorm(24, 0, 2)[d2$subject] +
#'   rnorm(nrow(d2), 0, 1)
#' \dontrun{
#'   mixed_prior_predictive(
#'     height ~ time + (1 | subject), d2,
#'     prior = c(brms::prior(normal(20, 10), class = "Intercept"),
#'               brms::prior(normal(0, 3), class = "b"),
#'               brms::prior(exponential(1), class = "sd")),
#'     chains = 2, iter = 500, seed = 83)
#' }
#' # Example 3: prior-only sampling for a binomial incidence model
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(84)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' d3$total <- 40L
#' d3$diseased <- rbinom(nrow(d3), d3$total,
#'                       plogis(-1 + 0.8 * (d3$trt == "b") +
#'                              rnorm(16, 0, 0.5)[d3$block]))
#' \dontrun{
#'   mixed_prior_predictive(diseased | trials(total) ~ trt + (1 | block),
#'                          d3, family = binomial(), chains = 2,
#'                          iter = 500, seed = 84)
#' }
#' @references
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Gabry, J., Simpson, D., Vehtari, A., Betancourt, M. and Gelman, A.
#' (2019). Visualization in Bayesian workflow. *Journal of the Royal
#' Statistical Society: Series A*, 182(2), 389--402.
#' \doi{10.1111/rssa.12378}
mixed_prior_predictive <- function(formula,data=NULL,family=stats::gaussian(),prior=NULL,chains=4,iter=1000,seed=123,...) {
  if(inherits(formula,"mixedflow_fit")||inherits(formula,"brmsfit")) .mf_bayes_fit(formula)
  .mf_need("brms","prior predictive simulation")
  if(inherits(formula,"mixedflow_fit")||inherits(formula,"brmsfit")) {
    old<-formula; fit<-.mf_stan_run(stats::update(.mf_bayes_fit(old),sample_prior="only",chains=chains,iter=iter,seed=seed,...)); .mf_bayes_fit(fit); return(.mf_wrap(fit,"brms",match.call(),if(inherits(old,"mixedflow_fit")) old$data else data,specification=list(sample_prior="only")))
  }
  mixed_bayes(formula,data,family=family,prior=prior,chains=chains,iter=iter,seed=seed,sample_prior="only",...)
}

#' Extract posterior draws, or summarise them with ROPE/diagnostics
#'
#' @details With no `rope`, `threshold` or `summary`, returns the
#'   posterior draws unchanged. Otherwise returns one row per
#'   variable: posterior mean/median/SD, an equal-tailed credible
#'   interval (labelled credible, never confidence), the ROPE
#'   decomposition `prob.below` / `prob.in.rope` / `prob.above`
#'   (summing to 1; Kruschke 2018), `prob.gt.threshold` for an
#'   agronomically meaningful threshold, and MCMC diagnostics
#'   (R-hat, bulk/tail ESS) when the `posterior` package can compute
#'   them -- a missing diagnostic is reported as `NA` with
#'   `diagnostics.available = FALSE`, never as a pass. A numeric
#'   data frame/matrix of draws is also accepted (declared in the
#'   `source` attribute), which keeps ROPE arithmetic usable on
#'   draws exported from elsewhere; non-Bayesian model objects are
#'   still refused.
#' @param object Bayesian fit, or a numeric data frame/matrix of draws.
#' @param variables Optional posterior variable selection passed to `posterior::subset_draws`.
#' @param rope Optional length-2 numeric region of practical equivalence.
#' @param threshold Optional scalar threshold for `prob.gt.threshold`.
#' @param level Credible interval level.
#' @param summary Return the summary table even without rope/threshold.
#' @return A `draws_df` object, or a summary data frame.
#' @export
#' @examples
#' # Example 1: ROPE decomposition on planted draws (known truth)
#' library(mixedFlowR)
#' set.seed(85)
#' draws1 <- data.frame(b_trt = rnorm(4000, mean = 0.02, sd = 0.1),
#'                      b_dose = rnorm(4000, mean = 1.5, sd = 0.3))
#' mixed_posterior(draws1, rope = c(-0.1, 0.1), threshold = 1)
#' # Example 2: summary for one variable; diagnostics declared unavailable
#' # for supplied draws without chain structure (NA, never a pass)
#' library(mixedFlowR)
#' set.seed(86)
#' draws2 <- data.frame(b_trt = rnorm(4000, mean = 0.8, sd = 0.25),
#'                      b_dose = rnorm(4000, mean = -0.4, sd = 0.2))
#' mixed_posterior(draws2, variables = "b_trt", summary = TRUE)
#' # Example 3: posterior draws from a fitted Bayesian model
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(87)
#' d3 <- expand.grid(subject = factor(1:24), time = 0:4)
#' d3$height <- 20 + 1.5 * d3$time + rnorm(24, 0, 2)[d3$subject] +
#'   rnorm(nrow(d3), 0, 1)
#' \dontrun{
#'   m3 <- mixed_bayes(height ~ time + (1 | subject), d3, chains = 2,
#'                     iter = 1000, seed = 87)
#'   mixed_posterior(m3, "b_time", rope = c(-0.1, 0.1))
#' }
#' @references
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Kruschke, J. K. (2018). Rejecting or accepting parameter values in
#' Bayesian estimation. *Advances in Methods and Practices in
#' Psychological Science*, 1(2), 270--280.
#' \doi{10.1177/2515245918771304}
#'
#' Vehtari, A., Gelman, A., Simpson, D., Carpenter, B. and Burkner,
#' P.-C. (2021). Rank-normalization, folding, and localization: an
#' improved R-hat for assessing convergence of MCMC. *Bayesian
#' Analysis*, 16(2), 667--718. \doi{10.1214/20-BA1221}
mixed_posterior <- function(object,variables=NULL,rope=NULL,threshold=NULL,
                            level=0.95,summary=FALSE) {
  if (!is.null(rope) &&
      (!is.numeric(rope) || length(rope) != 2L || any(!is.finite(rope)) ||
       rope[1L] >= rope[2L]))
    stop("rope must be a finite increasing length-2 numeric vector, ",
         "for example c(-0.1, 0.1).", call. = FALSE)
  if (!is.null(threshold) &&
      (!is.numeric(threshold) || length(threshold) != 1L ||
       !is.finite(threshold)))
    stop("threshold must be one finite number.", call. = FALSE)
  if (!is.numeric(level) || length(level) != 1L || !is.finite(level) ||
      level <= 0 || level >= 1)
    stop("level must be strictly between zero and one.", call. = FALSE)
  source <- "brmsfit posterior draws"
  if (is.data.frame(object) || is.matrix(object)) {
    d <- as.data.frame(object, check.names = FALSE)
    # Drop posterior bookkeeping columns if present.
    d <- d[, setdiff(names(d), c(".chain", ".iteration", ".draw")),
           drop = FALSE]
    if (!ncol(d) || !all(vapply(d, is.numeric, logical(1))))
      stop("Draws input must be a numeric data frame/matrix with one ",
           "column per variable.", call. = FALSE)
    if (!nrow(d)) stop("No posterior draws available.", call. = FALSE)
    source <- "user-supplied draws (declared; not verified as a fitted posterior)"
    if (!is.null(variables)) {
      missing_v <- setdiff(variables, names(d))
      if (length(missing_v))
        stop("Variables not in draws: ", paste(missing_v, collapse = ", "),
             call. = FALSE)
      d <- d[, variables, drop = FALSE]
    }
  } else {
    m<-.mf_bayes_fit(object); .mf_need("posterior","posterior draw extraction"); d<-posterior::as_draws_df(m); if(!nrow(d)) stop("No posterior draws available.",call.=FALSE); if(!is.null(variables)) d<-posterior::subset_draws(d,variable=variables)
  }
  if (!summary && is.null(rope) && is.null(threshold)) return(d)
  vars <- setdiff(names(d), c(".chain", ".iteration", ".draw"))
  alpha <- (1 - level) / 2
  diag_ok <- requireNamespace("posterior", quietly = TRUE) &&
    ".chain" %in% names(d)
  rows <- lapply(vars, function(v) {
    x <- d[[v]]; x <- x[is.finite(x)]
    rhat <- ess_bulk <- ess_tail <- NA_real_
    if (diag_ok) {
      dd <- tryCatch(posterior::as_draws_df(d[, c(v, ".chain", ".iteration",
                                                  ".draw"), drop = FALSE]),
                     error = function(e) NULL)
      if (!is.null(dd)) {
        rhat <- tryCatch(posterior::rhat(dd), error = function(e) NA_real_)
        ess_bulk <- tryCatch(posterior::ess_bulk(dd),
                             error = function(e) NA_real_)
        ess_tail <- tryCatch(posterior::ess_tail(dd),
                             error = function(e) NA_real_)
      }
    }
    data.frame(
      variable = v, mean = mean(x), median = stats::median(x),
      sd = stats::sd(x),
      conf.low = unname(stats::quantile(x, alpha)),
      conf.high = unname(stats::quantile(x, 1 - alpha)),
      interval = "credible (equal-tailed)",
      level = level,
      prob.below = if (is.null(rope)) NA_real_ else mean(x < rope[1L]),
      prob.in.rope = if (is.null(rope)) NA_real_
                     else mean(x >= rope[1L] & x <= rope[2L]),
      prob.above = if (is.null(rope)) NA_real_ else mean(x > rope[2L]),
      prob.gt.threshold = if (is.null(threshold)) NA_real_
                          else mean(x > threshold),
      rhat = rhat, ess.bulk = ess_bulk, ess.tail = ess_tail,
      diagnostics.available = diag_ok && is.finite(rhat),
      n.draws = length(x), stringsAsFactors = FALSE)
  })
  z <- do.call(rbind, rows); rownames(z) <- NULL
  attr(z, "source") <- source
  attr(z, "rope") <- rope; attr(z, "threshold") <- threshold
  attr(z, "interpretation") <- paste(
    "Credible intervals and ROPE/threshold probabilities are posterior",
    "statements under the fitted model and priors, not confidence",
    "intervals or p-values. ROPE bounds must be justified on the",
    "response scale before seeing the posterior.")
  z
}

#' Posterior predictive check
#' @param object Bayesian fit.
#' @param type `bayesplot`/`brms` predictive-check type.
#' @param ndraws Number of predictive draws displayed.
#' @param ppp Also compute posterior predictive p-values (mean, SD,
#'   zero proportion) and return them with the plot.
#' @param ... Additional `brms::pp_check` arguments.
#' @return A posterior predictive check plot, or a list with `plot`
#'   and `ppp` when `ppp = TRUE`. Posterior predictive p-values are
#'   model-adequacy diagnostics, not tests of a causal structure.
#' @export
#' @examples
#' # Example 1: a non-Bayesian object is rejected before any brms check
#' library(mixedFlowR)
#' set.seed(88)
#' d1 <- data.frame(x = rnorm(60))
#' d1$y <- 2 + 1.5 * d1$x + rnorm(60, 0, 1)
#' tryCatch(mixed_pp_check(lm(y ~ x, data = d1)),
#'          error = function(e) conditionMessage(e))
#' # Example 2: density overlay for a fitted Bayesian model
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(89)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:4)
#' d2$height <- 20 + 1.5 * d2$time + rnorm(24, 0, 2)[d2$subject] +
#'   rnorm(nrow(d2), 0, 1)
#' \dontrun{
#'   m2 <- mixed_bayes(height ~ time + (1 | subject), d2, chains = 2,
#'                     iter = 1000, seed = 89)
#'   mixed_pp_check(m2)
#' }
#' # Example 3: ECDF overlay plus posterior predictive p-values
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(90)
#' d3 <- expand.grid(block = factor(1:16), trt = factor(c("a", "b")))
#' d3$count <- rpois(nrow(d3), exp(1 + 0.5 * (d3$trt == "b") +
#'                                 rnorm(16, 0, 0.4)[d3$block]))
#' \dontrun{
#'   m3 <- mixed_bayes(count ~ trt + (1 | block), d3,
#'                     family = poisson(), chains = 2, iter = 1000,
#'                     seed = 90)
#'   mixed_pp_check(m3, type = "ecdf_overlay", ppp = TRUE)$ppp
#' }
#' @references
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
#'
#' Gabry, J., Simpson, D., Vehtari, A., Betancourt, M. and Gelman, A.
#' (2019). Visualization in Bayesian workflow. *Journal of the Royal
#' Statistical Society: Series A*, 182(2), 389--402.
#' \doi{10.1111/rssa.12378}
mixed_pp_check <- function(object,type="dens_overlay",ndraws=100,...,ppp=FALSE) {
  m<-.mf_bayes_fit(object); .mf_need("bayesplot","posterior predictive checks")
  plot <- brms::pp_check(m,type=type,ndraws=ndraws,...)
  if (!isTRUE(ppp)) return(plot)
  .mf_need("brms","posterior predictive p-values")
  y <- tryCatch(stats::model.response(stats::model.frame(m)),
                error = function(e) NULL)
  if (is.null(y) || !is.numeric(y))
    stop("Cannot recover the numeric observed response for posterior ",
         "predictive p-values; the plot alone is available with ppp = FALSE.",
         call. = FALSE)
  yrep <- brms::posterior_predict(m, ndraws = ndraws)
  stat <- function(v, f) f(v)
  stats_list <- list(mean = mean, sd = stats::sd,
                     zero.proportion = function(v) mean(v == 0))
  ppp_tab <- do.call(rbind, lapply(names(stats_list), function(nm) {
    f <- stats_list[[nm]]; obs <- f(y)
    rep_stats <- apply(yrep, 1L, f)
    p <- mean(rep_stats >= obs)
    data.frame(statistic = nm, observed = obs,
               ppp.two.sided = 2 * min(p, 1 - p),
               note = "diagnostic only; not a causal-structure test",
               stringsAsFactors = FALSE)
  }))
  list(plot = plot, ppp = ppp_tab)
}

#' Leave-one-out predictive assessment for Bayesian models
#' @param object One or more Bayesian fits.
#' @param ... Additional fits or arguments accepted by `brms::loo` when a single model is supplied.
#' @return A LOO object or a model-comparison table.
#' @export
#' @examples
#' # Example 1: a non-Bayesian object is rejected before any brms check
#' library(mixedFlowR)
#' set.seed(91)
#' d1 <- data.frame(x = rnorm(60))
#' d1$y <- 2 + 1.5 * d1$x + rnorm(60, 0, 1)
#' tryCatch(mixed_loo(lm(y ~ x, data = d1)),
#'          error = function(e) conditionMessage(e))
#' # Example 2: LOO for one Bayesian model, Pareto-k summary attached
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(92)
#' d2 <- expand.grid(subject = factor(1:24), time = 0:4)
#' d2$height <- 20 + 1.5 * d2$time + rnorm(24, 0, 2)[d2$subject] +
#'   rnorm(nrow(d2), 0, 1)
#' \dontrun{
#'   m2 <- mixed_bayes(height ~ time + (1 | subject), d2, chains = 2,
#'                     iter = 1000, seed = 92)
#'   attr(mixed_loo(m2), "pareto_k_summary")
#' }
#' # Example 3: LOO comparison of two Bayesian models
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(93)
#' d3 <- expand.grid(subject = factor(1:24), time = 0:4,
#'                   trt = factor(c("a", "b")))
#' d3$height <- 20 + 1.5 * d3$time + 2 * (d3$trt == "b") +
#'   rnorm(24, 0, 2)[d3$subject] + rnorm(nrow(d3), 0, 1)
#' \dontrun{
#'   a3 <- mixed_bayes(height ~ time + (1 | subject), d3, chains = 2,
#'                     iter = 1000, seed = 93)
#'   b3 <- mixed_bayes(height ~ trt * time + (1 | subject), d3,
#'                     chains = 2, iter = 1000, seed = 93)
#'   mixed_loo(a3, b3)
#' }
#' @references
#' Vehtari, A., Gelman, A. and Gabry, J. (2017). Practical Bayesian
#' model evaluation using leave-one-out cross-validation and WAIC.
#' *Statistics and Computing*, 27, 1413--1432.
#' \doi{10.1007/s11222-016-9696-4}
#'
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
mixed_loo <- function(object,...) {
  m<-.mf_bayes_fit(object); .mf_need("loo","Bayesian LOO assessment"); dots<-list(...)
  if(length(dots) && all(vapply(dots,function(x) inherits(x,"mixedflow_fit")||inherits(x,"brmsfit"),logical(1)))) {
    .mf_need("loo","LOO model comparison"); fits<-c(list(object),dots); los<-lapply(fits,function(x) brms::loo(.mf_bayes_fit(x))); return(do.call(loo::loo_compare,los))
  }
  z <- brms::loo(m,...)
  k <- tryCatch(z$diagnostics$pareto_k, error = function(e) NULL)
  if (!is.null(k) && length(k))
    attr(z, "pareto_k_summary") <- list(
      max = max(k), n_above_0.7 = sum(k > 0.7), n = length(k),
      note = paste("Pareto k > 0.7 flags influential observations whose",
                   "LOO estimate is unreliable (Vehtari et al. 2017);",
                   "consider moment matching or exact refits."))
  z
}
