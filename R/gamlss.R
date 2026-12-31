#' Fit a mixed GAMLSS model
#' @param formula Location (`mu`) formula.
#' @param data Data frame.
#' @param family GAMLSS family.
#' @param sigma.formula,nu.formula,tau.formula Distributional parameter formulas.
#' @param random Optional grouping-factor name added through `gamlss::random`.
#' @param re_random Optional `nlme`-style random formula added through `gamlss::re`.
#' @param correlation Optional `nlme` correlation structure used with `re_random`.
#' @param ... Additional `gamlss::gamlss` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: Gaussian (NO) location model, subject random effect
#' library(mixedFlowR)
#' set.seed(101)
#' d1 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d1$trt <- factor(ifelse(as.integer(d1$subject) <= 20, "a", "b"))
#' d1$height <- 20 + 1.2 * d1$time + 2 * (d1$trt == "b") +
#'   rnorm(40, 0, 2)[d1$subject] + rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   mixed_gamlss(height ~ trt * time, d1, family = "NO",
#'                random = "subject")
#' }
#' # Example 2: scale (sigma) modelled by treatment (heteroscedastic)
#' library(mixedFlowR)
#' set.seed(102)
#' d2 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d2$trt <- factor(ifelse(as.integer(d2$subject) <= 20, "a", "b"))
#' d2$height <- 20 + d2$time + rnorm(40, 0, 1.5)[d2$subject] +
#'   rnorm(nrow(d2), 0, ifelse(d2$trt == "b", 2.5, 0.7))
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   mixed_gamlss(height ~ time, d2, family = "NO",
#'                sigma.formula = ~trt, random = "subject")
#' }
#' # Example 3: nlme-style random effect with AR(1) residual correlation
#' library(mixedFlowR)
#' set.seed(103)
#' d3 <- expand.grid(subject = factor(1:30), time = 0:5)
#' d3$height <- 20 + 1.2 * d3$time + rnorm(30, 0, 2)[d3$subject] +
#'   rnorm(nrow(d3), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE) &&
#'     requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_gamlss(height ~ time, d3, family = "NO",
#'                re_random = ~1 | subject,
#'                correlation = nlme::corAR1(form = ~time | subject))
#' }
#' @references
#' Rigby, R. A. and Stasinopoulos, D. M. (2005). Generalized additive
#' models for location, scale and shape. *Journal of the Royal
#' Statistical Society: Series C (Applied Statistics)*, 54(3),
#' 507--554. \doi{10.1111/j.1467-9876.2005.00510.x}
#'
#' Stasinopoulos, D. M. and Rigby, R. A. (2007). Generalized additive
#' models for location scale and shape (GAMLSS) in R. *Journal of
#' Statistical Software*, 23(7), 1--46. \doi{10.18637/jss.v023.i07}
mixed_gamlss <- function(formula,data,family="NO",sigma.formula=~1,nu.formula=~1,tau.formula=~1,random=NULL,re_random=NULL,correlation=NULL,...) {
  .mf_need("gamlss","mixed GAMLSS models"); f<-formula
  if(!is.null(random)) {
    f<-stats::as.formula(paste(.mf_formula_text(f),"+ gamlss::random(",.mf_bt(random),")"))
  }
  # gamlss resolves its smoother terms, including re(), through the search path and
  # re-reads the data argument of its own call from the calling frame. With only the
  # namespace loaded and the data hidden in a formula environment, re() looks up
  # 'data' and finds utils::data. Attaching gamlss and keeping the data plus the
  # random specification as objects of THIS frame is what makes the documented
  # random-effect interface usable from inside another package.
  ..mf_re_random<-re_random; ..mf_re_cor<-correlation; ..mf_data<-data
  if(!is.null(re_random)) {
    f<-stats::update.formula(f,.~.+re(random=..mf_re_random,correlation=..mf_re_cor))
  }
  environment(f)<-environment()
  attached<-character(0)
  on.exit(for(p in rev(attached)) try(detach(paste0("package:",p),character.only=TRUE,unload=FALSE),silent=TRUE),add=TRUE)
  for(p in c("gamlss","gamlss.dist")) {
    .mf_need(p,"native formula evaluation")
    if(!paste0("package:",p) %in% search()) {
      suppressPackageStartupMessages(attachNamespace(asNamespace(p))); attached<-c(attached,p)
    }
  }
  # gamlss::re() resolves the data argument of the gamlss call in the global
  # environment, so a name that lives in this frame is invisible to it. Only for
  # that route is the data embedded in the call itself; the ordinary routes keep
  # the small, re-evaluable call.
  data_arg<-if(is.null(re_random)) quote(..mf_data) else data
  cl<-as.call(c(list(quote(gamlss::gamlss),formula=f,data=data_arg,
                     sigma.formula=sigma.formula,nu.formula=nu.formula,tau.formula=tau.formula,
                     family=family),list(...)))
  fit<-.mf_capture_fit(eval(cl))
  .mf_wrap(fit,"gamlss",match.call(),data,specification=list(family=family,random=random,re_random=re_random))
}

#' Extract fitted GAMLSS distribution parameters
#' @param object Fitted GAMLSS object.
#' @param parameters Parameters to attempt: `mu`, `sigma`, `nu`, `tau`.
#' @return A data frame of fitted distributional parameters.
#' @export
#' @examples
#' # Example 1: fitted mu and sigma for every row (Gaussian NO)
#' library(mixedFlowR)
#' set.seed(104)
#' d1 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d1$trt <- factor(ifelse(as.integer(d1$subject) <= 20, "a", "b"))
#' d1$height <- 20 + 1.2 * d1$time + 2 * (d1$trt == "b") +
#'   rnorm(40, 0, 2)[d1$subject] + rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m1 <- mixed_gamlss(height ~ trt * time, d1, family = "NO",
#'                      random = "subject")
#'   head(mixed_gamlss_parameters(m1))
#' }
#' # Example 2: mu only, summarised over rows (gamma GA yield)
#' library(mixedFlowR)
#' set.seed(105)
#' d2 <- expand.grid(block = factor(1:24), trt = factor(c("a", "b", "c")))
#' mu2 <- exp(2 + c(0, 0.3, 0.6)[d2$trt] + rnorm(24, 0, 0.2)[d2$block])
#' d2$yield <- rgamma(nrow(d2), shape = 16, scale = mu2 / 16)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m2 <- mixed_gamlss(yield ~ trt, d2, family = "GA", random = "block")
#'   summary(mixed_gamlss_parameters(m2, "mu")$mu)
#' }
#' # Example 3: sigma varies by treatment under a scale model
#' library(mixedFlowR)
#' set.seed(106)
#' d3 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d3$trt <- factor(ifelse(as.integer(d3$subject) <= 20, "a", "b"))
#' d3$height <- 20 + d3$time + rnorm(40, 0, 1.5)[d3$subject] +
#'   rnorm(nrow(d3), 0, ifelse(d3$trt == "b", 2.5, 0.7))
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m3 <- mixed_gamlss(height ~ time, d3, family = "NO",
#'                      sigma.formula = ~trt, random = "subject")
#'   tapply(mixed_gamlss_parameters(m3)$sigma, d3$trt, mean)
#' }
#' @references
#' Rigby, R. A. and Stasinopoulos, D. M. (2005). Generalized additive
#' models for location, scale and shape. *Journal of the Royal
#' Statistical Society: Series C (Applied Statistics)*, 54(3),
#' 507--554. \doi{10.1111/j.1467-9876.2005.00510.x}
#'
#' Stasinopoulos, D. M. and Rigby, R. A. (2007). Generalized additive
#' models for location scale and shape (GAMLSS) in R. *Journal of
#' Statistical Software*, 23(7), 1--46. \doi{10.18637/jss.v023.i07}
mixed_gamlss_parameters <- function(object,parameters=c("mu","sigma","nu","tau")) {
  m<-.mf_model(object); if(.mf_engine(object)!="gamlss") stop("A GAMLSS fit is required.",call.=FALSE)
  mu<-tryCatch(stats::fitted(m,what="mu"),error=function(e) stats::fitted(m))
  out<-data.frame(row=seq_along(mu))
  for(p in parameters) {z<-tryCatch(stats::fitted(m,what=p),error=function(e) NULL); if(!is.null(z)) out[[p]]<-as.numeric(z)}
  out
}

#' Compare GAMLSS candidates with generalized AIC
#' @param ... GAMLSS fits.
#' @param k Penalty per effective degree of freedom; `2` gives AIC and `log(n)` gives a BIC-like penalty.
#' @return Candidate score table. No model is selected automatically.
#' @export
#' @examples
#' # Example 1: no candidates returns an empty table (nothing selected)
#' library(mixedFlowR)
#' set.seed(107)
#' mixed_gamlss_select()
#' # Example 2: homogeneous vs treatment-dependent scale, GAIC (k = 2)
#' library(mixedFlowR)
#' set.seed(108)
#' d2 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d2$trt <- factor(ifelse(as.integer(d2$subject) <= 20, "a", "b"))
#' d2$height <- 20 + d2$time + 2 * (d2$trt == "b") +
#'   rnorm(40, 0, 1.5)[d2$subject] +
#'   rnorm(nrow(d2), 0, ifelse(d2$trt == "b", 2.4, 0.7))
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   a2 <- mixed_gamlss(height ~ trt * time, d2, family = "NO",
#'                      random = "subject")
#'   b2 <- mixed_gamlss(height ~ trt * time, d2, family = "NO",
#'                      sigma.formula = ~trt, random = "subject")
#'   mixed_gamlss_select(homogeneous = a2, heterogeneous = b2)
#' }
#' # Example 3: BIC-like penalty (k = log(n)) for location structures
#' library(mixedFlowR)
#' set.seed(109)
#' d3 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d3$trt <- factor(ifelse(as.integer(d3$subject) <= 20, "a", "b"))
#' d3$height <- 20 + d3$time + 2 * (d3$trt == "b") +
#'   rnorm(40, 0, 1.5)[d3$subject] + rnorm(nrow(d3), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   a3 <- mixed_gamlss(height ~ time, d3, family = "NO",
#'                      random = "subject")
#'   b3 <- mixed_gamlss(height ~ trt * time, d3, family = "NO",
#'                      random = "subject")
#'   mixed_gamlss_select(time_only = a3, with_trt = b3,
#'                       k = log(nrow(d3)))
#' }
#' @references
#' Rigby, R. A. and Stasinopoulos, D. M. (2005). Generalized additive
#' models for location, scale and shape. *Journal of the Royal
#' Statistical Society: Series C (Applied Statistics)*, 54(3),
#' 507--554. \doi{10.1111/j.1467-9876.2005.00510.x}
#'
#' Stasinopoulos, D. M. and Rigby, R. A. (2007). Generalized additive
#' models for location scale and shape (GAMLSS) in R. *Journal of
#' Statistical Software*, 23(7), 1--46. \doi{10.18637/jss.v023.i07}
mixed_gamlss_select <- function(...,k=2) {
  xs<-list(...); if(!length(xs)) return(data.frame()); .mf_need("gamlss","GAMLSS comparison")
  nm<-names(xs); if(is.null(nm)) nm<-paste0("model",seq_along(xs)); nm[nm==""]<-paste0("model",which(nm==""))
  data.frame(model=nm,GAIC=vapply(xs,function(x) as.numeric(gamlss::GAIC(.mf_model(x),k=k)),numeric(1)),k=k)
}

#' Obtain fitted conditional quantiles from a GAMLSS model
#' @param object Fitted GAMLSS object.
#' @param probs Probabilities.
#' @return Long data frame with fitted quantiles for observed rows.
#' @export
#' @examples
#' # Example 1: fitted quartiles under a Gaussian (NO) model
#' library(mixedFlowR)
#' set.seed(110)
#' d1 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d1$trt <- factor(ifelse(as.integer(d1$subject) <= 20, "a", "b"))
#' d1$height <- 20 + 1.2 * d1$time + 2 * (d1$trt == "b") +
#'   rnorm(40, 0, 2)[d1$subject] + rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE) &&
#'     requireNamespace("gamlss.dist", quietly = TRUE)) {
#'   m1 <- mixed_gamlss(height ~ trt * time, d1, family = "NO",
#'                      random = "subject")
#'   head(mixed_gamlss_quantiles(m1, c(0.25, 0.5, 0.75)))
#' }
#' # Example 2: asymmetric central interval under a gamma (GA) model
#' library(mixedFlowR)
#' set.seed(111)
#' d2 <- expand.grid(block = factor(1:24), trt = factor(c("a", "b", "c")))
#' mu2 <- exp(2 + c(0, 0.3, 0.6)[d2$trt] + rnorm(24, 0, 0.2)[d2$block])
#' d2$yield <- rgamma(nrow(d2), shape = 16, scale = mu2 / 16)
#' if (requireNamespace("gamlss", quietly = TRUE) &&
#'     requireNamespace("gamlss.dist", quietly = TRUE)) {
#'   m2 <- mixed_gamlss(yield ~ trt, d2, family = "GA", random = "block")
#'   head(mixed_gamlss_quantiles(m2, c(0.025, 0.5, 0.975)), 9)
#' }
#' # Example 3: tail quantiles when sigma is modelled by treatment
#' library(mixedFlowR)
#' set.seed(112)
#' d3 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d3$trt <- factor(ifelse(as.integer(d3$subject) <= 20, "a", "b"))
#' d3$height <- 20 + d3$time + rnorm(40, 0, 1.5)[d3$subject] +
#'   rnorm(nrow(d3), 0, ifelse(d3$trt == "b", 2.5, 0.7))
#' if (requireNamespace("gamlss", quietly = TRUE) &&
#'     requireNamespace("gamlss.dist", quietly = TRUE)) {
#'   m3 <- mixed_gamlss(height ~ time, d3, family = "NO",
#'                      sigma.formula = ~trt, random = "subject")
#'   q3 <- mixed_gamlss_quantiles(m3, c(0.05, 0.95))
#'   tapply(q3$quantile, q3$prob, range)
#' }
#' @references
#' Rigby, R. A. and Stasinopoulos, D. M. (2005). Generalized additive
#' models for location, scale and shape. *Journal of the Royal
#' Statistical Society: Series C (Applied Statistics)*, 54(3),
#' 507--554. \doi{10.1111/j.1467-9876.2005.00510.x}
#'
#' Stasinopoulos, D. M. and Rigby, R. A. (2007). Generalized additive
#' models for location scale and shape (GAMLSS) in R. *Journal of
#' Statistical Software*, 23(7), 1--46. \doi{10.18637/jss.v023.i07}
mixed_gamlss_quantiles <- function(object,probs=c(.025,.5,.975)) {
  .mf_need("gamlss.dist","GAMLSS fitted quantiles"); m<-.mf_model(object); pars<-mixed_gamlss_parameters(object); fam<-as.character(m$family[1]); qname<-paste0("q",fam)
  if(!exists(qname,envir=asNamespace("gamlss.dist"),inherits=FALSE)) stop("No quantile function was found for family '",fam,"'.",call.=FALSE); qfun<-get(qname,envir=asNamespace("gamlss.dist"))
  ans<-lapply(probs,function(pr){args<-as.list(pars[setdiff(names(pars),"row")]); args$q<-NULL; args$p<-pr; q<-do.call(qfun,args); data.frame(row=pars$row,prob=pr,quantile=as.numeric(q))}); do.call(rbind,ans)
}

#' Diagnose a GAMLSS fit
#' @param object Fitted GAMLSS model.
#' @return Residual summary and publication-ready residual plot.
#' @export
#' @examples
#' # Example 1: normalized quantile residual summary, Gaussian (NO)
#' library(mixedFlowR)
#' set.seed(113)
#' d1 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d1$trt <- factor(ifelse(as.integer(d1$subject) <= 20, "a", "b"))
#' d1$height <- 20 + 1.2 * d1$time + 2 * (d1$trt == "b") +
#'   rnorm(40, 0, 2)[d1$subject] + rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m1 <- mixed_gamlss(height ~ trt * time, d1, family = "NO",
#'                      random = "subject")
#'   mixed_gamlss_diagnose(m1)$summary
#' }
#' # Example 2: residual table under a treatment-dependent scale model
#' library(mixedFlowR)
#' set.seed(114)
#' d2 <- expand.grid(subject = factor(1:40), time = 0:4)
#' d2$trt <- factor(ifelse(as.integer(d2$subject) <= 20, "a", "b"))
#' d2$height <- 20 + d2$time + rnorm(40, 0, 1.5)[d2$subject] +
#'   rnorm(nrow(d2), 0, ifelse(d2$trt == "b", 2.5, 0.7))
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m2 <- mixed_gamlss(height ~ time, d2, family = "NO",
#'                      sigma.formula = ~trt, random = "subject")
#'   head(mixed_gamlss_diagnose(m2)$data)
#' }
#' # Example 3: gamma (GA) yield model; diagnostic parts returned
#' library(mixedFlowR)
#' set.seed(115)
#' d3 <- expand.grid(block = factor(1:24), trt = factor(c("a", "b", "c")))
#' mu3 <- exp(2 + c(0, 0.3, 0.6)[d3$trt] + rnorm(24, 0, 0.2)[d3$block])
#' d3$yield <- rgamma(nrow(d3), shape = 16, scale = mu3 / 16)
#' if (requireNamespace("gamlss", quietly = TRUE)) {
#'   m3 <- mixed_gamlss(yield ~ trt, d3, family = "GA", random = "block")
#'   dg3 <- mixed_gamlss_diagnose(m3)
#'   names(dg3)
#'   dg3$summary
#' }
#' @references
#' Rigby, R. A. and Stasinopoulos, D. M. (2005). Generalized additive
#' models for location, scale and shape. *Journal of the Royal
#' Statistical Society: Series C (Applied Statistics)*, 54(3),
#' 507--554. \doi{10.1111/j.1467-9876.2005.00510.x}
#'
#' Dunn, P. K. and Smyth, G. K. (1996). Randomized quantile
#' residuals. *Journal of Computational and Graphical Statistics*,
#' 5(3), 236--244. \doi{10.1080/10618600.1996.10474708}
mixed_gamlss_diagnose <- function(object) {
  m<-.mf_model(object); r<-as.numeric(stats::residuals(m)); f<-as.numeric(stats::fitted(m)); d<-data.frame(fitted=f,residual=r)
  p<-ggplot2::ggplot(d,ggplot2::aes(x=.data$fitted,y=.data$residual))+ggplot2::geom_point(alpha=.65)+ggplot2::geom_hline(yintercept=0,lty=2)+.mf_theme()+ggplot2::labs(x="Fitted location",y="Normalized quantile residual")
  list(data=d,summary=summary(r),plot=p)
}
