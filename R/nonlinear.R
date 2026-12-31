#' Fit a nonlinear mixed model through an established engine
#' @param model Nonlinear model formula accepted by the selected engine.
#' @param data Data frame.
#' @param engine `nlme`, `lme4`, or `brms`.
#' @param fixed Fixed-effects specification for `nlme`.
#' @param random Random-effects specification for `nlme`.
#' @param groups Grouping specification for `nlme` when needed.
#' @param start Starting values.
#' @param ... Additional backend arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: logistic curve via nlme, pooled self-start values
#' library(mixedFlowR)
#' set.seed(201)
#' d1 <- expand.grid(plant = factor(1:24), time = seq(0, 30, by = 5))
#' d1$biomass <- (60 + rnorm(24, 0, 5)[d1$plant]) /
#'   (1 + exp((15 - d1$time) / 4)) + rnorm(nrow(d1), 0, 1.5)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   st1 <- stats::getInitial(biomass ~ SSlogis(time, Asym, xmid, scal), d1)
#'   mixed_nonlinear(biomass ~ SSlogis(time, Asym, xmid, scal), d1, "nlme",
#'                   fixed = Asym + xmid + scal ~ 1, random = Asym ~ 1,
#'                   groups = ~plant, start = st1)
#' }
#' # Example 2: Gompertz curve through the same generic nlme interface
#' library(mixedFlowR)
#' set.seed(202)
#' d2 <- expand.grid(plant = factor(1:24), time = seq(0, 30, by = 5))
#' d2$biomass <- (55 + rnorm(24, 0, 4)[d2$plant]) *
#'   exp(-3 * 0.85^d2$time) + rnorm(nrow(d2), 0, 1.2)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   st2 <- stats::getInitial(biomass ~ SSgompertz(time, Asym, b2, b3), d2)
#'   mixed_nonlinear(biomass ~ SSgompertz(time, Asym, b2, b3), d2, "nlme",
#'                   fixed = Asym + b2 + b3 ~ 1, random = Asym ~ 1,
#'                   groups = ~plant, start = st2)
#' }
#' # Example 3: Bayesian nonlinear formula supplied by the user
#' # (dontrun: needs brms and a Stan toolchain; sampling)
#' library(mixedFlowR)
#' set.seed(203)
#' d3 <- expand.grid(plant = factor(1:24), time = seq(0, 30, by = 5))
#' d3$biomass <- (60 + rnorm(24, 0, 5)[d3$plant]) /
#'   (1 + exp((15 - d3$time) / 4)) + rnorm(nrow(d3), 0, 1.5)
#' \dontrun{
#'   mixed_nonlinear(
#'     brms::bf(biomass ~ Asym / (1 + exp((xmid - time) / scal)),
#'              Asym ~ 1 + (1 | plant), xmid ~ 1, scal ~ 1, nl = TRUE),
#'     d3, "brms", chains = 2, iter = 1000, seed = 203)
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Burkner, P.-C. (2017). brms: An R package for Bayesian multilevel
#' models using Stan. *Journal of Statistical Software*, 80(1), 1--28.
#' \doi{10.18637/jss.v080.i01}
mixed_nonlinear <- function(model,data,engine=c("nlme","lme4","brms"),fixed=NULL,random=NULL,groups=NULL,start=NULL,...) {
  engine<-match.arg(engine)
  if(engine=="nlme") { .mf_need("nlme","nonlinear mixed models"); fit<-.mf_fit(quote(nlme::nlme),model,data,formula_arg="model",fixed=fixed,random=random,groups=groups,start=start,...); return(.mf_wrap(fit,"nlme",match.call(),data,specification=list(nonlinear=TRUE))) }
  if(engine=="lme4") { .mf_need("lme4","nonlinear mixed models"); fit<-.mf_fit(quote(lme4::nlmer),model,data,start=start,...); return(.mf_wrap(fit,"lme4",match.call(),data,specification=list(nonlinear=TRUE))) }
  .mf_need("brms","Bayesian nonlinear mixed models"); fit<-.mf_capture_fit(.mf_stan_run(brms::brm(formula=model,data=data,...))); .mf_wrap(fit,"brms",match.call(),data,specification=list(nonlinear=TRUE))
}

#' Fit a logistic or Gompertz growth mixed model
#' @param data Data frame.
#' @param response,time Response and time columns.
#' @param group Experimental-unit grouping column.
#' @param model `logistic` or `gompertz`.
#' @param start Optional starting values; otherwise obtained from the pooled self-start model.
#' @param ... Additional `nlme` arguments.
#' @return A nonlinear `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: logistic growth, random asymptote per plant
#' library(mixedFlowR)
#' set.seed(204)
#' d1 <- expand.grid(plant = factor(1:24), time = seq(0, 30, by = 5))
#' d1$biomass <- (60 + rnorm(24, 0, 5)[d1$plant]) /
#'   (1 + exp((15 - d1$time) / 4)) + rnorm(nrow(d1), 0, 1.5)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_growth(d1, "biomass", "time", "plant", "logistic")
#' }
#' # Example 2: Gompertz growth on independently simulated plants
#' library(mixedFlowR)
#' set.seed(205)
#' d2 <- expand.grid(plant = factor(1:24), time = seq(0, 30, by = 5))
#' d2$biomass <- (55 + rnorm(24, 0, 4)[d2$plant]) *
#'   exp(-3 * 0.85^d2$time) + rnorm(nrow(d2), 0, 1.2)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_growth(d2, "biomass", "time", "plant", "gompertz")
#' }
#' # Example 3: logistic growth with user-supplied starting values
#' library(mixedFlowR)
#' set.seed(206)
#' d3 <- expand.grid(plant = factor(1:30), time = seq(0, 40, by = 5))
#' d3$height <- (90 + rnorm(30, 0, 6)[d3$plant]) /
#'   (1 + exp((20 - d3$time) / 5)) + rnorm(nrow(d3), 0, 2)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_growth(d3, "height", "time", "plant", "logistic",
#'                start = c(Asym = 85, xmid = 18, scal = 6))
#' }
#' @references
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_growth <- function(data,response,time,group,model=c("logistic","gompertz"),start=NULL,...) {
  .mf_need("nlme","nonlinear growth mixed models"); model<-match.arg(model); dat<-data
  if(model=="logistic") {
    f<-stats::as.formula(paste(.mf_bt(response),"~ SSlogis(",.mf_bt(time),", Asym, xmid, scal)")); if(is.null(start)) start<-stats::getInitial(f,dat)
    fit<-.mf_fit(quote(nlme::nlme),f,dat,formula_arg="model",fixed=Asym+xmid+scal~1,random=Asym~1,groups=stats::as.formula(paste("~",.mf_bt(group))),start=start,...)
  } else {
    f<-stats::as.formula(paste(.mf_bt(response),"~ SSgompertz(",.mf_bt(time),", Asym, b2, b3)")); if(is.null(start)) start<-stats::getInitial(f,dat)
    fit<-.mf_fit(quote(nlme::nlme),f,dat,formula_arg="model",fixed=Asym+b2+b3~1,random=Asym~1,groups=stats::as.formula(paste("~",.mf_bt(group))),start=start,...)
  }
  .mf_wrap(fit,"nlme",match.call(),data,specification=list(growth_model=model,group=group))
}

#' Fit a four-parameter dose-response mixed model
#' @param data Data frame.
#' @param response,dose Response and quantitative dose columns.
#' @param group Experimental-unit grouping column.
#' @param start Optional pooled starting values.
#' @param ... Additional `nlme` arguments.
#' @return A nonlinear `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: increasing four-parameter logistic fertilizer response
#' library(mixedFlowR)
#' set.seed(207)
#' d1 <- expand.grid(unit = factor(1:24), dose = c(0, 1, 2, 3, 4, 6))
#' a1 <- 10 + rnorm(24, 0, 1)[d1$unit]
#' d1$response <- a1 + (50 - a1) / (1 + exp((2.5 - d1$dose) / 0.7)) +
#'   rnorm(nrow(d1), 0, 1)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_dose_response(d1, "response", "dose", "unit")
#' }
#' # Example 2: decreasing herbicide survival curve
#' library(mixedFlowR)
#' set.seed(208)
#' d2 <- expand.grid(unit = factor(1:24), dose = c(0, 1, 2, 3, 4, 6))
#' a2 <- 90 + rnorm(24, 0, 3)[d2$unit]
#' d2$survival <- 20 + (a2 - 20) / (1 + exp((d2$dose - 2.5) / 0.6)) +
#'   rnorm(nrow(d2), 0, 2)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   mixed_dose_response(d2, "survival", "dose", "unit")
#' }
#' # Example 3: user-supplied pooled starting values (SSfpl)
#' library(mixedFlowR)
#' set.seed(209)
#' d3 <- expand.grid(unit = factor(1:20), dose = c(0, 0.5, 1, 2, 3, 5))
#' a3 <- 5 + rnorm(20, 0, 0.8)[d3$unit]
#' d3$response <- a3 + (35 - a3) / (1 + exp((1.5 - d3$dose) / 0.5)) +
#'   rnorm(nrow(d3), 0, 0.8)
#' if (requireNamespace("nlme", quietly = TRUE)) {
#'   st3 <- stats::getInitial(response ~ SSfpl(dose, A, B, xmid, scal), d3)
#'   mixed_dose_response(d3, "response", "dose", "unit", start = st3)
#' }
#' @references
#' Ritz, C., Baty, F., Streibig, J. C. and Gerhard, D. (2015).
#' Dose-response analysis using R. *PLoS ONE*, 10(12), e0146021.
#' \doi{10.1371/journal.pone.0146021}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_dose_response <- function(data,response,dose,group,start=NULL,...) {
  .mf_need("nlme","dose-response nonlinear mixed models"); f<-stats::as.formula(paste(.mf_bt(response),"~ SSfpl(",.mf_bt(dose),", A, B, xmid, scal)")); if(is.null(start)) start<-stats::getInitial(f,data)
  fit<-.mf_fit(quote(nlme::nlme),f,data,formula_arg="model",fixed=A+B+xmid+scal~1,random=A~1,groups=stats::as.formula(paste("~",.mf_bt(group))),start=start,...)
  .mf_wrap(fit,"nlme",match.call(),data,specification=list(dose=dose,group=group))
}

#' Fit a random regression curve
#' @param response Response column.
#' @param time Quantitative trajectory variable.
#' @param data Data frame.
#' @param group Grouping factor.
#' @param degree Polynomial degree for fixed and random trajectory terms.
#' @param fixed Additional fixed-effect RHS text.
#' @param ... Additional `lme4::lmer` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: linear random intercept and slope, treatment fixed
#' library(mixedFlowR)
#' set.seed(401)
#' d1 <- expand.grid(subject = factor(1:36), time = 0:5)
#' d1$trt <- factor(ifelse(as.integer(d1$subject) <= 18, "a", "b"))
#' d1$height <- 10 + rnorm(36, 0, 1.5)[d1$subject] +
#'   (1.8 + rnorm(36, 0, 0.4)[d1$subject]) * d1$time +
#'   2.5 * (d1$trt == "b") + rnorm(nrow(d1), 0, 0.8)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_random_curve("height", "time", d1, "subject", 1, "trt")
#' }
#' # Example 2: quadratic trajectory, time centred at flowering
#' library(mixedFlowR)
#' set.seed(411)
#' d2 <- expand.grid(subject = factor(1:36), time = -3:3)
#' d2$trt <- factor(ifelse(as.integer(d2$subject) <= 18, "a", "b"))
#' d2$height <- 22 + rnorm(36, 0, 1.5)[d2$subject] +
#'   (2.2 + rnorm(36, 0, 0.35)[d2$subject]) * d2$time +
#'   (-0.35 + rnorm(36, 0, 0.06)[d2$subject]) * d2$time^2 +
#'   2 * (d2$trt == "b") + rnorm(nrow(d2), 0, 0.7)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_random_curve("height", "time", d2, "subject", 2, "trt")
#' }
#' # Example 3: genotype curves over thermal time, no extra fixed term
#' library(mixedFlowR)
#' set.seed(421)
#' d3 <- expand.grid(genotype = factor(sprintf("G%02d", 1:20)),
#'                   tt = c(0, 2, 4, 6, 8))
#' d3$lai <- 0.5 + rnorm(20, 0, 0.2)[d3$genotype] +
#'   (0.4 + rnorm(20, 0, 0.08)[d3$genotype]) * d3$tt +
#'   rnorm(nrow(d3), 0, 0.15)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   mixed_random_curve("lai", "tt", d3, "genotype", 1)
#' }
#' @references
#' Kirkpatrick, M., Lofsvold, D. and Bulmer, M. (1990). Analysis of
#' the inheritance, selection and evolution of growth trajectories.
#' *Genetics*, 124(4), 979--993. \doi{10.1093/genetics/124.4.979}
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_random_curve <- function(response,time,data,group,degree=1,fixed="1",...) {
  .mf_need("lme4","random regression curves"); poly<-paste0("poly(",.mf_bt(time),",",degree,",raw=TRUE)"); f<-stats::as.formula(paste(.mf_bt(response),"~",fixed,"+",poly,"+ (",poly,"|",.mf_bt(group),")")); fit<-.mf_fit(quote(lme4::lmer),f,data,...); .mf_wrap(fit,"lme4",match.call(),data,specification=list(random_regression=TRUE,degree=degree))
}
