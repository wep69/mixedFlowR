#' Fit a classical split-plot ANOVA
#'
#' Fits the legacy balanced split-plot representation with whole-plot and subplot error strata using `stats::aov()`.
#' @param data Data frame.
#' @param response,block,whole,sub Column names for response, block, whole-plot factor and subplot factor.
#' @return An `aovlist` object with class `mixedflow_legacy_splitplot` added.
#' @export
#' @examples
#' # Scenario 1: balanced teaching split-plot, quantitative subplot factor
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' fit_legacy_splitplot(d1, "yield", "block", "variety", "nitrogen")
#' # Scenario 2: simulated irrigation (whole plot) by cultivar (subplot)
#' library(mixedFlowR)
#' set.seed(101)
#' d2 <- expand.grid(block = factor(1:5),
#'                   irrigation = factor(c("rainfed", "drip", "sprinkler")),
#'                   cultivar = factor(c("C1", "C2", "C3", "C4")))
#' d2$yield <- 40 + c(0, 6, 4)[d2$irrigation] + c(0, 2, 5, 3)[d2$cultivar] +
#'   rnorm(15, 0, 2)[interaction(d2$block, d2$irrigation)] + rnorm(nrow(d2), 0, 1)
#' fit_legacy_splitplot(d2, "yield", "block", "irrigation", "cultivar")
#' # Scenario 3: two-level whole-plot factor, many blocks, log response
#' library(mixedFlowR)
#' set.seed(102)
#' d3 <- expand.grid(block = factor(1:8), tillage = factor(c("conv", "no-till")),
#'                   dose = factor(c("low", "mid", "high")))
#' d3$biomass <- exp(3 + 0.2 * (d3$tillage == "no-till") +
#'                     c(0, 0.3, 0.5)[d3$dose] + rnorm(nrow(d3), 0, 0.15))
#' d3$log_biomass <- log(d3$biomass)
#' fit_legacy_splitplot(d3, "log_biomass", "block", "tillage", "dose")
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Gomez, K. A. and Gomez, A. A. (1984). *Statistical Procedures
#' for Agricultural Research*, 2nd edition. Wiley, New York.
fit_legacy_splitplot <- function(data, response, block, whole, sub) {
  vars <- c(response,block,whole,sub); miss <- setdiff(vars,names(data)); if(length(miss)) stop("Missing variables: ",paste(miss,collapse=", "),call.=FALSE)
  f <- stats::as.formula(paste(.mf_bt(response),"~",.mf_bt(whole),"*",.mf_bt(sub),"+ Error(",.mf_bt(block),"/",.mf_bt(whole),")"))
  environment(f) <- parent.frame()
  fit <- stats::aov(f, data=data)
  class(fit) <- c("mixedflow_legacy_splitplot",class(fit)); attr(fit,"mixedflow_spec") <- list(response=response,block=block,whole=whole,sub=sub)
  fit
}

#' Expected mean-square map for a balanced split-plot
#'
#' Returns degrees of freedom, conceptual expected mean-square roles and the correct denominator for each treatment test.
#' @param data Data frame.
#' @param block,whole,sub Column names.
#' @return A pedagogical EMS table.
#' @export
#' @examples
#' # Scenario 1: EMS map of the teaching split-plot
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' splitplot_ems(d1, "block", "variety", "nitrogen")
#' # Scenario 2: small design; note the few whole-plot error degrees of freedom
#' library(mixedFlowR)
#' d2 <- expand.grid(block = factor(1:3), whole = factor(c("W1", "W2")),
#'                   sub = factor(1:4))
#' splitplot_ems(d2, "block", "whole", "sub")
#' # Scenario 3: more blocks and whole-plot levels, two subplot levels
#' library(mixedFlowR)
#' d3 <- expand.grid(block = factor(1:8), whole = factor(1:4),
#'                   sub = factor(c("a", "b")))
#' splitplot_ems(d3, "block", "whole", "sub")
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
splitplot_ems <- function(data, block, whole, sub) {
  b <- length(unique(data[[block]])); a <- length(unique(data[[whole]])); s <- length(unique(data[[sub]]))
  data.frame(
    source=c("Block","Whole plot factor","Whole-plot error","Subplot factor","Whole x Sub","Subplot error"),
    df=c(b-1,a-1,(b-1)*(a-1),s-1,(a-1)*(s-1),a*(b-1)*(s-1)),
    expected_mean_square=c("sigma_eB^2 + treatment-independent block terms","sigma_eB^2 + whole-plot treatment signal","sigma_eB^2 (block x whole-plot stratum)","sigma_e^2 + subplot treatment signal","sigma_e^2 + interaction signal","sigma_e^2"),
    denominator=c(NA,"Whole-plot error",NA,"Subplot error","Subplot error",NA),
    stringsAsFactors=FALSE)
}

#' Extract classical split-plot ANOVA strata
#' @param object Result from [fit_legacy_splitplot()].
#' @return A tidy data frame of ANOVA strata.
#' @export
#' @examples
#' # Scenario 1: tidy strata from the teaching split-plot
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' f1 <- fit_legacy_splitplot(d1, "yield", "block", "variety", "nitrogen")
#' splitplot_anova(f1)
#' # Scenario 2: simulated factor-by-factor split-plot
#' library(mixedFlowR)
#' set.seed(111)
#' d2 <- expand.grid(block = factor(1:6),
#'                   shade = factor(c("none", "shade30", "shade50")),
#'                   species = factor(c("S1", "S2")))
#' d2$height <- 30 - c(0, 4, 9)[d2$shade] + 3 * (d2$species == "S2") +
#'   rnorm(18, 0, 2)[interaction(d2$block, d2$shade)] + rnorm(nrow(d2), 0, 1)
#' f2 <- fit_legacy_splitplot(d2, "height", "block", "shade", "species")
#' splitplot_anova(f2)
#' # Scenario 3: log-transformed positive response, quantitative subplot doses
#' library(mixedFlowR)
#' set.seed(112)
#' d3 <- expand.grid(block = factor(1:5), variety = factor(c("V1", "V2", "V3")),
#'                   nitrogen = c(0, 50, 100, 150))
#' d3$yield <- exp(3.8 + c(0, 0.1, 0.2)[d3$variety] + 0.002 * d3$nitrogen +
#'                   rnorm(nrow(d3), 0, 0.1))
#' d3$log_yield <- log(d3$yield)
#' f3 <- fit_legacy_splitplot(d3, "log_yield", "block", "variety", "nitrogen")
#' splitplot_anova(f3)
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Gomez, K. A. and Gomez, A. A. (1984). *Statistical Procedures
#' for Agricultural Research*, 2nd edition. Wiley, New York.
splitplot_anova <- function(object) {
  if (!inherits(object,"aovlist")) stop("object must be an aovlist from a split-plot analysis.",call.=FALSE)
  .mf_flatten_aov(object)
}

#' Compare legacy split-plot and mixed-model representations
#'
#' Fits the classical error-stratum ANOVA and the corresponding Gaussian mixed model. This is intended for balanced designs and teaching/auditing.
#' @param data Data frame.
#' @param response,block,whole,sub Column names.
#' @param REML Use REML for the mixed model.
#' @return A list containing legacy and `lme4` fits plus fixed and variance-component summaries.
#' @export
#' @examples
#' # Scenario 1: canonical REML comparison on the teaching split-plot
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d1 <- mixed_data("splitplot")
#'   x1 <- compare_legacy_mixed(d1, "yield", "block", "variety", "nitrogen")
#'   x1$fixed
#'   x1$variance
#' }
#' # Scenario 2: simulated balanced design with strong whole-plot variance
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(121)
#'   d2 <- expand.grid(block = factor(1:6),
#'                     irrigation = factor(c("rainfed", "drip")),
#'                     cultivar = factor(c("C1", "C2", "C3")))
#'   d2$yield <- 40 + 6 * (d2$irrigation == "drip") +
#'     c(0, 2, 5)[d2$cultivar] +
#'     rnorm(12, 0, 3)[interaction(d2$block, d2$irrigation)] +
#'     rnorm(nrow(d2), 0, 1)
#'   x2 <- compare_legacy_mixed(d2, "yield", "block", "irrigation", "cultivar")
#'   head(x2$legacy_anova)
#'   x2$variance
#' }
#' # Scenario 3: ML fit with factor-coded nitrogen doses
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   d3 <- mixed_data("splitplot")
#'   d3$nitrogen_f <- factor(d3$nitrogen)
#'   x3 <- compare_legacy_mixed(d3, "yield", "block", "variety", "nitrogen_f",
#'                              REML = FALSE)
#'   x3$fixed
#' }
#' @references
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
#'
#' Littell, R. C., Milliken, G. A., Stroup, W. W.,
#' Wolfinger, R. D. and Schabenberger, O. (2006). *SAS for Mixed
#' Models*, 2nd edition. SAS Institute, Cary, NC.
compare_legacy_mixed <- function(data,response,block,whole,sub,REML=TRUE) {
  .mf_need("lme4","legacy-to-mixed comparison")
  legacy <- fit_legacy_splitplot(data,response,block,whole,sub)
  f <- stats::as.formula(paste(.mf_bt(response),"~",.mf_bt(whole),"*",.mf_bt(sub),"+ (1|",.mf_bt(block),") + (1|",.mf_bt(block),":",.mf_bt(whole),")"))
  environment(f) <- asNamespace("lme4")
  mm <- .mf_fit(quote(lme4::lmer),f,data,REML=REML)
  list(legacy=legacy,mixed=.mf_wrap(mm,"lme4",data=data,specification=list(design="splitplot")),
       legacy_anova=splitplot_anova(legacy),fixed=.mf_tidy_fixed(mm),variance=.mf_tidy_varcorr(mm))
}

#' Fit a classical split-split-plot ANOVA
#' @param data Data frame.
#' @param response,block,whole,sub,subsub Column names for the three treatment strata.
#' @return An `aovlist` object.
#' @export
#' @examples
#' # Scenario 1: simulated three-stratum design, 4 blocks x 2 x 3 x 2
#' library(mixedFlowR)
#' set.seed(131)
#' d1 <- expand.grid(block = factor(1:4), whole = factor(c("W1", "W2")),
#'                   sub = factor(c("S1", "S2", "S3")),
#'                   subsub = factor(c("A", "B")))
#' d1$y <- 20 + 3 * (d1$whole == "W2") + c(0, 2, 4)[d1$sub] +
#'   1.5 * (d1$subsub == "B") + rnorm(nrow(d1), 0, 1)
#' fit_legacy_splitsplit(d1, "y", "block", "whole", "sub", "subsub")
#' # Scenario 2: agronomic strata: irrigation / variety / harvest stage
#' library(mixedFlowR)
#' set.seed(132)
#' d2 <- expand.grid(block = factor(1:5),
#'                   irrigation = factor(c("rainfed", "drip", "sprinkler")),
#'                   variety = factor(c("V1", "V2")),
#'                   stage = factor(c("early", "late")))
#' d2$yield <- 35 + c(0, 6, 4)[d2$irrigation] + 3 * (d2$variety == "V2") -
#'   2 * (d2$stage == "late") + rnorm(nrow(d2), 0, 1.5)
#' fit_legacy_splitsplit(d2, "yield", "block", "irrigation", "variety", "stage")
#' # Scenario 3: five blocks, 2 x 2 x 3 strata, log response
#' library(mixedFlowR)
#' set.seed(133)
#' d3 <- expand.grid(block = factor(1:5), tillage = factor(c("conv", "no-till")),
#'                   cover = factor(c("bare", "mulch")),
#'                   dose = factor(c("low", "mid", "high")))
#' d3$log_yield <- 3.5 + 0.2 * (d3$tillage == "no-till") +
#'   0.15 * (d3$cover == "mulch") + c(0, 0.2, 0.35)[d3$dose] +
#'   rnorm(nrow(d3), 0, 0.12)
#' fit_legacy_splitsplit(d3, "log_yield", "block", "tillage", "cover", "dose")
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Gomez, K. A. and Gomez, A. A. (1984). *Statistical Procedures
#' for Agricultural Research*, 2nd edition. Wiley, New York.
fit_legacy_splitsplit <- function(data,response,block,whole,sub,subsub) {
  vars<-c(response,block,whole,sub,subsub); if(length(setdiff(vars,names(data)))) stop("One or more variables are missing.",call.=FALSE)
  f<-stats::as.formula(paste(.mf_bt(response),"~",.mf_bt(whole),"*",.mf_bt(sub),"*",.mf_bt(subsub),"+ Error(",.mf_bt(block),"/",.mf_bt(whole),"/",.mf_bt(sub),")"))
  stats::aov(f,data=data)
}

#' Fit a classical strip-plot ANOVA
#' @param data Data frame.
#' @param response,block,strip_a,strip_b Column names.
#' @return An `aovlist` object with separate block-by-strip error strata.
#' @export
#' @examples
#' # Scenario 1: simulated strip-plot, 5 blocks x 3 strips x 2 strips
#' library(mixedFlowR)
#' set.seed(141)
#' d1 <- expand.grid(block = factor(1:5), strip_a = factor(c("a1", "a2", "a3")),
#'                   strip_b = factor(c("b1", "b2")))
#' d1$y <- 10 + c(0, 1, 3)[d1$strip_a] + 2 * (d1$strip_b == "b2") +
#'   rnorm(nrow(d1), 0, 1)
#' fit_legacy_stripplot(d1, "y", "block", "strip_a", "strip_b")
#' # Scenario 2: tillage strips crossed with fertilizer strips, 4 blocks
#' library(mixedFlowR)
#' set.seed(142)
#' d2 <- expand.grid(block = factor(1:4),
#'                   tillage = factor(c("conv", "no-till")),
#'                   fertilizer = factor(c("F0", "F1", "F2", "F3")))
#' d2$yield <- 45 + 3 * (d2$tillage == "no-till") +
#'   c(0, 4, 7, 8)[d2$fertilizer] + rnorm(nrow(d2), 0, 2)
#' fit_legacy_stripplot(d2, "yield", "block", "tillage", "fertilizer")
#' # Scenario 3: strong strip interaction, six blocks
#' library(mixedFlowR)
#' set.seed(143)
#' d3 <- expand.grid(block = factor(1:6), sowing = factor(c("early", "late")),
#'                   variety = factor(c("V1", "V2", "V3")))
#' d3$yield <- 50 + 4 * (d3$sowing == "late") * (d3$variety == "V3") +
#'   c(0, 2, 5)[d3$variety] + rnorm(nrow(d3), 0, 1.5)
#' fit_legacy_stripplot(d3, "yield", "block", "sowing", "variety")
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
fit_legacy_stripplot <- function(data,response,block,strip_a,strip_b) {
  vars<-c(response,block,strip_a,strip_b); if(length(setdiff(vars,names(data)))) stop("One or more variables are missing.",call.=FALSE)
  f<-stats::as.formula(paste(.mf_bt(response),"~",.mf_bt(strip_a),"*",.mf_bt(strip_b),"+ Error(",.mf_bt(block)," + ",.mf_bt(block),":",.mf_bt(strip_a)," + ",.mf_bt(block),":",.mf_bt(strip_b),")"))
  stats::aov(f,data=data)
}
