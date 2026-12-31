#' Fit a P-spline spatial field-trial model
#' @param data Field-trial data.
#' @param response Response column.
#' @param genotype Genotype/treatment column.
#' @param col,row Numeric field coordinates.
#' @param fixed Optional fixed design term: a one-sided formula (`~ block`) or the name(s) of design columns.
#' @param random Optional random design term: a one-sided formula (`~ block`) or the name(s) of design columns.
#' @param genotype_as_random Treat genotype as random.
#' @param nseg Number of P-spline segments in each direction.
#' @param ... Additional `SpATS::SpATS` arguments.
#' @return A `mixedflow_fit`.
#' @export
#' @examples
#' # Example 1: absent SpATS is a clear error, never a substitute fit
#' # (with SpATS installed, this same call fits the field model)
#' library(mixedFlowR)
#' set.seed(501)
#' s1 <- expand.grid(col = 1:12, row = 1:8)
#' s1$genotype <- factor(sample(rep(sprintf("G%02d", 1:24), each = 4)))
#' s1$block <- factor(rep(1:4, each = 24))
#' s1$yield <- 40 + 0.4 * s1$col - 0.3 * s1$row +
#'   rnorm(24, 0, 1.5)[s1$genotype] + rnorm(nrow(s1), 0, 1)
#' tryCatch(mixed_spatial_field(s1, "yield", "genotype", "col", "row",
#'                              random = ~block),
#'          error = function(e) conditionMessage(e))
#' # Example 2: genotype fixed, blocks random, P-spline spatial trend
#' # (dontrun: needs the SpATS package)
#' library(mixedFlowR)
#' set.seed(502)
#' s2 <- expand.grid(col = 1:12, row = 1:8)
#' s2$genotype <- factor(sample(rep(sprintf("G%02d", 1:24), each = 4)))
#' s2$block <- factor(rep(1:4, each = 24))
#' s2$yield <- 40 + 0.4 * s2$col - 0.3 * s2$row +
#'   rnorm(24, 0, 1.5)[s2$genotype] + rnorm(nrow(s2), 0, 1)
#' \dontrun{
#'   mixed_spatial_field(s2, "yield", "genotype", "col", "row",
#'                       random = ~block)
#' }
#' # Example 3: genotype random, blocks fixed, finer spatial basis
#' # (dontrun: needs the SpATS package)
#' library(mixedFlowR)
#' set.seed(503)
#' s3 <- expand.grid(col = 1:16, row = 1:10)
#' s3$genotype <- factor(sample(rep(sprintf("G%02d", 1:40), each = 4)))
#' s3$block <- factor(rep(1:4, each = 40))
#' s3$yield <- 38 + 0.3 * s3$col + 0.2 * s3$row +
#'   rnorm(40, 0, 2)[s3$genotype] + rnorm(nrow(s3), 0, 1)
#' \dontrun{
#'   mixed_spatial_field(s3, "yield", "genotype", "col", "row",
#'                       fixed = ~block, genotype_as_random = TRUE,
#'                       nseg = c(8, 10))
#' }
#' @references
#' Rodriguez-Alvarez, M. X., Boer, M. P., van Eeuwijk, F. A. and
#' Eilers, P. H. C. (2018). Correcting for spatial heterogeneity in
#' plant breeding experiments with P-splines. *Spatial Statistics*,
#' 23, 52--71. \doi{10.1016/j.spasta.2017.10.003}
mixed_spatial_field <- function(data,response,genotype,col,row,fixed=NULL,random=NULL,genotype_as_random=FALSE,nseg=c(6,6),...) {
  .mf_need("SpATS","P-spline spatial field-trial models"); spatial<-stats::as.formula(paste("~ PSANOVA(",.mf_bt(col),",",.mf_bt(row),", nseg=c(",paste(nseg,collapse=","),"))"),env=asNamespace("SpATS"))
  fixed<-.mf_rhs_formula(fixed,data,"fixed"); random<-.mf_rhs_formula(random,data,"random")
  fit<-.mf_capture_fit(SpATS::SpATS(response=response,genotype=genotype,genotype.as.random=genotype_as_random,spatial=spatial,fixed=fixed,random=random,data=data,...))
  .mf_wrap(fit,"SpATS",match.call(),data,specification=list(coordinates=c(col,row),genotype=genotype,nseg=nseg))
}

#' Extract and plot the fitted SpATS spatial surface
#' @param object `SpATS` or wrapped field-trial fit.
#' @param grid Number of grid points in x and y directions.
#' @return A list containing grid data and a publication-ready heat map.
#' @export
#' @examples
#' # Example 1: a non-SpATS object is rejected with a clear message
#' library(mixedFlowR)
#' set.seed(504)
#' s1 <- expand.grid(col = 1:12, row = 1:8)
#' s1$genotype <- factor(sample(rep(sprintf("G%02d", 1:24), each = 4)))
#' s1$yield <- 40 + 0.4 * s1$col - 0.3 * s1$row + rnorm(nrow(s1), 0, 1)
#' tryCatch(mixed_spatial_surface(lm(yield ~ genotype, data = s1)),
#'          error = function(e) conditionMessage(e))
#' # Example 2: default 50 x 50 fitted spatial surface and heat map
#' # (dontrun: needs the SpATS package)
#' library(mixedFlowR)
#' set.seed(505)
#' s2 <- expand.grid(col = 1:12, row = 1:8)
#' s2$genotype <- factor(sample(rep(sprintf("G%02d", 1:24), each = 4)))
#' s2$block <- factor(rep(1:4, each = 24))
#' s2$yield <- 40 + 0.4 * s2$col - 0.3 * s2$row +
#'   rnorm(24, 0, 1.5)[s2$genotype] + rnorm(nrow(s2), 0, 1)
#' \dontrun{
#'   m2 <- mixed_spatial_field(s2, "yield", "genotype", "col", "row",
#'                             random = ~block)
#'   surf2 <- mixed_spatial_surface(m2)
#'   head(surf2$data)
#'   surf2$plot
#' }
#' # Example 3: compact grid from a genotype-random field model
#' # (dontrun: needs the SpATS package)
#' library(mixedFlowR)
#' set.seed(506)
#' s3 <- expand.grid(col = 1:16, row = 1:10)
#' s3$genotype <- factor(sample(rep(sprintf("G%02d", 1:40), each = 4)))
#' s3$block <- factor(rep(1:4, each = 40))
#' s3$yield <- 38 + 0.3 * s3$col + 0.2 * s3$row +
#'   rnorm(40, 0, 2)[s3$genotype] + rnorm(nrow(s3), 0, 1)
#' \dontrun{
#'   m3 <- mixed_spatial_field(s3, "yield", "genotype", "col", "row",
#'                             random = ~block,
#'                             genotype_as_random = TRUE)
#'   surf3 <- mixed_spatial_surface(m3, grid = c(20, 20))
#'   range(surf3$data$trend)
#' }
#' @references
#' Rodriguez-Alvarez, M. X., Boer, M. P., van Eeuwijk, F. A. and
#' Eilers, P. H. C. (2018). Correcting for spatial heterogeneity in
#' plant breeding experiments with P-splines. *Spatial Statistics*,
#' 23, 52--71. \doi{10.1016/j.spasta.2017.10.003}
mixed_spatial_surface <- function(object,grid=c(50,50)) {
  .mf_need("SpATS","spatial-trend prediction"); m<-.mf_model(object); z<-SpATS::obtain.spatialtrend(m,grid=grid); d<-expand.grid(x=z$col.p,y=z$row.p); d$trend<-as.vector(t(z$fit))
  p<-ggplot2::ggplot(d,ggplot2::aes(x=.data$x,y=.data$y,fill=.data$trend))+ggplot2::geom_raster()+ggplot2::scale_fill_viridis_c()+ggplot2::coord_equal()+.mf_theme()+ggplot2::labs(x="Field x",y="Field y",fill="Spatial trend")
  list(data=d,plot=p,native=z)
}

#' Fit a multi-environment mixed model with sommer
#' @param fixed Fixed-effects formula.
#' @param random Random-effects formula.
#' @param data Multi-environment data.
#' @param rcov Residual covariance formula; defaults to `~units`.
#' @param solver `mmes` (recommended for many sparse mixed-model problems) or `mmer`.
#' @param ... Additional `sommer` arguments.
#' @param response,genotype,environment Optional column names; when all
#'   three are supplied a joint MET audit (connectivity, replication,
#'   heterogeneous within-cell variance, leave-one-environment-out
#'   sensitivity, cell-mean stability and named heritability) is attached
#'   as `$met_audit`. No environment is ever excluded by a CV or
#'   replication rule.
#' @param audit Attach the MET audit when the three columns are declared.
#' @param rep Optional replicate/block column name recorded in the audit.
#' @return A `mixedflow_fit`, with `$met_audit` when declared.
#' @details Heterogeneous residual variance across environments and
#'   genotype-by-environment covariance structures are fitted by
#'   [mixed_gxe()] (glmmTMB diagonal/unstructured with environment-specific
#'   dispersion, lme4 compound symmetry, or sommer factor-analytic).
#'   New `mixed_joint_*` functions remain a separate approval gate and are
#'   not part of this API.
#' @export
#' @examples
#' # Example 1: a partial MET audit declaration is refused outright
#' library(mixedFlowR)
#' set.seed(507)
#' d1 <- expand.grid(genotype = factor(sprintf("G%02d", 1:10)),
#'                   environment = factor(paste0("E", 1:4)), rep = 1:2)
#' d1$yield <- 35 + c(0, 3, 6, 2)[d1$environment] +
#'   rnorm(10, 0, 2)[d1$genotype] + rnorm(nrow(d1), 0, 1.2)
#' tryCatch(mixed_met(yield ~ environment, ~genotype, d1,
#'                    response = "yield", genotype = "genotype"),
#'          error = function(e) conditionMessage(e))
#' # Example 2: environment fixed, genotype random, MET audit attached
#' # (dontrun: needs the sommer package)
#' library(mixedFlowR)
#' set.seed(508)
#' d2 <- expand.grid(genotype = factor(sprintf("G%02d", 1:12)),
#'                   environment = factor(paste0("E", 1:5)), rep = 1:3)
#' ge2 <- matrix(rnorm(12 * 5, 0, 1.5), 12, 5)
#' d2$yield <- 40 + c(0, 3, 6, 2, 8)[d2$environment] +
#'   ge2[cbind(d2$genotype, d2$environment)] + rnorm(nrow(d2), 0, 1.2)
#' \dontrun{
#'   f2 <- mixed_met(yield ~ environment, ~genotype, d2,
#'                   response = "yield", genotype = "genotype",
#'                   environment = "environment", rep = "rep")
#'   f2$met_audit$environment_table
#' }
#' # Example 3: genotype and environment random, legacy dense solver
#' # (dontrun: needs the sommer package)
#' library(mixedFlowR)
#' set.seed(509)
#' d3 <- expand.grid(genotype = factor(sprintf("G%02d", 1:10)),
#'                   environment = factor(paste0("E", 1:4)), rep = 1:2)
#' d3$yield <- 35 + rnorm(4, 0, 3)[d3$environment] +
#'   rnorm(10, 0, 2)[d3$genotype] + rnorm(nrow(d3), 0, 1.2)
#' \dontrun{
#'   mixed_met(yield ~ 1, ~genotype + environment, d3, solver = "mmer",
#'             response = "yield", genotype = "genotype",
#'             environment = "environment")
#' }
#' @references
#' Smith, A. B., Cullis, B. R. and Thompson, R. (2001). Analyzing variety
#' by environment data using multiplicative mixed models and adjustments
#' for spatial field trend. *Biometrics*, 57(4), 1138--1147.
#' \doi{10.1111/j.0006-341X.2001.01138.x}
#'
#' Cullis, B. R., Smith, A. B. and Coombes, N. E. (2006). On the design of
#' early generation variety trials with correlated data. *Journal of
#' Agricultural, Biological, and Environmental Statistics*, 11(4),
#' 381--393. \doi{10.1198/108571106X154443}
#'
#' Covarrubias-Pazaran, G. (2016). Genome-assisted prediction of
#' quantitative traits using the R package sommer. *PLoS ONE*, 11(6),
#' e0156744. \doi{10.1371/journal.pone.0156744}
mixed_met <- function(fixed,random,data,rcov=~units,solver=c("mmes","mmer"),...,
                      response=NULL,genotype=NULL,environment=NULL,
                      audit=TRUE,rep=NULL) {
  declared <- c(!is.null(response),!is.null(genotype),!is.null(environment))
  if (any(declared) && !all(declared))
    stop("Declare response, genotype and environment together for the MET audit, or none of them.",call.=FALSE)
  met_audit <- if (all(declared) && isTRUE(audit))
    .mf_met_audit(data,response,genotype,environment,rep) else NULL
  .mf_need("sommer","multi-environment mixed models"); solver<-match.arg(solver); fit<-.mf_capture_fit(.mf_with_attached(c("sommer","enhancer"), if(solver=="mmes") sommer::mmes(fixed=fixed,random=random,rcov=rcov,data=data,...) else sommer::mmer(fixed=fixed,random=random,rcov=rcov,data=data,...)))
  out <- .mf_wrap(fit,"sommer",match.call(),data,specification=list(solver=solver,random=random,rcov=rcov))
  if (!is.null(met_audit)) out <- .mf_met_attach(out,met_audit)
  out
}

#' Fit genotype-by-environment covariance models (joint MET)
#' @param data Multi-environment data.
#' @param response Response column.
#' @param genotype Genotype column.
#' @param environment Environment column.
#' @param model `diagonal` (environment-specific GxE variances, no GxE
#'   covariance), `unstructured` (full GxE covariance across
#'   environments), reduced-rank factor-analytic (`fa`, sommer only), or
#'   `compound` (genotype + genotype-by-environment intercepts, lme4).
#' @param nPC Number of retained factors for `fa`.
#' @param ... Additional engine arguments.
#' @param engine `sommer` (default, preserved), `glmmTMB` (diagonal or
#'   unstructured GxE covariance for genotypes across environments), or
#'   `lme4` (compound symmetry). Factor-analytic reduced rank requires
#'   sommer; requesting it elsewhere is a clear error, never a silent
#'   approximation.
#' @param residual `homogeneous` (default, preserved) or
#'   `heterogeneous`: environment-specific residual dispersion
#'   (glmmTMB `dispformula`). Choose by REML likelihood comparison of the
#'   fitted models, not by deleting environments.
#' @param audit Attach the joint MET audit as `$met_audit` (connectivity,
#'   replication, heterogeneity, LOEO sensitivity, stability, named
#'   heritability; `few_environments` flag below 8 environments).
#' @param rep Optional replicate/block column name recorded in the audit.
#' @return A `mixedflow_fit` with `$met_audit`; when BLUP GxE effects are
#'   extractable, `$met_audit$waasb` carries WAASB stability.
#' @details Environment is fixed and genotype effects are random, so
#'   genotype predictions borrow strength across environments through the
#'   fitted GxE covariance. Stability on cell means (Finlay-Wilkinson
#'   slope, Wricke ecovalence, WAAS) is descriptive and labelled as such;
#'   WAASB uses BLUP interaction effects. Heritability definitions
#'   (entry-mean variance ratio, Cullis generalized, Piepho-Moehring) are
#'   named and not interchangeable. No environment is excluded by any
#'   CV/replication cutoff; leave-one-environment-out is sensitivity only.
#' @export
#' @examples
#' # Example 1: diagonal GxE, heterogeneous residual by environment
#' library(mixedFlowR)
#' set.seed(510)
#' d1 <- expand.grid(genotype = factor(sprintf("G%02d", 1:12)),
#'                   environment = factor(paste0("E", 1:5)), rep = 1:3)
#' ge1 <- matrix(rnorm(12 * 5, 0, 1.5), 12, 5)
#' d1$yield <- 40 + c(0, 3, 6, 2, 8)[d1$environment] +
#'   ge1[cbind(d1$genotype, d1$environment)] +
#'   rnorm(nrow(d1), 0, c(1, 1.5, 2.5, 1.2, 3)[d1$environment])
#' if (requireNamespace("glmmTMB", quietly = TRUE)) {
#'   f1 <- mixed_gxe(d1, "yield", "genotype", "environment", "diagonal",
#'                   engine = "glmmTMB", residual = "heterogeneous",
#'                   rep = "rep")
#'   f1$met_audit$environment_table
#'   head(tidy(f1, component = "met"))
#' }
#' # Example 2: compound symmetry with missing cells (design gaps kept)
#' library(mixedFlowR)
#' set.seed(511)
#' d2 <- expand.grid(genotype = factor(sprintf("G%02d", 1:9)),
#'                   environment = factor(paste0("E", 1:6)), rep = 1:2)
#' d2$yield <- 30 + c(0, 2, 5, 1, 6, 3)[d2$environment] +
#'   rnorm(9, 0, 2)[d2$genotype] + rnorm(nrow(d2), 0, 1.2)
#' d2 <- d2[!(d2$genotype %in% c("G01", "G02") &
#'              d2$environment == "E6"), ]
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   f2 <- mixed_gxe(d2, "yield", "genotype", "environment", "compound",
#'                   engine = "lme4")
#'   f2$met_audit[c("complete", "cells_missing", "connected",
#'                  "few_environments", "exclusion_rule")]
#' }
#' # Example 3: reduced-rank factor-analytic GxE covariance (default)
#' # (dontrun: needs the sommer package)
#' library(mixedFlowR)
#' set.seed(512)
#' d3 <- expand.grid(genotype = factor(sprintf("G%02d", 1:24)),
#'                   environment = factor(paste0("E", 1:4)), rep = 1:3)
#' u3 <- rnorm(24, 0, 2)
#' v3 <- rnorm(24, 0, 1)
#' d3$yield <- 35 + c(0, 4, 7, 3)[d3$environment] +
#'   u3[d3$genotype] * c(1, 0.8, 0.5, 0.9)[d3$environment] +
#'   v3[d3$genotype] * c(0.2, 0.5, 1, 0.3)[d3$environment] +
#'   rnorm(nrow(d3), 0, 1.2)
#' \dontrun{
#'   f3 <- mixed_gxe(d3, "yield", "genotype", "environment", "fa",
#'                   nPC = 2, engine = "sommer", rep = "rep")
#'   f3$met_audit$heritability
#' }
#' @references
#' Smith, A. B., Cullis, B. R. and Thompson, R. (2001). Analyzing variety
#' by environment data using multiplicative mixed models and adjustments
#' for spatial field trend. *Biometrics*, 57(4), 1138--1147.
#' \doi{10.1111/j.0006-341X.2001.01138.x}
#'
#' Finlay, K. W. and Wilkinson, G. N. (1963). The analysis of adaptation
#' in a plant-breeding programme. *Australian Journal of Agricultural
#' Research*, 14(6), 742--754. \doi{10.1071/AR9630742}
#'
#' Wricke, G. (1962). Ueber eine Methode zur Erfassung der oekologischen
#' Streubreite in Feldversuchen. *Zeitschrift fuer Pflanzenzuechtung*,
#' 47, 92--96.
#'
#' Olivoto, T. et al. (2019). Mean performance and stability in
#' multi-environment trials I: Combining features of AMMI and BLUP
#' techniques. *Agronomy Journal*, 111(6), 2949--2960.
#' \doi{10.2134/agronj2019.03.0220}
#'
#' Piepho, H.-P. and Moehring, J. (2007). Computing heritability and
#' selection response from unbalanced plant breeding trials. *Genetics*,
#' 177(3), 1881--1888. \doi{10.1534/genetics.107.074229}
#'
#' Covarrubias-Pazaran, G. (2016). Genome-assisted prediction of
#' quantitative traits using the R package sommer. *PLoS ONE*, 11(6),
#' e0156744. \doi{10.1371/journal.pone.0156744}
mixed_gxe <- function(data,response,genotype,environment,model=c("fa","diagonal","unstructured","compound"),nPC=2,...,
                      engine=c("sommer","glmmTMB","lme4"),
                      residual=c("homogeneous","heterogeneous"),
                      audit=TRUE,rep=NULL) {
  model<-match.arg(model); engine<-match.arg(engine); residual<-match.arg(residual)
  met_audit <- if (isTRUE(audit))
    .mf_met_audit(data,response,genotype,environment,rep) else NULL
  if (engine=="glmmTMB") {
    .mf_need("glmmTMB","GxE covariance models")
    if (model=="fa")
      stop("Reduced-rank factor-analytic GxE requires engine='sommer'; glmmTMB diagonal/unstructured are not silent approximations of FA.",call.=FALSE)
    if (model=="compound")
      stop("Compound symmetry is engine='lme4' (model='compound'); glmmTMB fits diagonal/unstructured GxE covariance.",call.=FALSE)
    d <- data
    d[[genotype]] <- factor(d[[genotype]]); d[[environment]] <- factor(d[[environment]])
    struct <- if (model=="diagonal") "diag" else "us"
    form <- stats::as.formula(sprintf("%s ~ %s + %s(%s + 0 | %s)",
      .mf_bt(response), .mf_bt(environment), struct,
      .mf_bt(environment), .mf_bt(genotype)))
    disp <- if (residual=="heterogeneous")
      stats::as.formula(paste("~", .mf_bt(environment))) else ~1
    fit <- .mf_capture_fit(glmmTMB::glmmTMB(form, data=d, dispformula=disp, ...))
    out <- .mf_wrap(fit,"glmmTMB",match.call(),data,
      specification=list(gxe=model,genotype=genotype,environment=environment,
                         residual=residual,formula=form,dispformula=disp))
    if (!is.null(met_audit)) {
      re <- tryCatch(glmmTMB::ranef(fit)$cond[[genotype]],
                     error=function(e) NULL)
      if (!is.null(re)) { met_audit$waasb <- .mf_met_waasb(re); if (is.null(met_audit$waasb)) met_audit$waasb_note <- "WAASB not computed: BLUP GxE effects are zero/degenerate (singular GxE variance) or incomplete" }
      out <- .mf_met_attach(out,met_audit)
    }
    return(out)
  }
  if (engine=="lme4") {
    .mf_need("lme4","GxE compound-symmetry models")
    if (model!="compound")
      stop("lme4 fits model='compound' (genotype + genotype-by-environment intercepts); diagonal/unstructured/FA GxE covariance needs glmmTMB or sommer.",call.=FALSE)
    if (residual=="heterogeneous")
      stop("Heterogeneous residual by environment needs engine='glmmTMB' (dispformula); lme4 residual variance is homogeneous.",call.=FALSE)
    d <- data
    d[[genotype]] <- factor(d[[genotype]]); d[[environment]] <- factor(d[[environment]])
    d$.mf_ge <- interaction(d[[genotype]], d[[environment]], drop=TRUE)
    form <- stats::as.formula(sprintf("%s ~ %s + (1 | %s) + (1 | .mf_ge)",
      .mf_bt(response), .mf_bt(environment), .mf_bt(genotype)))
    fit <- .mf_capture_fit(lme4::lmer(form, data=d, ...))
    out <- .mf_wrap(fit,"lme4",match.call(),data,
      specification=list(gxe=model,genotype=genotype,environment=environment,
                         residual=residual,formula=form))
    if (!is.null(met_audit)) {
      re <- tryCatch(lme4::ranef(fit)$.mf_ge, error=function(e) NULL)
      if (!is.null(re)) {
        parts <- strsplit(rownames(re), ".", fixed=TRUE)
        gm <- tapply(re[,1L], list(vapply(parts,`[[`,"",1L),
                                   vapply(parts,`[[`,"",2L)), mean)
        met_audit$waasb <- .mf_met_waasb(gm); if (is.null(met_audit$waasb)) met_audit$waasb_note <- "WAASB not computed: BLUP GxE effects are zero/degenerate (singular GxE variance) or incomplete"
      }
      out <- .mf_met_attach(out,met_audit)
    }
    return(out)
  }
  if (model=="compound")
    stop("Compound symmetry is engine='lme4'; sommer fits diagonal/unstructured/FA GxE covariance.",call.=FALSE)
  if (residual=="heterogeneous")
    stop("Heterogeneous residual by environment is implemented for engine='glmmTMB' (dispformula); declare it there instead of silently fitting homogeneous sommer rcov.",call.=FALSE)
  .mf_need("sommer","GxE covariance models"); fixed<-stats::as.formula(paste(.mf_bt(response),"~",.mf_bt(environment)))
  attached<-character(0)
  on.exit(for(p in rev(attached)) try(detach(paste0("package:",p),character.only=TRUE,unload=FALSE),silent=TRUE),add=TRUE)
  for(p in c("sommer","enhancer")) {
    .mf_need(p,"native formula evaluation")
    if(!paste0("package:",p) %in% search()) {
      suppressPackageStartupMessages(attachNamespace(asNamespace(p))); attached<-c(attached,p)
    }
  }
  ..mf_H<-NULL
  if(model=="fa") {
    ..mf_H<-tapply(data[[response]],list(data[[genotype]],data[[environment]]),mean,na.rm=TRUE)
    if(anyNA(..mf_H)) stop("The reduced-rank (factor-analytic) model needs every genotype observed in every environment. Combinations without data are design gaps; use model='diagonal' or complete the trial before requesting latent factors.",call.=FALSE)
    if(nPC>ncol(..mf_H)) stop(sprintf("nPC=%d exceeds the %d environments available; the number of latent factors cannot exceed the number of features.",nPC,ncol(..mf_H)),call.=FALSE)
  }
  rand_text<-switch(model,
    diagonal=paste0("~ vsm(dsm(",.mf_bt(environment),"), ism(",.mf_bt(genotype),"))"),
    unstructured=paste0("~ vsm(usm(",.mf_bt(environment),"), ism(",.mf_bt(genotype),"))"),
    fa=paste0("~ vsm(usm(rrm(",.mf_bt(environment),", ..mf_H, nPC=",nPC,")), ism(",.mf_bt(genotype),"))"))
  random<-stats::as.formula(rand_text); environment(random)<-environment()
  fit<-.mf_capture_fit(sommer::mmes(fixed=fixed,random=random,rcov=~units,data=data,...))
  out <- .mf_wrap(fit,"sommer",match.call(),data,specification=list(gxe=model,nPC=nPC,genotype=genotype,environment=environment,residual=residual))
  if (!is.null(met_audit)) out <- .mf_met_attach(out,met_audit)
  out
}
