#' Create publication-oriented tables from mixed-model results
#' @param object Fitted model or mixedFlowR result. For publication, a named list of complete audited factorial tables.
#' @param component Table component: fixed effects, random effects, ANOVA, EMMs, bootstrap, diagnostics, comparison, factorial, contrasts, publication, or intervals.
#' @param format Output format: `data.frame`, `markdown`, `latex`, `html`, `flextable`, `word`, or `excel`.
#' @param digits Number of displayed digits for rendered tables.
#' @param caption Optional table caption.
#' @param language Optional notes language (`pt`, `en`, or `none`). Defaults to Portuguese for new components and file exports, otherwise none.
#' @param notes Attach interpretive notes; display in captions for markup, in flextable footers and in Excel Notes. HTML/LaTeX notes require knitr >= 1.52. Defaults to TRUE.
#' @param layout Long or wide presentation for `component="publication"`; each response retains its own inference family.
#' @param columns Optional ordered display-column names. Factorial keys must be retained. Excel includes the original source tables.
#' @param file Output path for `format="word"` (.docx) or `format="excel"` (.xlsx).
#' @param overwrite Explicit permission to overwrite an existing file. Defaults to FALSE.
#' @param style Presentation style: `plain` (default, unchanged) or `journal` (booktabs rules and, in rendered formats, estimate and interval combined in one `Estimate [CI]` column; the data-frame output keeps the authoritative separate numeric columns and only records the style).
#' @param ... For random effects, opt into standardized variance reporting with `ci`, `level`, `B`, `seed`, `proportions`, `shared_groups` and `design_check`. For fixed effects, opt into enhanced inference with `ddf`, `ci` (wald, profile, bootstrap), `level`, `scale` (link, response, both), `B`, `seed`, and `design_check`. Without arguments the legacy coefficient table is retained. For ANOVA, arguments to [mixed_anova()]. For EMMs, arguments to [mixed_emmeans()]. For factorial tables, arguments to [mixed_cld()] with explicit factors. For contrasts, arguments to [mixed_contrasts()] with explicit focal factor. For intervals, use `interval_component` and the forest arguments (including `ci`, `B`, `min_valid`).
#' @return A data frame with class `mixedflow_table`, a `knitr_kable`, a `flextable`, or invisibly the path of an exported file, depending on `format`.
#' @details The data-frame output remains the authoritative numerical object.
#' Rendered formats are communication layers and do not change estimates or
#' uncertainty. Standardized random reports distinguish variance, SD,
#' covariance and correlation by model component, name the estimand and
#' scale of every row, and name the singularity boundary pattern. Constant
#' VPC and pair ICC are restricted to Gaussian unweighted random-intercept
#' lmer models and are adjusted (conditional on fixed effects), not
#' null-model shares. Bootstrap support depends on estimand and motor;
#' insufficient valid replicates withhold intervals.
#' @export
#' @examples
#' # Example 1: fixed effects as a reusable data frame (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(31)
#'   d1 <- expand.grid(subject = factor(1:15), time = 0:4)
#'   d1$y <- 5 + 0.5 * d1$time + rnorm(15, 0, 1)[d1$subject] +
#'     rnorm(nrow(d1), 0, 0.5)
#'   m1 <- mixed_fit(y ~ time + (1 | subject), d1)
#'   mixed_table(m1, "fixed")
#' }
#' # Example 2: named random estimands with proportions (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(32)
#'   d2 <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
#'   d2$y <- 10 + c(0, 2, 4)[d2$trt] + rnorm(8, 0, 1.5)[d2$block] +
#'     rnorm(nrow(d2), 0, 1)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   mixed_table(m2, "random", proportions = TRUE, shared_groups = "block",
#'               language = "en")
#' }
#' # Example 3: marginal means table (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE)) {
#'   set.seed(33)
#'   d3 <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
#'   d3$y <- 10 + 2 * (d3$trt == "b") + rnorm(6, 0, 1)[d3$block] +
#'     rnorm(nrow(d3), 0, 1)
#'   m3 <- mixed_fit(y ~ trt + (1 | block), d3)
#'   mixed_table(m3, "emmeans", specs = ~trt, language = "en")
#' }
#' @references
#' Nakagawa, S. and Schielzeth, H. (2013). A general and simple method for
#' obtaining R2 from generalized linear mixed-effects models. *Methods in
#' Ecology and Evolution*, 4(2), 133--142.
#' \doi{10.1111/j.2041-210X.2012.00261.x}
#'
#' Piepho, H.-P. and Moehring, J. (2007). Computing heritability and
#' selection response from unbalanced plant breeding trials. *Genetics*,
#' 177(3), 1881--1888. \doi{10.1534/genetics.107.074229}
#'
#' Fear, S. (2005). *Publication Quality Tables in LaTeX* (booktabs).
#' Comprehensive TeX Archive Network.
mixed_table <- function(object,component=c("fixed","random","anova","emmeans","bootstrap","diagnostics","comparison","factorial","contrasts","publication","intervals","met"),format=c("data.frame","markdown","latex","html","flextable","word","excel"),digits=3,caption=NULL,...,language=c("none","pt","en"),notes=TRUE,layout=c("long","wide"),columns=NULL,file=NULL,overwrite=FALSE,style=c("plain","journal")) {
  style <- match.arg(style)
  language_missing <- missing(language)
  language <- match.arg(language)
  if (!is.logical(notes) || length(notes)!=1L || is.na(notes)) stop("notes must be TRUE or FALSE.",call.=FALSE)
  component<-match.arg(component); format<-match.arg(format); layout<-match.arg(layout)
  if(language_missing && (component%in%c("factorial","contrasts","publication","intervals","met") || format%in%c("word","excel"))) language<-"pt"
  if(!is.numeric(digits)||length(digits)!=1L||!is.finite(digits)||digits!=floor(digits)||digits<0||digits>15) stop("digits must be an integer from 0 to 15.",call.=FALSE)
  if(!is.logical(overwrite)||length(overwrite)!=1L||is.na(overwrite)) stop("overwrite must be TRUE or FALSE.",call.=FALSE)
  if(!is.null(file)&&!format%in%c("word","excel")) stop("file is supported only for Word and Excel.",call.=FALSE)
  if(layout=="wide"&&component!="publication") stop("Wide layout requires component='publication'.",call.=FALSE)
  args<-list(...)
  if(component=="publication"&&length(args)) stop("Publication combines existing tables and takes no fitting or inference arguments.",call.=FALSE)
  z<-switch(component,
    intervals={if(any(names(args)%in%c("table_only","object","component","language"))) stop("Reserved interval-table arguments.",call.=FALSE); target<-args$interval_component %||% "fixed"; args$interval_component<-NULL; do.call(.mf_forest_plot,c(list(object=object,component=target,table_only=TRUE,language=if(language=="none") "en" else language),args))},
    factorial={if(is.null(args$factors)) stop("Declare factorial factors explicitly.",call.=FALSE); do.call(mixed_cld,c(list(object=object),args))},
    contrasts={if(is.null(args$factor)) stop("Declare a focal factor explicitly.",call.=FALSE); do.call(mixed_contrasts,c(list(object=object),args))},
    publication=.mf_publication_combine(object,layout,language),
    fixed={args<-list(...); if (!length(args)) .mf_tidy_fixed(object) else do.call(.mf_fixed_report,c(list(object=object),args))},
    random={args<-list(...); if (!length(args)) .mf_tidy_varcorr(object) else do.call(.mf_random_report,c(list(object=object),args))},
    anova={args<-list(...); if (!length(args)) mixed_anova(object,ddf="backend") else {
      a<-do.call(mixed_anova,c(list(object=object),args)); info<-attr(a,"inference")
      a$term<-rownames(a); a<-a[,c("term",setdiff(names(a),"term")),drop=FALSE]
      a$inference.method<-info$method; a$hypothesis<-info$hypothesis; a$design.status<-info$design_status
      attr(a,"inference")<-info; a
    }},
    emmeans=as.data.frame(do.call(mixed_emmeans,c(list(object=object),list(...)))),
    bootstrap={if(!inherits(object,"mixedflow_boot")) stop("A mixedflow_boot object is required.",call.=FALSE); if(!is.null(object$stability)) object$stability else if(!is.null(object$confint)) {ci<-object$confint; nm<-rownames(ci); if(is.null(nm)) nm<-names(object$t0); if(is.null(nm)) nm<-paste0("parameter",seq_len(nrow(ci))); if(!is.null(object$valid)) data.frame(parameter=nm,estimate=unname(object$t0),ci,valid.replicates=unname(object$valid),failed.replicates=unname(object$failed),ci.method=ifelse(is.finite(ci[,1L]),if(identical(object$statistic,"blup")) "parametric prediction-error (pointwise)" else paste0(object$method," ",if(!is.null(object$ci_info)) object$ci_info$method_used else object$interval," (pointwise)"),"withheld"),few.blocks=isTRUE(object$few_blocks),min.levels=if(is.null(object$min_levels)) NA_integer_ else object$min_levels,boundary.prop=if(!is.null(object$ci_info)) object$ci_info$boundary_prop else NA_real_,mcse.lower=if(!is.null(object$ci_info)) object$ci_info$mcse_lower else NA_real_,mcse.upper=if(!is.null(object$ci_info)) object$ci_info$mcse_upper else NA_real_,conf.level=object$level,scale=object$scale,design.status=object$design_status,row.names=NULL) else data.frame(parameter=nm,ci,row.names=NULL)} else as.data.frame(object$native)},
    diagnostics={x<-if(inherits(object,"mixedflow_diagnostics")) object else mixed_diagnose(object); data.frame(engine=x$engine,converged=x$converged,singular=x$singular,singular.pattern=if(is.null(x$singular_pattern)) NA_character_ else x$singular_pattern,message=paste(x$convergence_messages,collapse="; "))},
    met={if(is.null(object$met_audit)) stop("No MET audit on this fit; refit with mixed_gxe() or declared mixed_met().",call.=FALSE); tidy(object,component="met")},
    comparison=as.data.frame(object))
  if(component=="bootstrap" && !is.null(object$ledger)) attr(z,"bootstrap")<-list(B=object$B,seed=object$seed,level=object$level,ledger=object$ledger,rates=object$rates,scope=object$scope,execution=object$execution,adjust=object$adjust,alpha=object$alpha,ddf=object$ddf,test_scale=object$test_scale,ci_info=object$ci_info,few_blocks=object$few_blocks,min_levels=object$min_levels,wild=object$wild)
  metadata <- attributes(z)
  z<-as.data.frame(z,check.names=FALSE)
  for(k in setdiff(names(metadata),c("names","row.names","class"))) attr(z,k)<-metadata[[k]]
  if(is.null(caption)) caption<-paste("mixedFlowR",component,"table")
  if(!is.character(caption)||length(caption)!=1L||is.na(caption)) stop("caption must be one string.",call.=FALSE)
  class(z)<-unique(c("mixedflow_table",class(z))); attr(z,"caption")<-caption
  if(inherits(object,"mixedflow_fit")) attr(z,"publication_provenance")<-list(engine=object$engine,formula=if(!is.null(object$specification$formula)) .mf_formula_text(object$specification$formula) else NULL)
  foot <- character()
  if(notes && language!="none") {
    if(component=="publication") {
      foot <- c(if(language=="pt") "Respostas mant\u00eam fam\u00edlias pr\u00f3prias; n\u00e3o h\u00e1 ajuste entre respostas. C\u00e9lulas ausentes ficam sem estimativas ou letras." else "Responses retain separate families; no across-response adjustment. Missing cells have no estimates or letters.",unlist(Map(function(n,x) paste0(n,": ",x),names(object),attr(z,"response_notes")),use.names=FALSE))
    } else foot <- unique(c(.mf_table_notes(object,z,component,language,args),.mf_publication_meta(z,component,language)))
  }
  if(component=="intervals" && notes && language!="none") foot<-unique(c(attr(z,"interpretation"),foot))
  if(length(foot)) attr(z,"interpretation")<-unique(c(attr(z,"interpretation"),foot))
  if(component=="intervals" && (!notes || language=="none")) attr(z,"interpretation")<-NULL
  if(!is.null(columns)) {
    keys <- if(component=="factorial") attr(z,"inference")$factors else attr(z,"publication_keys")
    if(!is.character(columns)||!length(columns)||anyNA(columns)||anyDuplicated(columns)||!all(columns%in%names(z))||!all(keys%in%columns)) stop("Select unique existing columns and retain all publication keys.",call.=FALSE)
    full <- z; z <- z[,columns,drop=FALSE]
    for(k in setdiff(names(attributes(full)),c("names","row.names","class"))) attr(z,k)<-attr(full,k,exact=TRUE)
    class(z)<-class(full); attr(z,"full_table")<-full
  }
  attr(z,"style")<-style
  if(format=="data.frame") return(z)
  if(style=="journal") z<-.mf_table_journal(z,digits)
  if(format%in%c("word","excel")) return(.mf_table_file(z,format,file,overwrite,digits,caption,foot))
  if(format=="flextable") return(.mf_table_flex(z,digits,caption,foot))
  .mf_need("knitr",paste(format,"table rendering"))
  if(format%in%c("html","latex")&&length(foot)&&utils::packageVersion("knitr")<"1.52") stop("HTML/LaTeX notes require knitr >= 1.52 for escaped captions; update knitr or use another format.",call.=FALSE)
  rendered_caption <- paste(c(caption,foot),collapse=". ")
  k <- knitr::kable(.mf_table_display(z,digits),format=format,digits=digits,caption=rendered_caption,escape=TRUE,booktabs=identical(style,"journal"))
  if(length(foot)) attr(k,"interpretation")<-foot
  k
}

#' Create publication-ready mixed-model graphics
#' @param object Fitted model or mixedFlowR result.
#' @param type Plot type: `raw`, `residuals`, `fixed`, `random`, `curve`, `covariance`, `bootstrap`, `spatial`, `main`, `factorial`, `forest`, `caterpillar` (ordered conditional predictions with pointwise plug-in intervals) or `shrinkage` (conditional predictions against observed group deviations). Legacy `fixed` and `random` plots are retained; prefer `forest` for audited inference.
#' @param color Colour choice: `NULL` (Okabe-Ito default), a palette name (`okabe_ito`, `dark2`, `set2`, `paired`, `viridis`, `magma`, `plasma`, `inferno`, `cividis`, `blues`, `reds`, `grey`, diverging `blue_white_vermillion`/`rdbu`/`brbg` for covariance), a single colour name/hex for single-series plots, or a colour vector with at least one colour per category. Safeguards: colours are never recycled silently (a short vector or a single colour for several categories is an error), continuous ramps need monotonic luminance, diverging scales need a near-white centre, and colour is never the sole encoding. The choice is recorded in the `mixedflow_plot_info` attribute and declared in the alt text.
#' @param x Optional quantitative x-variable for raw or curve plots.
#' @param y Optional response variable for raw plots. If omitted, the fitted response is inferred when possible.
#' @param by Optional grouping factor for raw or curve plots.
#' @param values Prediction values for curves.
#' @param show_data For main and factorial plots, show verified observed records (not independent replicates). For curve plots, overlay the observed response whenever stored model data and the response can be identified.
#' @param file Optional output file. Use `.pdf` or `.svg` for vector output and `.tiff`/`.png` for raster output.
#' @param width,height Output dimensions in `units` (inches by default).
#' @param dpi Raster resolution; the default is 600 dpi.
#' @param units Output size units (`in`, `cm`, `mm`), named argument only.
#' @param background Export background colour, named argument only; NULL uses the plot theme.
#' @param ... Additional arguments passed to underlying helpers. For main and factorial: factors (ordered), style (point, bar, boxplot, violin), adjust, alpha, ddf, scale, test_scale, level, emm_args, language, design_check, letters, jitter_seed and base_size. For forest: component (fixed, variance, blup, contrast, emmeans), min_valid, ci, level, scale, ddf, parameter, factors, factor, contrast_args, emm_args, group, shared_groups, B, seed, order, axis, layout, language, design_check, base_size. Forest contrast grouping uses the top-level `by` argument; unsupported interval combinations fail explicitly.
#' @return A `ggplot` object, after optional export.
#' @export
#' @examples
#' # Example 1: caterpillar with a single declared colour (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(51)
#'   d1 <- expand.grid(genotype = factor(1:12), block = factor(1:4))
#'   d1$y <- 20 + rnorm(12, 0, 2)[d1$genotype] +
#'     rnorm(4, 0, 1)[d1$block] + rnorm(nrow(d1), 0, 1)
#'   m1 <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d1)
#'   mixed_plot(m1, "caterpillar", group = "genotype", color = "darkgreen")
#' }
#' # Example 2: shrinkage against observed deviations (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(52)
#'   d2 <- expand.grid(subject = factor(1:15), time = 0:3)
#'   d2$y <- 5 + 0.4 * d2$time + rnorm(15, 0, 1)[d2$subject] +
#'     rnorm(nrow(d2), 0, 0.5)
#'   m2 <- mixed_fit(y ~ time + (1 | subject), d2)
#'   mixed_plot(m2, "shrinkage", group = "subject", color = "viridis")
#' }
#' # Example 3: raw data, user colour vector, no recycling (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(53)
#'   d3 <- expand.grid(block = factor(1:6),
#'                     trt = factor(c("a", "b", "c")), time = 0:2)
#'   d3$y <- 10 + c(0, 2, 4)[d3$trt] + 0.3 * d3$time +
#'     rnorm(6, 0, 1)[d3$block] + rnorm(nrow(d3), 0, 0.5)
#'   m3 <- mixed_fit(y ~ trt * time + (1 | block), d3)
#'   mixed_plot(m3, "raw", x = "time", by = "trt",
#'              color = c("#0072B2", "#D55E00", "#009E73"))
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
#'
#' Okabe, M. and Ito, K. (2008). Color Universal Design (CUD): How to
#' make figures and presentations that are friendly to colorblind
#' people. JFLY Data Depository.
#'
#' Robinson, G. K. (1991). That BLUP is a good thing: the estimation of
#' random effects. *Statistical Science*, 6(1), 15--32.
#' \doi{10.1214/ss/1177011926}
mixed_plot <- function(object,type=c("raw","residuals","fixed","random","curve","covariance","bootstrap","spatial","main","factorial","forest","caterpillar","shrinkage"),x=NULL,y=NULL,by=NULL,values=NULL,show_data=TRUE,file=NULL,width=7,height=5,dpi=600,...,units="in",background=NULL,color=NULL) {
  type<-match.arg(type)
  stored<-if(inherits(object,"mixedflow_fit")) object$data else NULL
  color_label<-"Okabe-Ito palette (default)"
  dots<-list(...)
  p<-switch(type,
    forest={
      if(!is.null(x)||!is.null(y)||!is.null(values)) stop("Forest plotting uses component-specific arguments, not x, y or values.",call.=FALSE)
      .mf_forest_plot(object,by=if(is.null(by)) character() else by,color=color,...)
    },
    main={
      if(is.null(x) || !is.null(y) || !is.null(by) || !is.null(values)) stop("Main effect requires x as the focal factor, without y, by or values.",call.=FALSE)
      .mf_factorial_plot(object,factors=x,x=x,show_data=show_data,color=color,...)
    },
    factorial={
      if(!is.null(y) || !is.null(by) || !is.null(values)) stop("Factorial plotting uses factors and optional x, not y, by or values.",call.=FALSE)
      .mf_factorial_plot(object,x=x,show_data=show_data,color=color,...)
    },
    raw={
      if(is.null(stored)) stop("Raw-data plotting requires a mixedflow_fit with stored data.",call.=FALSE)
      if(is.null(x)) stop("Raw-data plots require x.",call.=FALSE)
      if(is.null(y)) y<-.mf_response_name(object)
      if(is.null(y)||!all(c(x,y)%in%names(stored))) stop("Could not identify x and response columns in stored data.",call.=FALSE)
      p0<-ggplot2::ggplot(stored,ggplot2::aes(x=.data[[x]],y=.data[[y]]))
      if(!is.null(by)) {
        if(!by%in%names(stored)) stop("Grouping column `by` not in stored data.",call.=FALSE)
        cats<-unique(as.character(stored[[by]])); cols<-.mf_resolve_color(color,length(cats),"categorical"); color_label<-cols$label
        p0<-p0+ggplot2::geom_point(ggplot2::aes(colour=.data[[by]],shape=.data[[by]]),alpha=.75)+ggplot2::scale_colour_manual(values=stats::setNames(cols$values,cats))
      } else {
        cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label
        p0<-p0+ggplot2::geom_point(alpha=.65,colour=cols$values)
      }
      p0+.mf_theme()+ggplot2::labs(x=x,y=y,colour=by,shape=by)
    },
    residuals={cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label; diag<-mixed_diagnose(object); if(!identical(diag$residual_status,"aligned")) stop("Aligned residual plot unavailable: ",diag$residual_error,call.=FALSE); d<-diag$residuals; ggplot2::ggplot(d,ggplot2::aes(x=.data$fitted,y=.data$residual))+ggplot2::geom_point(alpha=.65,colour=cols$values)+ggplot2::geom_hline(yintercept=0,lty=2)+ggplot2::geom_smooth(method="loess",se=FALSE,colour=cols$values)+.mf_theme()+ggplot2::labs(x="Fitted value",y="Residual")},
    fixed={cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label; d<-.mf_tidy_fixed(object); if(!"std.error"%in%names(d)) d$std.error<-NA_real_; ggplot2::ggplot(d,ggplot2::aes(x=.data$estimate,y=stats::reorder(.data$term,.data$estimate)))+ggplot2::geom_point(colour=cols$values)+ggplot2::geom_errorbarh(ggplot2::aes(xmin=.data$estimate-1.96*.data$std.error,xmax=.data$estimate+1.96*.data$std.error),height=.15,colour=cols$values)+.mf_theme()+ggplot2::labs(x="Estimate (95% Wald interval)",y=NULL)},
    random={cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label; m<-.mf_model(object); eng<-.mf_engine(object); if(!eng%in%c("lme4","robustlmm","nlme","glmmTMB")) stop("Random-effect plotting is unavailable for this engine.",call.=FALSE); rr<-if(eng%in%c("lme4","robustlmm")) lme4::ranef(m) else if(eng=="nlme") nlme::ranef(m) else glmmTMB::ranef(m)$cond; g<-names(rr)[1]; q<-rr[[1]]; d<-data.frame(level=rownames(q),effect=q[,1]); ggplot2::ggplot(d,ggplot2::aes(x=.data$effect,y=stats::reorder(.data$level,.data$effect)))+ggplot2::geom_point(colour=cols$values)+ggplot2::geom_vline(xintercept=0,lty=2)+.mf_theme()+ggplot2::labs(x="Conditional random-effect estimate",y=g)},
    curve={
      if(is.null(x)||is.null(values)) stop("Curve plots require x and values.",call.=FALSE)
      d<-mixed_curve(object,x,values,by=by,...)
      candidates<-c("emmean","response","prob","rate","estimate")
      ycol<-intersect(candidates,names(d))[1]
      if(!length(ycol)||is.na(ycol)) {nums<-names(d)[vapply(d,is.numeric,logical(1))]; ycol<-setdiff(nums,x)[1]}
      if(!length(ycol)||is.na(ycol)) stop("Could not identify the estimated response column.",call.=FALSE)
      lo<-intersect(c("lower.CL","asymp.LCL","lower.HPD"),names(d))[1]; hi<-intersect(c("upper.CL","asymp.UCL","upper.HPD"),names(d))[1]
      p0<-ggplot2::ggplot(d,ggplot2::aes(x=.data[[x]],y=.data[[ycol]]))
      if(!is.null(by)) p0<-p0+ggplot2::geom_line(ggplot2::aes(colour=.data[[by]],group=.data[[by]]),linewidth=.7) else p0<-p0+ggplot2::geom_line(linewidth=.7)
      if(length(lo)&&length(hi)&&!is.na(lo)&&!is.na(hi)) {
        if(!is.null(by)) p0<-p0+ggplot2::geom_ribbon(ggplot2::aes(ymin=.data[[lo]],ymax=.data[[hi]],fill=.data[[by]],group=.data[[by]]),alpha=.15,colour=NA) else p0<-p0+ggplot2::geom_ribbon(ggplot2::aes(ymin=.data[[lo]],ymax=.data[[hi]]),alpha=.15)
      }
      if(isTRUE(show_data)&&!is.null(stored)) {
        resp<-.mf_response_name(object)
        if(!is.null(resp)&&all(c(x,resp)%in%names(stored))) {
          if(!is.null(by)&&by%in%names(stored)) p0<-p0+ggplot2::geom_point(data=stored,ggplot2::aes(x=.data[[x]],y=.data[[resp]],colour=.data[[by]]),inherit.aes=FALSE,alpha=.3) else p0<-p0+ggplot2::geom_point(data=stored,ggplot2::aes(x=.data[[x]],y=.data[[resp]]),inherit.aes=FALSE,alpha=.3)
        }
      }
      if(!is.null(by)) {
        cats<-unique(as.character(d[[by]])); cols<-.mf_resolve_color(color,length(cats),"categorical"); color_label<-cols$label
        p0<-p0+ggplot2::scale_colour_manual(values=stats::setNames(cols$values,cats))+ggplot2::scale_fill_manual(values=stats::setNames(cols$values,cats))
      } else {cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label}
      p0+.mf_theme()+ggplot2::labs(x=x,y="Estimated response",colour=by,fill=by)
    },
    covariance=mixed_covariance_plot(object,color=color,...),
    bootstrap={cols<-.mf_resolve_color(color,1L,"single"); color_label<-cols$label; if(!inherits(object,"mixedflow_boot")||is.null(object$t)) stop("A direct bootstrap object with stored replicates is required.",call.=FALSE); d<-data.frame(value=as.vector(object$t),parameter=rep(seq_len(ncol(object$t)),each=nrow(object$t))); ggplot2::ggplot(d,ggplot2::aes(x=.data$value))+ggplot2::geom_histogram(bins=30,fill=cols$values,colour="white")+ggplot2::facet_wrap(~parameter,scales="free")+.mf_theme()+ggplot2::labs(x=if(identical(object$statistic,"blup")) "Prediction minus simulated truth" else if(identical(object$statistic,"letter_stability")) "Adjusted rejection decision (0 or 1)" else "Bootstrap estimate",y="Frequency")},
    spatial={if(!is.null(color)) stop("Spatial surface uses its own continuous scale; `color` is not applied there.",call.=FALSE); mixed_spatial_surface(object,...)$plot},
    caterpillar=.mf_caterpillar_plot(object,group=dots$group,level=dots$level %||% .95,color=color,max_levels=dots$max_levels %||% 60L,language=dots$language %||% "en"),
    shrinkage=.mf_shrinkage_plot(object,group=dots$group,color=color,language=dots$language %||% "en"))
  if(is.null(attr(p,"mixedflow_plot_info",exact=TRUE))) {
    info<-attr(p,"mixedflow_plot_audit",exact=TRUE)
    if(!is.null(info$color)) color_label<-info$color
    alt<-switch(type,
      raw=sprintf("Scatter plot of observed %s against %s%s.",y,x,if(!is.null(by)) paste0(", grouped by ",by) else ""),
      residuals="Residuals against fitted values with a loess smooth and zero line.",
      fixed="Fixed-effect estimates with pointwise 95% Wald intervals.",
      random="Conditional random-effect estimates ordered by level, against zero.",
      curve=sprintf("Estimated response curve over %s%s with interval ribbon where available.",x,if(!is.null(by)) paste0(", grouped by ",by) else ""),
      covariance="Heat map of the fitted random-effect covariance/correlation matrix with values labelled in each cell.",
      bootstrap="Histogram of stored bootstrap replicates, faceted by parameter.",
      spatial="Spatial surface plot from the fitted spatial model.",
      forest="Forest plot of estimates with labelled interval methods; see caption for scope.",
      main="Estimated marginal means with pointwise intervals and compact letters.",
      factorial="Estimated marginal means by factorial combination with pointwise intervals and compact letters.",
      "Mixed-model plot; see caption for the estimand and uncertainty scope.")
    p<-.mf_finish_plot(p,type,color_label,alt)
  }
  if(!is.null(file)) .mf_save_plot(p,file,width,height,dpi,units,background)
  p
}

#' Interactive teaching tour of mixed-model concepts
#' @param topic Teaching topic.
#' @param run If TRUE, fit lightweight examples when the required engine is installed.
#' @return A `mixedflow_tour` object containing a teaching sequence and optional analysis artifacts.
#' @export
#' @examples
#' # Example 1: split-plot tour with a fitted legacy artifact
#' library(mixedFlowR)
#' set.seed(71)
#' t1 <- mixed_tour("splitplot", run = TRUE)
#' t1$steps; class(t1$artifact)
#' # Example 2: partial-pooling (random effects) teaching sequence
#' library(mixedFlowR)
#' set.seed(72)
#' t2 <- mixed_tour("random_effects")
#' t2$steps
#' # Example 3: multi-environment trial (MET) teaching sequence
#' library(mixedFlowR)
#' set.seed(73)
#' t3 <- mixed_tour("met")
#' t3$steps
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_tour <- function(topic=c("splitplot","random_effects","covariance","robust","gamlss","bayes","spatial","met"),run=FALSE) {
  topic<-match.arg(topic)
  steps<-switch(topic,
    splitplot=c("Identify whole-plot and subplot experimental units","Show the two error strata","Fit legacy ANOVA","Represent the same design as a mixed model","Compare estimands and assumptions"),
    random_effects=c("Fit complete-pooling fixed regression","Add a random intercept","Add random slopes when scientifically justified","Visualize shrinkage/partial pooling","Inspect singularity and predictive implications"),
    covariance=c("Plot within-unit dependence","Distinguish residual from structured random covariance","Fit scientifically plausible structures","Inspect estimated correlation","Compare candidates without selecting by AIC alone"),
    robust=c("Fit classical LMM","Screen residual and cluster influence","Fit robust LMM","Compare estimates and variance components","Report sensitivity without automatic deletion"),
    gamlss=c("Choose a response distribution","Model location","Add hierarchical dependence","Model scale/shape if scientifically motivated","Use quantile residuals and conditional quantiles"),
    bayes=c("Specify the hierarchical likelihood","Inspect prior classes","Run prior predictive checks","Fit posterior","Use posterior predictive checks and LOO"),
    spatial=c("Map raw field observations","Fit a 2-D P-spline trend","Inspect residual spatial pattern","Obtain adjusted genotype effects","Export field and effect figures"),
    met=c("Audit genotype-environment replication","Fit baseline GxE random effects","Model heterogeneous covariance","Fit reduced-rank factor analytic structure","Interpret stability and borrowing across environments"))
  artifact<-NULL
  if(run && topic=="splitplot") artifact<-fit_legacy_splitplot(mixed_data("splitplot"),"yield","block","variety","nitrogen")
  structure(list(topic=topic,steps=data.frame(step=seq_along(steps),instruction=steps),artifact=artifact),class="mixedflow_tour")
}

#' Write a reproducible Markdown analysis report skeleton
#' @param object Fitted mixedFlowR object.
#' @param file Output Markdown file.
#' @param title Report title.
#' @return Invisibly, the report path.
#' @export
#' @examples
#' # Example 1: report skeleton from a legacy split-plot fit
#' library(mixedFlowR)
#' set.seed(61)
#' d1 <- mixed_data("splitplot")
#' m1 <- fit_legacy_splitplot(d1, "yield", "block", "variety", "nitrogen")
#' f1 <- tempfile(fileext = ".md")
#' mixed_report(m1, f1)
#' readLines(f1, n = 3)
#' # Example 2: custom title for a blocked treatment LMM (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(62)
#'   d2 <- expand.grid(block = factor(1:8), trt = factor(c("a", "b")))
#'   d2$y <- 10 + 2 * (d2$trt == "b") + rnorm(8, 0, 1)[d2$block] +
#'     rnorm(nrow(d2), 0, 0.5)
#'   m2 <- mixed_fit(y ~ trt + (1 | block), d2)
#'   f2 <- tempfile(fileext = ".md")
#'   mixed_report(m2, f2, title = "Blocked treatment report")
#'   readLines(f2, n = 1)
#' }
#' # Example 3: genotype-by-block fit; inspect the workflow checklist
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(63)
#'   d3 <- expand.grid(genotype = factor(1:10), block = factor(1:4))
#'   d3$y <- 20 + rnorm(10, 0, 2)[d3$genotype] +
#'     rnorm(4, 0, 1)[d3$block] + rnorm(nrow(d3), 0, 1)
#'   m3 <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d3)
#'   f3 <- tempfile(fileext = ".md")
#'   mixed_report(m3, f3, title = "Genotype trial report")
#'   tail(readLines(f3), 3)
#' }
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015). Fitting
#' linear mixed-effects models using lme4. *Journal of Statistical
#' Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in
#' S and S-PLUS*. Springer, New York.
mixed_report <- function(object,file,title="mixedFlowR analysis report") {
  eng<-.mf_engine(object); lines<-c(paste0("# ",title),"",paste0("Generated: ",Sys.time()),paste0("Engine: `",eng,"`"),"","## Model specification","",paste0("Call: `",paste(deparse(if(inherits(object,"mixedflow_fit")) object$call else match.call()),collapse=" "),"`"),"","## Required interpretation workflow","","1. Confirm experimental units and randomization.","2. Inspect convergence, singularity, residual dependence and distributional assumptions.","3. Report estimates with uncertainty and scientifically relevant contrasts.","4. Display observed data together with model estimates whenever feasible.","5. Record package versions, seeds and sensitivity analyses.")
  writeLines(lines,file); invisible(normalizePath(file,mustWork=FALSE))
}
