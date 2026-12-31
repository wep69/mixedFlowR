# Plot the audited inference, rather than recomputing tests from plotted records.
.mf_factorial_plot <- function(object,factors,x=NULL,show_data=TRUE,
                               style=c("point","bar","boxplot","violin"),
                               adjust="tukey",alpha=.05,ddf="auto",
                               scale=c("response","link"),test_scale=c("link","response"),
                               level=.95,emm_args=list(),language=c("pt","en"),
                               design_check=c("error","warn"),letters=TRUE,
                               jitter_seed=123,base_size=11,color=NULL) {
  style <- match.arg(style); scale <- match.arg(scale); test_scale <- match.arg(test_scale)
  language <- match.arg(language); design_check <- match.arg(design_check)
  tr <- function(pt,en) if(language=="pt") pt else en
  if(!is.logical(show_data) || length(show_data)!=1L || is.na(show_data) || !is.logical(letters) || length(letters)!=1L || is.na(letters)) stop("show_data and letters must be logical scalars.",call.=FALSE)
  if(!is.numeric(jitter_seed) || length(jitter_seed)!=1L || !is.finite(jitter_seed) || jitter_seed!=floor(jitter_seed) || jitter_seed<0 || jitter_seed>.Machine$integer.max) stop("Invalid jitter seed.",call.=FALSE)
  if(!is.numeric(base_size) || length(base_size)!=1L || !is.finite(base_size) || base_size<=0) stop("Invalid base size.",call.=FALSE)
  if(!is.character(factors) || !length(factors) || length(factors)>3L || anyNA(factors) || anyDuplicated(factors)) stop("Specify one to three distinct factors.",call.=FALSE)
  if(is.null(x)) x <- factors[1L]
  if(length(x)!=1L || !x %in% factors) stop("x must be one of the declared factors.",call.=FALSE)
  if(style %in% c("boxplot","violin") && !show_data) stop("Distribution plots require observed data.",call.=FALSE)
  if(style=="bar" && scale!="response") stop("Bars require the response scale and a meaningful zero.",call.=FALSE)
  internal <- c(".mf_est",".mf_lo",".mf_hi",".mf_obs",".mf_label",".mf_label_y")
  if(any(factors %in% internal)) stop("Factor name conflicts with plotting columns.",call.=FALSE)
  z <- mixed_cld(object,factors=factors,adjust=adjust,alpha=alpha,ddf=ddf,scale=scale,
                 test_scale=test_scale,level=level,emm_args=emm_args,design_check=design_check)
  info <- attr(z,"inference"); ledger <- attr(z,"families")
  # The emmeans summary has one estimate column besides the factors and uncertainty columns.
  est <- attr(z,"display_estimate_name") %||% intersect(c("emmean","estimate","response","rate","prob"),names(z))
  lo <- intersect(c("lower.CL","asymp.LCL"),names(z)); hi <- intersect(c("upper.CL","asymp.UCL"),names(z))
  if(length(est)!=1L || !est %in% names(z) || length(lo)!=1L || length(hi)!=1L) stop("EMM estimate or interval columns not uniquely identified.",call.=FALSE)
  d <- z; d$.mf_est <- z[[est]]; d$.mf_lo <- z[[lo]]; d$.mf_hi <- z[[hi]]
  valid <- is.finite(d$.mf_est)&is.finite(d$.mf_lo)&is.finite(d$.mf_hi)&d$.mf_lo<=d$.mf_hi
  if(!any(valid)) stop("No finite EMM interval to plot.",call.=FALSE)
  observed <- NULL; model <- .mf_model(object)
  if(show_data) {
    f <- stats::formula(model); lhs <- f[[2L]]
    if(!is.symbol(lhs)) stop("Observed overlay requires an untransformed scalar response; use show_data=FALSE for transformed or aggregated responses.",call.=FALSE)
    resp <- as.character(lhs); rows <- .mf_factorial_data(object)
    if(is.null(rows) || !resp %in% names(rows) || !is.numeric(rows[[resp]]) || !is.null(dim(rows[[resp]])) || any(!is.finite(rows[[resp]]))) stop("Verified numeric response observations unavailable.",call.=FALSE)
    fam <- tryCatch(stats::family(model),error=function(e) NULL)
    identity <- inherits(model,"lme") || (!is.null(fam) && identical(fam$link,"identity"))
    if(scale=="link" && !identity) stop("Observed response and nonidentity link are different scales; use scale='response' or show_data=FALSE.",call.=FALSE)
    mf <- tryCatch(stats::model.frame(model),error=function(e) NULL)
    if(is.null(mf) && !inherits(model,"lme")) stop("Cannot verify offsets for observed overlay.",call.=FALSE)
    off <- if(!is.null(mf)) tryCatch(stats::model.offset(mf),error=function(e) NA_real_) else NULL
    if(length(off) && (any(!is.finite(off)) || any(off!=0))) stop("Observed overlay with model offsets is not supported; raw counts may not match standardized rates.",call.=FALSE)
    if(!is.null(fam) && fam$family %in% c("binomial","quasibinomial") && any(!rows[[resp]] %in% c(0,1))) stop("Aggregated binomial responses require show_data=FALSE.",call.=FALSE)
    observed <- rows[factors]; observed$.mf_obs <- rows[[resp]]
    if(style=="violin") {
      groups <- split(observed$.mf_obs,.mf_design_id(observed,factors))
      if(any(vapply(groups,function(v) length(v)<2L || length(unique(v))<2L,logical(1)))) stop("Violin density requires at least two distinct observations in every observed cell; use point or boxplot.",call.=FALSE)
    }
  }
  # All three alphabets retain the ordering declared by factors, even if x changes.
  cols <- paste0("letter_",seq_along(factors))
  d$.mf_label <- apply(d[cols],1L,function(v) paste(ifelse(is.na(v),tr("n/d","n/a"),v),collapse=" | "))
  span <- diff(range(c(d$.mf_lo[valid],d$.mf_hi[valid],if(show_data) observed$.mf_obs),finite=TRUE))
  if(!is.finite(span) || span==0) span <- max(1,abs(d$.mf_est[valid]))
  d$.mf_label_y <- d$.mf_hi+.045*span
  if(show_data) {
    # Encode both tables together so missing cells cannot renumber the keys.
    key <- as.character(.mf_design_id(rbind(d[factors],observed[factors]),factors))
    dk <- key[seq_len(nrow(d))]; ok <- key[nrow(d)+seq_len(nrow(observed))]
    for(i in seq_len(nrow(d))) {
      values <- observed$.mf_obs[ok==dk[i]]
      if(length(values) && valid[i]) d$.mf_label_y[i] <- max(d$.mf_hi[i],values)+.045*span
    }
  }
  p <- ggplot2::ggplot(d[valid,,drop=FALSE],ggplot2::aes(x=.data[[x]],y=.data$.mf_est))
  cols<-.mf_resolve_color(color,1L,"single")
  if(style=="bar") p <- p+ggplot2::geom_col(fill=cols$values,colour="#254B62",width=.65,alpha=.35)
  if(style=="boxplot") p <- p+ggplot2::geom_boxplot(data=observed,ggplot2::aes(x=.data[[x]],y=.data$.mf_obs),inherit.aes=FALSE,fill="grey90",outlier.shape=NA,width=.65)
  if(style=="violin") p <- p+ggplot2::geom_violin(data=observed,ggplot2::aes(x=.data[[x]],y=.data$.mf_obs),inherit.aes=FALSE,fill="grey90",width=.75,trim=TRUE)
  if(show_data) p <- p+ggplot2::geom_point(data=observed,ggplot2::aes(x=.data[[x]],y=.data$.mf_obs),inherit.aes=FALSE,colour="grey35",alpha=.4,size=1.3,position=ggplot2::position_jitter(width=.15,height=0,seed=jitter_seed))
  p <- p+ggplot2::geom_errorbar(ggplot2::aes(ymin=.data$.mf_lo,ymax=.data$.mf_hi),width=.14,colour=cols$values,linewidth=.65)+ggplot2::geom_point(shape=18,size=3,colour=cols$values)
  if(letters) p <- p+ggplot2::geom_text(ggplot2::aes(y=.data$.mf_label_y,label=.data$.mf_label),size=3.4,vjust=0)
  facets <- setdiff(factors,x)
  if(length(facets)) p <- p+ggplot2::facet_wrap(stats::reformulate(vapply(facets,.mf_bt,character(1))),labeller=ggplot2::label_both,drop=FALSE)
  cap <- c(sprintf(tr("Losangos: m\u00e9dias marginais estimadas; IC pontual %.1f%%.","Diamonds: estimated marginal means; %.1f%% pointwise CI."),100*level),
           sprintf(tr("Teste: %s; ajuste: %s por fam\u00edlia; alfa = %s; GL: %s.","Test: %s; adjustment: %s per family; alpha = %s; df: %s."),test_scale,adjust,format(alpha),info$df_method))
  if(letters) cap <- c(cap,paste(tr("Alfabetos na ordem:","Alphabet order:"),paste(factors,collapse=" | ")),tr("Comparar letras apenas dentro da fam\u00edlia do fator; letras iguais n\u00e3o provam equival\u00eancia. n/d = indispon\u00edvel.","Compare letters only within each factor family; shared letters do not prove equivalence. n/a = unavailable."))
  if(length(factors)==1L) cap <- c(cap,tr("Efeito marginal: outros fatores ajustados s\u00e3o promediados conforme a grade EMM; intera\u00e7\u00f5es podem limitar a interpreta\u00e7\u00e3o.","Marginal effect: other fitted factors are averaged according to the EMM grid; interactions may limit interpretation."))
  if(adjust %in% c("BH","BY")) cap <- c(cap,tr("Ajuste FDR, n\u00e3o FWER.","FDR adjustment, not FWER."))
  if(show_data) cap <- c(cap,tr("Pontos cinza: registros observados usados no ajuste, n\u00e3o r\u00e9plicas independentes; distribui\u00e7\u00e3o bruta, n\u00e3o m\u00e9dia ajustada.","Grey points: observed records used in fitting, not independent replicates; raw distribution, not adjusted means."))
  if(any(!valid) || any(ledger$status!="letters_returned")) cap <- c(cap,tr("H\u00e1 c\u00e9lulas ou fam\u00edlias n\u00e3o estim\u00e1veis ou retidas; consulte a auditoria.","Some cells or families are nonestimable or withheld; inspect the audit."))
  p <- p+.mf_theme(base_size)+ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=c(.06,.16)))+ggplot2::labs(x=x,y=paste(tr("M\u00e9dia marginal estimada","Estimated marginal mean"),sprintf("(%s)",scale)),caption=paste(vapply(cap,function(s) paste(strwrap(s,width=100),collapse="\n"),character(1)),collapse="\n"))+ggplot2::theme(plot.caption=ggplot2::element_text(hjust=0))
  attr(p,"mixedflow_plot_audit") <- list(means=z,families=ledger,contrasts=attr(z,"contrasts"),inference=info,observed=observed,style=style,x=x,facets=facets,valid=valid,color=cols$label)
  p
}
