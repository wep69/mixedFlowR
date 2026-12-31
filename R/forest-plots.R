# Forest plots retain the source inference and never manufacture missing intervals.
.mf_forest_bounds <- function(z) {
  lo <- intersect(c("lower.CL","asymp.LCL"),names(z))
  hi <- intersect(c("upper.CL","asymp.UCL"),names(z))
  if(length(lo)!=1L || length(hi)!=1L) stop("Unique interval bounds unavailable.",call.=FALSE)
  list(lo=z[[lo]],hi=z[[hi]])
}

.mf_forest_plot <- function(object,component=c("fixed","variance","blup","contrast","emmeans"),
                            ci=NULL,level=.95,scale=c("link","response"),ddf="auto",
                            parameter=c("variance","sd","covariance","correlation","VPC","ICC"),
                            factors=NULL,factor=NULL,by=character(),contrast_args=list(),emm_args=list(),
                            group=NULL,shared_groups=NULL,B=999,seed=123,
                            order=c("native","estimate","alphabetical"),axis=c("linear","log10"),
                            layout=c("panels","overlay"),language=c("pt","en"),
                            design_check=c("error","warn"),base_size=11,table_only=FALSE,min_valid=.95,color=NULL) {
  component<-match.arg(component); scale<-match.arg(scale); parameter<-match.arg(parameter)
  order<-match.arg(order); axis<-match.arg(axis); layout<-match.arg(layout)
  language<-match.arg(language); design_check<-match.arg(design_check)
  .mf_probability_level(level)
  tr<-function(pt,en) if(language=="pt") pt else en
  status<-.mf_inference_design(object,design_check)
  if(!is.numeric(base_size)||length(base_size)!=1L||!is.finite(base_size)||base_size<=0) stop("Invalid base size.",call.=FALSE)
  if(is.null(ci)) ci<-switch(component,fixed="wald",variance="none",blup="conditional",contrast="analytic",emmeans="analytic")
  if(!is.character(ci)||!length(ci)||anyNA(ci)||anyDuplicated(ci)) stop("Specify distinct interval methods.",call.=FALSE)
  if(component!="fixed" && component!="emmeans" && scale!="link") stop("This component uses its native scale; do not request response transformation.",call.=FALSE)
  if(component!="blup" && !is.null(group)) stop("group is only supported for BLUPs.",call.=FALSE)
  if(component!="variance" && !is.null(shared_groups)) stop("shared_groups is only supported for variance proportions.",call.=FALSE)
  if(component!="contrast" && (!is.null(factor)||length(by)||length(contrast_args))) stop("Contrast options require component='contrast'.",call.=FALSE)
  if(component!="emmeans" && !is.null(factors)) stop("factors requires component='emmeans'.",call.=FALSE)
  if(!component %in% c("contrast","emmeans") && length(emm_args)) stop("emm_args requires marginal means or contrasts.",call.=FALSE)
  ref<-NULL; detail<-character(); z<-NULL; boot<-NULL
  make<-function(label,stratum,estimate,lo,hi,method) {
    data.frame(label=as.character(label),stratum=as.character(stratum),estimate=estimate,lower=lo,upper=hi,method=method,stringsAsFactors=FALSE)
  }
  if(component=="fixed") {
    if(!all(ci %in% c("wald","profile","bootstrap"))) stop("Fixed forest supports Wald, profile or bootstrap; see engine restrictions.",call.=FALSE)
    if(ddf=="auto") ddf<-if(inherits(.mf_model(object),"lmerMod")) "Satterthwaite" else "backend"
    z<-.mf_fixed_report(object,ddf=ddf,ci=ci,level=level,scale=scale,B=B,seed=seed,design_check=design_check,min_valid=min_valid)
    boot<-attr(z,"bootstrap",exact=TRUE)
    # Transformed intercepts and ratios have distinct estimands; require link for a shared reference.
    if(length(unique(z$null))!=1L) stop("Mixed coefficient reference values cannot share a forest axis.",call.=FALSE)
    ref<-if(scale=="link" || all(z$scale=="response" & z$link=="identity")) 0 else NULL
    d<-do.call(rbind,lapply(ci,function(k) make(z$term,z$scale,z$estimate,z[[paste0(k,".lower")]],z[[paste0(k,".upper")]],k)))
    if(!is.null(boot)) {
      d$valid.replicates<-ifelse(d$method=="bootstrap",rep(z$bootstrap.valid,length(ci)),NA_integer_)
      d$failed.replicates<-ifelse(d$method=="bootstrap",rep(z$bootstrap.failed,length(ci)),NA_integer_)
    }
    detail<-c(paste(tr("M\u00e9todo GL","df method"),paste(unique(z$ddf.method),collapse="; ")),tr("Coeficientes condicionais, n\u00e3o m\u00e9dias marginais.","Conditional coefficients, not marginal means."))
    if("bootstrap" %in% ci) detail<-c(detail,paste("B =",B,"; seed =",seed),tr("Percentil param\u00e9trico.","Parametric percentile."))
    if(scale=="response" && length(unique(z$scale))>1L) stop("Response coefficients mix different estimands; use link scale or separate EMM plots.",call.=FALSE)
  } else if(component=="variance") {
    if(length(ci)!=1L || !ci %in% c("none","bootstrap")) stop("Variance forest currently supports points or percentile bootstrap, not an analytic interval comparison.",call.=FALSE)
    if(parameter=="ICC" && is.null(shared_groups)) stop("Specify shared_groups for pair ICC.",call.=FALSE)
    z<-.mf_random_report(object,ci=ci,level=level,B=B,seed=seed,proportions=parameter %in% c("VPC","ICC"),shared_groups=shared_groups,design_check=design_check,min_valid=min_valid)
    boot<-attr(z,"bootstrap",exact=TRUE)
    q<-z[z$parameter==parameter,,drop=FALSE]
    if(!nrow(q)) stop("Requested covariance parameter unavailable.",call.=FALSE)
    label<-paste(q$term,ifelse(is.na(q$term2)|q$term==q$term2,"",paste("/",q$term2)))
    d<-make(trimws(label),paste(q$component,q$group,q$block,sep=" / "),q$estimate,q$conf.low,q$conf.high,ci)
    if(!is.null(boot)) {d$valid.replicates<-q$valid.replicates; d$failed.replicates<-q$failed.replicates}
    detail<-c(parameter,tr("Componentes da covari\u00e2ncia ajustada; base residual n\u00e3o necessariamente marginal.","Fitted covariance components; residual base is not necessarily marginal."))
    if(ci=="bootstrap") detail<-c(detail,paste("B =",B,"; seed =",seed),tr("Percentil param\u00e9trico; consulte r\u00e9plicas v\u00e1lidas na auditoria.","Parametric percentile; consult valid replicates in the audit."))
    if(parameter %in% c("covariance","correlation")) ref<-0
  } else if(component=="blup") {
    if(!all(ci %in% c("conditional","bootstrap"))) stop("BLUP forest supports conditional or prediction-error bootstrap intervals.",call.=FALSE)
    z<-.mf_blup_report(object,group=group,level=level,design_check=design_check)
    d<-make(z$level,paste(z$component,z$group,z$term,sep=" / "),z$estimate,z$conf.low,z$conf.high,"conditional")
    if("bootstrap" %in% ci) {
      boot<-mixed_boot(object,"blup",B=B,seed=seed,level=level,min_valid=min_valid,design_check=design_check)
      keys<-.mf_boot_keys(data.frame(grpvar=z$group,grp=z$level,term=z$term),c("grpvar","grp","term"))
      d<-.mf_forest_add_boot(d,keys,boot,"prediction-error",keep="conditional" %in% ci,subset=TRUE)
    }
    ref<-0; detail<-tr("Intervalos condicionais usam par\u00e2metros estimados. O bootstrap de erro de predi\u00e7\u00e3o \u00e9 pontual e avalia novos efeitos latentes sob o modelo; n\u00e3o \u00e9 condicional ao efeito observado.","Plug-in conditional intervals use fitted parameters. Pointwise prediction-error bootstrap assesses new latent effects under the model, not conditional on the observed effect.")
  } else if(component=="contrast") {
    if(!all(ci %in% c("analytic","bootstrap"))) stop("Contrast forest supports analytic and bootstrap intervals.",call.=FALSE)
    if(is.null(factor)) stop("Specify focal factor for audited contrasts.",call.=FALSE)
    allowed<-c("method","adjust","control","test_scale","alpha","family_scope")
    if(!is.list(contrast_args)||(length(contrast_args)&& (is.null(names(contrast_args))||anyDuplicated(names(contrast_args))||!all(names(contrast_args)%in%allowed)))) stop("Invalid contrast_args.",call.=FALSE)
    args<-c(list(factor=factor,by=by,ddf=ddf,level=level,emm_args=emm_args,seed=seed),contrast_args)
    report<-function(m) do.call(mixed_contrasts,c(list(object=.mf_boot_rewrap(object,m)),args))
    z<-do.call(mixed_contrasts,c(list(object=object),args))
    bounds<-.mf_forest_bounds(z); led<-attr(z,"families"); info<-attr(z,"inference")
    stratum<-paste(z$family,led$condition[match(z$family,led$family)],sep=" / ")
    d<-make(z$contrast,stratum,z$estimate,bounds$lo,bounds$hi,"analytic")
    if("bootstrap" %in% ci) {
      cols<-c("family","contrast_id","contrast",by)
      extract<-function(x) .mf_boot_vector(x$estimate,.mf_boot_keys(x,cols))
      boot<-.mf_forest_boot(object,report,extract,B,level,seed,min_valid,design_check)
      d<-.mf_forest_add_boot(d,.mf_boot_keys(z,cols),boot,"bootstrap-pointwise",keep="analytic" %in% ci)
    }
    ref<-0; detail<-c(paste(tr("Escala do teste","Test scale"),info$test_scale),paste(tr("GL","df"),info$df_method),paste(tr("Ajuste","Adjustment"),info$adjust,info$family_scope),paste(tr("Escopo dos IC","CI scope"),paste(unique(z$interval_scope),collapse=" / ")),tr("IC pontual n\u00e3o equivale a teste ajustado.","Pointwise CI is not equivalent to an adjusted test."))
  } else {
    if(!all(ci %in% c("analytic","bootstrap"))) stop("EMM forest supports analytic and bootstrap intervals.",call.=FALSE)
    if(is.null(factors)) stop("Specify EMM factors explicitly.",call.=FALSE)
    report<-function(m) mixed_cld(.mf_boot_rewrap(object,m),factors=factors,adjust="tukey",ddf=ddf,scale=scale,level=level,emm_args=emm_args,design_check=design_check)
    z<-mixed_cld(object,factors=factors,adjust="tukey",ddf=ddf,scale=scale,level=level,emm_args=emm_args,design_check=design_check)
    nm<-attr(z,"display_estimate_name") %||% intersect(c("emmean","estimate","response","rate","prob"),names(z))
    if(length(nm)!=1L || !nm %in% names(z)) stop("Unique EMM estimate unavailable.",call.=FALSE)
    bounds<-.mf_forest_bounds(z); info<-attr(z,"inference"); led<-attr(z,"families")
    if(any(led$status!="letters_returned")) stop("EMM family has withheld inference; inspect mixed_cld audit.",call.=FALSE)
    label<-as.character(z[[factors[1L]]]); rest<-factors[-1L]
    stratum<-if(length(rest)) apply(z[rest],1L,function(v) paste(paste(rest,v,sep="="),collapse=" / ")) else factors[1L]
    d<-make(label,stratum,z[[nm]],bounds$lo,bounds$hi,"pointwise")
    if("bootstrap" %in% ci) {
      extract<-function(x) {
        if(any(attr(x,"families")$status!="letters_returned")) stop("Refit EMM family withheld.",call.=FALSE)
        .mf_boot_vector(x[[nm]],.mf_boot_keys(x,factors))
      }
      boot<-.mf_forest_boot(object,report,extract,B,level,seed,min_valid,design_check)
      d<-.mf_forest_add_boot(d,.mf_boot_keys(z,factors),boot,"bootstrap-pointwise",keep="analytic" %in% ci)
    }
    detail<-c(paste(tr("Escala","Scale"),scale),paste(tr("GL","df"),info$df_method),tr("M\u00e9dias da grade EMM, IC pontuais; sem integra\u00e7\u00e3o sobre efeitos aleat\u00f3rios.","EMM grid means, pointwise CIs; no integration over random effects."))
  }
  if(!is.null(boot)) {
    detail<-c(detail,paste("B =",B,"; seed =",seed),tr("Bootstrap pontual; consulte a auditoria de r\u00e9plicas. IC ajustados e pontuais t\u00eam escopos distintos.","Pointwise bootstrap; inspect replicate audit. Adjusted and pointwise intervals have different scopes."))
    attr(z,"bootstrap")<-boot
  }
  if(table_only) { attr(d,"bootstrap")<-boot; attr(d,"interpretation")<-detail; attr(d,"source_table")<-z; return(d) }
  .mf_forest_render(d,source=z,component=component,ref=ref,level=level,order=order,axis=axis,layout=layout,language=language,detail=c(detail,paste(tr("Auditoria do delineamento","Design audit"),status)),base_size=base_size,color=color)
}

.mf_forest_render <- function(d,source,component,ref=NULL,level=.95,order="native",axis="linear",layout="panels",language="pt",detail=character(),base_size=11,color=NULL) {
  tr<-function(pt,en) if(language=="pt") pt else en
  if(!nrow(d)||anyNA(d[c("stratum","label","method")])||anyDuplicated(d[c("stratum","label","method")])) stop("Forest parameter keys are missing or ambiguous.",call.=FALSE)
  if(any(!is.finite(d$estimate))) stop("Nonfinite estimate; no forest produced.",call.=FALSE)
  valid<-is.finite(d$lower)&is.finite(d$upper)&d$lower<=d$upper
  absent<-is.na(d$lower)&is.na(d$upper)
  if(any(!valid & !absent)) stop("Invalid interval bounds.",call.=FALSE)
  if(axis=="log10" && (any(d$estimate<=0)||any(d$lower[valid]<=0)||(!is.null(ref)&&ref<=0))) stop("Log axis requires strictly positive estimates, bounds and reference.",call.=FALSE)
  keys<-unique(d[c("stratum","label")]); keys$id<-sprintf("K%06d",seq_len(nrow(keys)))
  combined_keys<-.mf_design_id(rbind(keys[c("stratum","label")],d[c("stratum","label")]),c("stratum","label"))
  d$id<-keys$id[match(combined_keys[nrow(keys)+seq_len(nrow(d))],combined_keys[seq_len(nrow(keys))])]
  if(anyNA(d$id)) stop("Forest keys cannot be aligned.",call.=FALSE)
  if(length(unique(d$method))>1L && any(table(d$id,d$method)!=1L)) stop("Interval methods must share identical parameter keys.",call.=FALSE)
  keys$estimate<-d$estimate[match(keys$id,d$id)]
  if(any(abs(d$estimate-keys$estimate[match(d$id,keys$id)])>1e-8*pmax(1,abs(d$estimate)))) stop("Interval methods have different point estimands.",call.=FALSE)
  idx<-switch(order,native=seq_len(nrow(keys)),estimate=base::order(keys$stratum,-keys$estimate,keys$label),alphabetical=base::order(keys$stratum,keys$label))
  d$id<-factor(d$id,levels=rev(keys$id[idx])); d$method<-factor(d$method,levels=unique(d$method)); d$has_interval<-valid
  # The same row identifiers and x scale are used in every method panel.
  p<-ggplot2::ggplot(d,ggplot2::aes(x=.data$estimate,y=.data$id,colour=.data$method,shape=.data$method))
  pos<-if(layout=="overlay") ggplot2::position_dodge(width=.58,orientation="y",preserve="single") else "identity"
  # Keep missing bounds in the layer so dodge positions remain aligned; na.rm only suppresses known missing interval warnings.
  p<-p+ggplot2::geom_errorbar(ggplot2::aes(xmin=.data$lower,xmax=.data$upper),orientation="y",width=.18,position=pos,na.rm=TRUE)+ggplot2::geom_point(position=pos,size=2.4)
  if(!is.null(ref)) p<-p+ggplot2::geom_vline(xintercept=ref,linetype=2,colour="grey45")
  p<-p+ggplot2::scale_y_discrete(labels=stats::setNames(keys$label,keys$id))+ggplot2::scale_colour_manual(values=.mf_resolve_color(color,nlevels(d$method),"categorical")$values)+ggplot2::scale_shape_manual(values=c(16,17,15,18)[seq_len(nlevels(d$method))])
  p<-if(layout=="panels") p+ggplot2::facet_grid(stratum~method,scales="free_y",space="free_y") else p+ggplot2::facet_grid(stratum~.,scales="free_y",space="free_y")
  if(axis=="log10") p<-p+ggplot2::scale_x_log10()
  cap<-c(if(any(valid)) sprintf(tr("N\u00edvel nominal %.1f%%.","Nominal level %.1f%%."),100*level),detail,if(any(!valid)) tr("Pontos sem intervalo: indispon\u00edvel ou n\u00e3o solicitado.","Points without intervals: unavailable or not requested."))
  p<-p+.mf_theme(base_size)+ggplot2::labs(x=tr("Estimativa","Estimate"),y=NULL,colour=tr("M\u00e9todo","Method"),shape=tr("M\u00e9todo","Method"),caption=paste(vapply(cap,function(x) paste(strwrap(x,100),collapse="\n"),character(1)),collapse="\n"))+ggplot2::theme(plot.caption=ggplot2::element_text(hjust=0),strip.text.y=ggplot2::element_text(angle=0))
  attr(p,"mixedflow_plot_audit")<-list(component=component,source=source,forest=d,reference=ref,level=level,axis=axis,layout=layout,detail=detail,color=.mf_resolve_color(color,nlevels(d$method),"categorical")$label)
  p
}

.mf_save_plot <- function(p,file,width,height,dpi,units,background) {
  units<-match.arg(units,c("in","cm","mm"))
  if(!is.character(file)||length(file)!=1L||is.na(file)||!nzchar(file)) stop("file must be one output path.",call.=FALSE)
  if(!all(vapply(list(width,height,dpi),function(v) is.numeric(v)&&length(v)==1L&&is.finite(v)&&v>0,logical(1)))) stop("Positive finite width, height and dpi required.",call.=FALSE)
  ext<-tolower(sub("^.*[.]", "", basename(file))); args<-list(filename=file,plot=p,width=width,height=height,dpi=dpi,units=units,bg=background)
  if(ext=="svg") { .mf_need("svglite","SVG graphics export"); args$device<-svglite::svglite }
  if(ext=="pdf" && capabilities("cairo")) args$device<-grDevices::cairo_pdf
  if(ext %in% c("tif","tiff")) { args$device<-"tiff"; args$compression<-"lzw" }
  do.call(ggplot2::ggsave,args)
  if(!file.exists(file)||file.info(file)$size<=0) stop("Graphics export did not create a nonempty file.",call.=FALSE)
  info<-attr(p,"mixedflow_plot_info",exact=TRUE)
  if(!is.null(info$alt)) writeLines(info$alt,paste0(file,".alt.txt"))
  invisible(file)
}
