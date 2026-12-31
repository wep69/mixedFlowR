# Audited contrast families. No selection by observed P values.
.mf_contrast_plan <- function(method, keys, control=NULL, tol=1e-8) {
  if(is.list(method)) {
    if(!length(method) || is.null(names(method)) || anyNA(names(method)) || any(!nzchar(names(method))) || anyDuplicated(names(method))) stop("Planned contrasts require unique names.",call.=FALSE)
    for(v in method) {
      if(!is.numeric(v) || any(!is.finite(v)) || is.null(names(v)) || anyDuplicated(names(v)) || !setequal(names(v),keys) || length(v)!=length(keys)) stop("Each planned coefficient vector must name every factor level exactly once.",call.=FALSE)
      if(max(abs(v))==0 || abs(sum(v/max(abs(v))))>tol) stop("Each planned contrast must be nonzero and sum to zero.",call.=FALSE)
    }
    if(!is.null(control)) stop("control is only for treatment-versus-control comparisons.",call.=FALSE)
    w <- lapply(method,function(v) unname(v[keys])); kind <- "planned"
  } else {
    if(length(method)!=1L || !is.character(method) || is.na(method) || !method %in% c("pairwise","revpairwise","tukey","dunnett","trt.vs.ctrl")) stop("Audited method must be pairwise, revpairwise, tukey, dunnett, trt.vs.ctrl or a named list.",call.=FALSE)
    kind <- if(method %in% c("dunnett","trt.vs.ctrl")) "control" else "pairwise"
    if(kind=="control") {
      if(!is.character(control) || length(control)!=1L || is.na(control) || !control %in% keys) stop("Specify exactly one control by its factor-level label.",call.=FALSE)
      w <- lapply(setdiff(keys,control),function(k) as.numeric(keys==k)-as.numeric(keys==control))
      names(w) <- paste(setdiff(keys,control),"vs",control)
    } else {
      if(!is.null(control)) stop("control is only for treatment-versus-control comparisons.",call.=FALSE)
      pairs <- utils::combn(seq_along(keys),2L,simplify=FALSE)
      if(method=="revpairwise") pairs <- lapply(pairs,rev)
      w <- lapply(pairs,function(p) as.numeric(seq_along(keys)==p[1L])-as.numeric(seq_along(keys)==p[2L]))
      names(w) <- vapply(pairs,function(p) paste(keys[p],collapse=" vs "),character(1))
    }
  }
  if(anyDuplicated(names(w))) stop("Contrast labels are ambiguous.",call.=FALSE)
  W <- do.call(rbind,w); colnames(W) <- keys
  norm <- W/apply(abs(W),1L,max); norm <- norm/sqrt(rowSums(norm^2))
  dots <- tcrossprod(norm); diag(dots) <- 0
  list(kind=kind,weights=w,W=W,orthogonal=all(abs(dots)<=tol),max_abs_cosine=max(abs(dots)),rank=qr(norm,tol=tol)$rank)
}

.mf_contrast_adjust <- function(kind,adjust) {
  if(length(adjust)!=1L || !is.character(adjust) || is.na(adjust) || !adjust %in% c("tukey","dunnettx","mvt","holm","bonferroni","sidak","none","BH","BY")) stop("Unsupported audited adjustment.",call.=FALSE)
  if(adjust=="tukey" && kind!="pairwise") stop("Tukey requires a complete pairwise family.",call.=FALSE)
  if(adjust=="dunnettx" && kind!="control") stop("dunnettx requires a single-control family.",call.=FALSE)
  adjust
}

.mf_audited_contrasts <- function(object,factor,by,method,adjust,control,ddf,test_scale,alpha,level,emm_args,seed,family_scope="within") {
  .mf_need("emmeans","audited contrasts")
  axes <- c(factor,by)
  if(!is.character(factor) || length(factor)!=1L || !is.character(by) || length(by)>2L || anyNA(axes) || any(!nzchar(axes)) || anyDuplicated(axes)) stop("Supply one focal factor and zero to two distinct by factors.",call.=FALSE)
  if(length(alpha)!=1L || !is.numeric(alpha) || !is.finite(alpha) || alpha<=0 || alpha>=1 || length(level)!=1L || !is.numeric(level) || !is.finite(level) || level<=0 || level>=1) stop("alpha and level must be in (0, 1).",call.=FALSE)
  if(!is.list(emm_args) || (length(emm_args) && (is.null(names(emm_args)) || anyDuplicated(names(emm_args)) || !all(names(emm_args) %in% c("weights","at","cov.reduce")))) || length(intersect(axes,names(emm_args$at)))) stop("emm_args may only specify weights, at (non-family covariates) and cov.reduce.",call.=FALSE)
  if(!is.numeric(seed) || length(seed)!=1L || !is.finite(seed) || abs(seed)>.Machine$integer.max || seed!=floor(seed)) stop("seed must be a finite integer.",call.=FALSE)
  status <- .mf_inference_design(object,"error")
  data <- .mf_factorial_data(object); m <- .mf_model(object)
  if(is.null(data) || !all(axes %in% names(data)) || !all(vapply(data[axes],is.factor,logical(1)))) stop("Audited contrasts require verified analysis rows and fitted factor columns.",call.=FALSE)
  audit <- object$audit$analysis_design
  if(!all(axes %in% c(names(audit$randomization),audit$repeat_axes))) stop("Declare randomization or repeated-axis role for every family factor.",call.=FALSE)
  reserved <- c("contrast","estimate","emmean","response","rate","prob","SE","df","p.value","lower.CL","upper.CL","asymp.LCL","asymp.UCL","t.ratio","z.ratio","family","factor","method","adjust","p_raw","alpha","reject","test_scale","df_method","interval_scope","unit_columns","min_units","min_shared_subjects","contrast_id","p_within","adjust_within","adjust_scope","adjust_n","adjust_family","error_control")
  if(any(axes %in% reserved)) stop("Family factor conflicts with reserved output columns.",call.=FALSE)
  if(inherits(m,c("lmerMod","glmerMod"))) {
    oi <- m@optinfo; msg <- as.character(oi$conv$lme4$messages)
    if(!isTRUE(oi$conv$opt==0) || any(!grepl("boundary (singular)",msg,fixed=TRUE))) stop("lme4 convergence not verified.",call.=FALSE)
    if(lme4::isSingular(m)) warning("Singular fit; contrast inference may be fragile.",call.=FALSE)
  }
  if(inherits(m,"glmmTMB") && (!isTRUE(m$sdr$pdHess) || !isTRUE(m$fit$convergence==0))) stop("glmmTMB convergence not verified.",call.=FALSE)
  df <- .mf_factorial_df(m,ddf)
  if(test_scale=="response" && df$method!="asymptotic") stop("Response-difference tests require asymptotic df in this adapter.",call.=FALSE)
  e <- do.call(emmeans::emmeans,c(list(object=m,specs=axes),df$args,emm_args))
  if(!inherits(e,"emmGrid")) stop("Expected one EMM grid.",call.=FALSE)
  link <- summary(e,type="link",infer=c(FALSE,FALSE),adjust="none")
  z <- as.data.frame(link); est <- attr(link,"estName") %||% "emmean"
  if(!all(c(axes,est) %in% names(z)) || anyDuplicated(z[axes]) || !all(vapply(axes,function(f) setequal(as.character(z[[f]]),levels(data[[f]])),logical(1)))) stop("Cannot verify full family grid.",call.=FALSE)
  if(df$method!="asymptotic" && !grepl(df$method,paste(attr(link,"mesg"),collapse="; "),ignore.case=TRUE)) stop("Requested df method not confirmed by emmeans.",call.=FALSE)
  keys <- levels(data[[factor]])
  if(length(keys)<2L) stop("At least two factor levels required.",call.=FALSE)
  plan <- .mf_contrast_plan(method,keys,control)
  adjust <- .mf_contrast_adjust(plan$kind,adjust)
  if(family_scope=="pooled" && !adjust %in% c("BH","BY","holm","bonferroni")) stop("Pooled adjustment requires BH, BY, Holm or Bonferroni on raw P values.",call.=FALSE)
  if(adjust=="BH") warning("BH requires independence or suitable positive dependence; BY accommodates arbitrary dependence for valid P values.",call.=FALSE)
  if(adjust=="none" && nrow(plan$W)>1L) warning("Unadjusted family; no multiplicity control is claimed, even for orthogonal contrasts.",call.=FALSE)
  if(adjust=="sidak") warning("Sidak requires suitable dependence assumptions; no universal FWER claim.",call.=FALSE)
  if(adjust=="dunnettx") warning("dunnettx approximates Dunnett using a reference correlation of 0.5; prefer mvt when correlations differ.",call.=FALSE)
  grid <- if(test_scale=="response") emmeans::regrid(e,transform="response") else e
  support <- .mf_factorial_support(data,z,axes,factor,audit)
  groups <- if(length(by)) split(seq_len(nrow(z)),.mf_design_id(z,by)) else list(seq_len(nrow(z)))
  tables <- list(); ledgers <- list(); grids <- list(); coefs <- list(); covariance <- list()
  for(j in seq_along(groups)) {
    ii <- groups[[j]]; id <- sprintf("C%03d",j)
    if(length(ii)!=length(keys) || !setequal(as.character(z[[factor]][ii]),keys)) stop("Incomplete family grid.",call.=FALSE)
    ii <- ii[match(keys,as.character(z[[factor]][ii]))]
    if(any(!is.finite(z[[est]][ii])) || anyNA(support$units[ii]) || anyNA(support$observations[ii]) || any(support$units[ii]<2L) || any(support$observations[ii]<1L)) stop(paste("Family",id,"has nonestimable or insufficiently replicated cells; no audited contrasts returned."),call.=FALSE)
    shared <- if(support$repeated) .mf_min_shared_subjects(support$ids[ii],plan$W) else NA_integer_
    if(support$repeated && (is.na(shared) || shared<2L)) stop(paste("Family",id,"has fewer than two shared subjects for a repeated contrast."),call.=FALSE)
    g <- grid[ii]; sz <- as.data.frame(summary(g,type="link",infer=c(FALSE,FALSE),adjust="none"))
    if(!identical(as.character(sz[[factor]]),keys)) stop("Subset grid order not verified.",call.=FALSE)
    p <- if(plan$kind=="pairwise") emmeans::contrast(g,method=if(method=="revpairwise") "revpairwise" else "pairwise",by=NULL,adjust="none") else if(plan$kind=="control") emmeans::contrast(g,method="trt.vs.ctrl",ref=match(control,keys),by=NULL,adjust="none") else emmeans::contrast(g,method=plan$weights,by=NULL,adjust="none")
    cf <- stats::coef(p); cc <- grep("^c[.][0-9]+$",names(cf),value=TRUE)
    if(!factor %in% names(cf) || !identical(as.character(cf[[factor]]),keys) || length(cc)!=nrow(plan$W)) stop("Cannot verify contrast coefficient mapping.",call.=FALSE)
    actual <- t(as.matrix(cf[cc])); rownames(actual) <- NULL; colnames(actual) <- keys
    if(!isTRUE(all.equal(unname(actual),unname(plan$W),tolerance=1e-8))) stop("Native contrast coefficients differ from requested plan.",call.=FALSE)
    raw <- summary(p,infer=c(TRUE,TRUE),type="link",adjust="none",level=level)
    if(nrow(raw)!=nrow(plan$W) || any(!is.finite(raw$p.value)) || any(!is.finite(raw$SE)) || any(raw$SE<=0) || anyNA(raw$df) || any(raw$df<=0) || (df$method=="asymptotic" && any(is.finite(raw$df))) || (df$method!="asymptotic" && any(!is.finite(raw$df)))) stop(paste("Family",id,"contains nonestimable contrasts or unverified df."),call.=FALSE)
    actual_adjust <- if(nrow(raw)==1L) "none" else adjust
    # Preserve pointwise intervals for Holm and Sidak; simultaneous intervals only from verified backend methods.
    adj <- raw; interval_scope <- "pointwise"
    if(actual_adjust %in% c("tukey","dunnettx","mvt","bonferroni")) {
      if(actual_adjust=="mvt") {
        .mf_need("withr","reproducible multivariate-t adjustment")
        adj <- withr::with_seed(seed,summary(p,infer=c(TRUE,TRUE),type="link",adjust=actual_adjust,level=level))
      } else adj <- summary(p,infer=c(TRUE,TRUE),type="link",adjust=actual_adjust,level=level)
      if(!identical(as.character(adj$contrast),as.character(raw$contrast)) || !grepl(actual_adjust,paste(attr(adj,"mesg"),collapse="; "),ignore.case=TRUE,fixed=FALSE) || any(!is.finite(adj$p.value))) stop("Requested backend adjustment not verified.",call.=FALSE)
      interval_scope <- "backend_simultaneous"
    }
    if(actual_adjust %in% c("holm","BH","BY")) adj$p.value <- stats::p.adjust(raw$p.value,actual_adjust)
    if(actual_adjust=="sidak") adj$p.value <- -expm1(nrow(raw)*log1p(-raw$p.value))
    V <- stats::vcov(p); if(!is.matrix(V) || nrow(V)!=nrow(raw) || ncol(V)!=nrow(raw) || any(!is.finite(V)) || any(diag(V)<=0)) stop("Contrast covariance not verified.",call.=FALSE)
    cor <- stats::cov2cor(V); diag(cor) <- 0
    tab <- as.data.frame(adj); tab$family <- id; tab$factor <- factor; tab$method <- plan$kind; tab$adjust <- actual_adjust; tab$p_raw <- raw$p.value; tab$alpha <- alpha; tab$reject <- tab$p.value<alpha; tab$test_scale <- test_scale; tab$df_method <- df$method; tab$interval_scope <- interval_scope; tab$unit_columns <- support$unit_columns; tab$min_units <- min(support$units[ii]); tab$min_shared_subjects <- shared
    tab$contrast_id <- sprintf("%s_%03d",id,seq_len(nrow(tab)))
    for(v in by) tab[[v]] <- z[[v]][ii[1L]]
    tables[[id]] <- tab; grids[[id]] <- p; coefs[[id]] <- plan$W; covariance[[id]] <- V
    ledgers[[id]] <- data.frame(family=id,condition=if(length(by)) paste(paste(by,vapply(by,function(v) as.character(z[[v]][ii[1L]]),character(1)),sep="="),collapse="; ") else "all",method=plan$kind,n_tests=nrow(tab),requested_adjust=adjust,actual_adjust=actual_adjust,alpha=alpha,df_method=df$method,df_min=min(tab$df),df_max=max(tab$df),min_units=min(tab$min_units),min_shared_subjects=shared,unit_columns=support$unit_columns,coefficient_orthogonal=plan$orthogonal,coefficient_rank=plan$rank,max_abs_coefficient_cosine=plan$max_abs_cosine,max_abs_estimate_correlation=max(abs(cor)),interval_scope=interval_scope,backend_notes=paste(attr(adj,"mesg"),collapse="; "),fragile=min(tab$min_units)<5L || any(tab$df<5),stringsAsFactors=FALSE)
  }
  out <- do.call(rbind,tables); rownames(out) <- NULL
  out$p_within <- out$p.value; out$adjust_within <- out$adjust
  out$adjust_scope <- family_scope; out$adjust_family <- out$family
  out$adjust_n <- as.integer(stats::ave(out$p_raw,out$family,FUN=length))
  if(family_scope=="pooled") {
    out$p.value <- .mf_pool_p(out$p_raw,adjust); out$adjust <- adjust
    out$reject <- out$p.value<alpha; out$adjust_n <- nrow(out); out$adjust_family <- "pooled"
    # Within-slice Bonferroni intervals are not pooled intervals. Restore raw intervals.
    for(id in names(grids)) {
      a <- as.data.frame(summary(grids[[id]],infer=c(TRUE,TRUE),type="link",adjust="none",level=level))
      ix <- which(out$family==id)
      if(!identical(as.character(out$contrast[ix]),as.character(a$contrast))) stop("Pooled interval mapping unverified.",call.=FALSE)
      for(nm in intersect(c("lower.CL","upper.CL","asymp.LCL","asymp.UCL"),names(a))) out[ix,nm] <- a[[nm]]
    }
    out$interval_scope <- "pointwise"
  }
  out$error_control <- ifelse(out$adjust %in% c("BH","BY"),"FDR",ifelse(out$adjust=="none","none","FWER_target"))
  fam <- do.call(rbind,ledgers); fam$adjust_scope <- family_scope; fam$final_adjust <- if(family_scope=="pooled") adjust else fam$actual_adjust
  fam$final_n <- if(family_scope=="pooled") nrow(out) else fam$n_tests
  if(family_scope=="pooled") fam$interval_scope <- "pointwise"
  attr(out,"families") <- fam; attr(out,"coefficients") <- coefs; attr(out,"contrast_covariance") <- covariance; attr(out,"grids") <- grids
  attr(out,"inference") <- list(factor=factor,by=by,method=plan$kind,control=control,alpha=alpha,level=level,test_scale=test_scale,df_method=df$method,design_status=status,seed=seed,weights=emm_args$weights %||% "emmeans default",family_scope=family_scope,adjust=adjust,notes="Two-sided tests. Pooled adjustments use raw P values once across all declared slices of this focal factor; within-slice adjustments remain descriptive only. BH requires independence or suitable positive dependence; BY allows arbitrary dependence with valid P values. Coefficient orthogonality does not establish uncorrelated estimates or independence. Response differences use delta-method regridding; no integration over random effects. Control mvt uses estimated covariance and backend df approximation. Pointwise intervals do not match adjusted tests.")
  out
}
