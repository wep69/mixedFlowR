# Explicit factorial simple effects. No ANOVA-driven selection or relabelling of df.
.mf_factorial_data <- function(object) {
  if (!inherits(object,"mixedflow_fit") || !isTRUE(object$audit$sample$verified)) return(NULL)
  idx <- match(object$audit$sample$ids,rownames(object$data))
  if (anyNA(idx) || anyDuplicated(idx)) return(NULL)
  object$data[idx,,drop=FALSE]
}

.mf_factorial_df <- function(m,ddf) {
  choices <- if(inherits(m,"lmerMod")) c("satterthwaite","kenward-roger","asymptotic") else if(inherits(m,"lme") && !inherits(m,"nlme")) c("containment","asymptotic") else if(inherits(m,c("glmerMod","glmmTMB"))) "asymptotic" else stop("Factorial inference adapter unavailable for this engine.",call.=FALSE)
  if(identical(ddf,"auto")) ddf <- choices[1L]
  if(length(ddf)!=1L || is.na(ddf) || !ddf %in% choices) stop("Requested factorial degrees-of-freedom method is unavailable for this engine.",call.=FALSE)
  args <- list()
  if(inherits(m,"lmerMod")) {
    if(ddf=="satterthwaite") .mf_need("lmerTest","factorial Satterthwaite degrees of freedom")
    if(ddf=="kenward-roger") .mf_need("pbkrtest","factorial Kenward-Roger degrees of freedom")
    args <- list(lmer.df=ddf,disable.lmerTest=FALSE,disable.pbkrtest=FALSE)
  } else if(inherits(m,"lme")) args <- list(mode=ddf)
  else if(inherits(m,"glmmTMB")) args <- list(component="cond",ddf="asymptotic")
  list(method=ddf,args=args)
}

.mf_factorial_tokens <- function(n,axis) {
  greek <- intToUtf8(c(945:961,963:969),multiple=TRUE)
  alphabet <- list(letters,LETTERS,greek)[[axis]]
  k <- seq_len(n)-1L; round <- k %/% length(alphabet)
  paste0(alphabet[k %% length(alphabet)+1L],ifelse(round==0L,"",as.character(round)))
}

.mf_factorial_letters <- function(reject,axis) {
  z <- multcompView::multcompLetters(reject)$LetterMatrix
  # Verify the actual incidence representation, not the spelling of labels.
  if(!identical(rownames(z),rownames(reject))) z <- z[rownames(reject),,drop=FALSE]
  overlap <- tcrossprod(z*1L)>0
  if(any(overlap != !reject)) stop("Letter display does not reproduce pairwise decisions.",call.=FALSE)
  tokens <- .mf_factorial_tokens(ncol(z),axis)
  apply(z,1L,function(x) paste(tokens[x],collapse=" "))
}

.mf_factorial_support <- function(data,means,factors,f,audit) {
  cols <- if(!is.null(audit)) audit$randomization[[f]] else NULL
  repeated <- !is.null(audit) && f %in% audit$repeat_axes
  if(repeated) cols <- unname(audit$roles["subject"])
  if(anyNA(cols)) cols <- NULL
  n <- rep(NA_integer_,nrow(means)); units <- n; ids <- vector("list",nrow(means))
  if(!is.null(data) && all(factors %in% names(data))) {
    global_ids <- if(length(cols) && all(cols %in% names(data))) as.character(.mf_design_id(data,cols)) else NULL
    for(i in seq_len(nrow(means))) {
      keep <- rep(TRUE,nrow(data))
      for(v in factors) keep <- keep & as.character(data[[v]])==as.character(means[[v]][i])
      rows <- data[which(keep),,drop=FALSE]; n[i] <- nrow(rows)
      if(!is.null(global_ids)) {
        ids[[i]] <- unique(global_ids[which(keep)]); units[i] <- length(ids[[i]])
      }
    }
  }
  list(observations=n,units=units,ids=ids,unit_columns=paste(cols,collapse=" + "),repeated=repeated)
}

# Conservative complete-case pairing screen for repeated contrasts; not a MAR test.
.mf_min_shared_subjects <- function(ids,W) {
  if(any(vapply(ids,is.null,logical(1)))) return(NA_integer_)
  n <- apply(W,1L,function(w) length(Reduce(intersect,ids[which(w!=0)])))
  min(n)
}

.mf_factorial_cld <- function(object,factors,adjust,alpha,design_check,ddf,scale,test_scale,level,emm_args) {
  .mf_need("emmeans","factorial estimated marginal means")
  .mf_need("multcompView","factorial compact-letter displays")
  if(!is.character(factors) || length(factors)<1L || length(factors)>3L || anyNA(factors) || any(!nzchar(factors)) || anyDuplicated(factors)) stop("Supply one to three distinct factor names in alphabet order.",call.=FALSE)
  if(length(alpha)!=1L || !is.finite(alpha) || alpha<=0 || alpha>=1 || length(level)!=1L || !is.finite(level) || level<=0 || level>=1) stop("alpha and level must be in (0, 1).",call.=FALSE)
  adjust <- match.arg(adjust,c("tukey","sidak","bonferroni","holm","none","BH","BY"))
  if(adjust=="BH") warning("BH requires independence or suitable positive dependence; BY accommodates arbitrary dependence for valid P values.",call.=FALSE)
  if(!is.list(emm_args) || (length(emm_args) && (is.null(names(emm_args)) || anyDuplicated(names(emm_args)) || !all(names(emm_args) %in% c("weights","at","cov.reduce"))))) stop("emm_args accepts only weights, at and cov.reduce in factorial mode.",call.=FALSE)
  if(length(intersect(factors,names(emm_args$at)))) stop("Do not redefine factorial levels via at; subset the scientific model explicitly.",call.=FALSE)
  if(inherits(object,"emmGrid")) stop("Factorial mode requires a fitted model to audit randomization, data and degrees of freedom.",call.=FALSE)
  status <- .mf_inference_design(object,design_check)
  m <- .mf_model(object); data <- .mf_factorial_data(object)
  audit <- if(inherits(object,"mixedflow_fit")) object$audit$analysis_design else NULL
  if(is.null(data)) stop("Factorial mode requires verified analysis rows.",call.=FALSE)
  if(!all(factors %in% names(data)) || !all(vapply(data[factors],is.factor,logical(1)))) stop("Factorial axes must be fitted factor columns, not numeric covariates.",call.=FALSE)
  if(any(factors %in% c("emmean","estimate","response","rate","prob","SE","df","lower.CL","upper.CL","asymp.LCL","asymp.UCL",".group",paste0("letter_",1:3),paste0("family_",1:3),paste0("units_",1:3),paste0("observations_",1:3)))) stop("Factor name conflicts with reserved output columns.",call.=FALSE)
  if(inherits(m,c("lmerMod","glmerMod"))) {
    oi <- m@optinfo; msg <- as.character(oi$conv$lme4$messages)
    if(!isTRUE(oi$conv$opt==0) || any(!grepl("boundary (singular)",msg,fixed=TRUE))) stop("lme4 convergence not verified.",call.=FALSE)
    if(lme4::isSingular(m)) warning("Singular fit; factorial inference may be fragile.",call.=FALSE)
  }
  if(inherits(m,"glmmTMB") && (!isTRUE(m$sdr$pdHess) || !isTRUE(m$fit$convergence==0))) stop("glmmTMB convergence not verified.",call.=FALSE)
  df <- .mf_factorial_df(m,ddf)
  if(test_scale=="response" && df$method!="asymptotic") stop("Response-difference tests currently require explicitly asymptotic df; use link tests with response display for finite-df methods.",call.=FALSE)
  e <- do.call(emmeans::emmeans,c(list(object=m,specs=factors),df$args,emm_args))
  if(!inherits(e,"emmGrid")) stop("Expected a single factorial EMM grid.",call.=FALSE)
  link <- summary(e,type="link",infer=c(TRUE,FALSE),level=level,adjust="none")
  shown <- summary(e,type=scale,infer=c(TRUE,FALSE),level=level,adjust="none")
  if(!all(factors %in% names(link)) || !all(factors %in% names(shown))) stop("Factorial reference grid is incomplete.",call.=FALSE)
  out <- as.data.frame(shown); link_data <- as.data.frame(link)
  attr(out,"display_estimate_name") <- attr(shown,"estName")
  if(!identical(lapply(out[factors],as.character),lapply(link_data[factors],as.character)) || anyDuplicated(out[factors])) stop("Cannot verify a unique aligned factorial grid.",call.=FALSE)
  if(!all(vapply(factors,function(f) setequal(as.character(out[[f]]),levels(data[[f]])),logical(1)))) stop("Reference grid dropped declared levels; review empty levels explicitly.",call.=FALSE)
  # Do not infer finite-df method from df alone. emmeans summary records its method.
  df_note <- paste(attr(link,"mesg"),collapse="; ")
  if(df$method!="asymptotic" && !grepl(df$method,df_note,ignore.case=TRUE,fixed=FALSE)) stop("Requested df method not confirmed by emmeans; possible fallback.",call.=FALSE)
  estimate_col <- attr(link,"estName") %||% "emmean"
  if(length(estimate_col)!=1L || !estimate_col %in% names(link_data)) stop("Cannot identify the link-scale EMM estimate.",call.=FALSE)
  test_grid <- if(test_scale=="response") emmeans::regrid(e,transform="response") else e
  ledgers <- list(); contrasts <- list(); counter <- 0L
  for(j in seq_along(factors)) {
    f <- factors[j]; others <- factors[-j]
    groups <- if(length(others)) split(seq_len(nrow(out)),.mf_design_id(out,others)) else list(seq_len(nrow(out)))
    lcol <- paste0("letter_",j); fcol <- paste0("family_",j)
    out[[lcol]] <- NA_character_; out[[fcol]] <- NA_character_
    support <- .mf_factorial_support(data,out,factors,f,audit)
    out[[paste0("units_",j)]] <- support$units
    out[[paste0("observations_",j)]] <- support$observations
    for(ii in groups) {
      counter <- counter+1L; id <- sprintf("F%03d",counter); out[[fcol]][ii] <- id
      # Descending link EMM order is presentation only, not model selection.
      ii <- ii[order(-link_data[[estimate_col]][ii],as.character(out[[f]][ii]),na.last=TRUE)]
      n <- length(ii); reason <- "eligible"; note <- ""
      if(n<2L) reason <- "single_level"
      else if(any(!is.finite(link_data[[estimate_col]][ii]))) reason <- "nonestimable_mean"
      else if(anyNA(support$observations[ii]) || any(support$observations[ii]==0L)) reason <- "empty_or_unverified_cell"
      else if(anyNA(support$units[ii])) reason <- "randomization_unit_unverified"
      else if(any(support$units[ii]<2L)) reason <- "insufficient_units"
      else if(status!="declared_not_model_certified") reason <- "design_risk_unresolved"
      shared <- NA_integer_
      if(support$repeated && reason=="eligible") {
        W <- t(utils::combn(n,2L,function(p) as.numeric(seq_len(n)==p[1L])-as.numeric(seq_len(n)==p[2L])))
        shared <- .mf_min_shared_subjects(support$ids[ii],W)
        if(is.na(shared) || shared<2L) reason <- "insufficient_shared_subjects"
      }
      if(any(support$units[ii]<5L,na.rm=TRUE)) note <- "Few declared units per level; approximation may be fragile."
      ledger <- data.frame(family=id,factor=f,alphabet=c("lowercase","uppercase","greek")[j],condition=if(length(others)) paste(paste(others,vapply(others,function(v) as.character(out[[v]][ii[1L]]),character(1)),sep="="),collapse="; ") else "all",n_means=n,n_tests_planned=choose(n,2L),n_tests_returned=0L,df_min=NA_real_,df_max=NA_real_,adjust=adjust,alpha=alpha,test_scale=test_scale,display_scale=scale,df_method=df$method,unit_columns=support$unit_columns,unit_role=if(support$repeated) "repeated_subject" else "randomization",min_units=if(all(is.na(support$units[ii]))) NA_integer_ else min(support$units[ii],na.rm=TRUE),min_shared_subjects=shared,status=reason,note=note,stringsAsFactors=FALSE)
      if(reason=="eligible") {
        g <- test_grid[ii]; p <- emmeans::contrast(g,method="pairwise",by=NULL,adjust="none")
        raw <- summary(p,infer=c(FALSE,TRUE),type="link",adjust="none")
        adj <- if(adjust=="tukey") summary(p,infer=c(FALSE,TRUE),type="link",adjust=adjust) else raw
        cf <- stats::coef(p); cc <- grep("^c[.][0-9]+$",names(cf),value=TRUE)
        if(length(cc)!=choose(n,2L) || nrow(adj)!=length(cc) || nrow(raw)!=nrow(adj) || !identical(as.character(raw$contrast),as.character(adj$contrast)) || !f %in% names(cf) || anyDuplicated(cf[[f]]) || !setequal(as.character(cf[[f]]),as.character(out[[f]][ii]))) stop("Cannot verify pairwise contrast mapping.",call.=FALSE)
        keys <- as.character(out[[f]][ii]); mat <- matrix(FALSE,n,n,dimnames=list(keys,keys)); seen <- mat
        a <- b <- character(length(cc))
        for(k in seq_along(cc)) {
          v <- cf[[cc[k]]]; plus <- which(abs(v-1)<1e-8); minus <- which(abs(v+1)<1e-8)
          if(length(plus)!=1L || length(minus)!=1L || any(abs(v[-c(plus,minus)])>1e-8)) stop("Contrast is not a simple pairwise difference.",call.=FALSE)
          a[k] <- as.character(cf[[f]][plus]); b[k] <- as.character(cf[[f]][minus])
          if(seen[a[k],b[k]]) stop("Duplicated pairwise contrast.",call.=FALSE)
          seen[a[k],b[k]] <- seen[b[k],a[k]] <- TRUE
        }
        if(sum(seen)!=n*(n-1L)) stop("Pairwise family incomplete.",call.=FALSE)
        ledger$n_tests_returned <- nrow(adj)
        if(!all(is.na(adj$df))) { ledger$df_min <- min(adj$df,na.rm=TRUE); ledger$df_max <- max(adj$df,na.rm=TRUE) }
        # Confirm backend did not substitute an adjustment; for ordinary
        # p.adjust methods use the explicitly defined full family instead.
        if(adjust %in% c("holm","bonferroni","none","BH","BY")) adj$p.value <- stats::p.adjust(raw$p.value,method=adjust,n=choose(n,2L))
        if(adjust=="sidak") adj$p.value <- -expm1(choose(n,2L)*log1p(-raw$p.value))
        if(adjust=="tukey" && n>2L && !grepl("tukey",paste(attr(adj,"mesg"),collapse="; "),ignore.case=TRUE)) stop("Tukey adjustment not confirmed by emmeans.",call.=FALSE)
        contrast_table <- as.data.frame(adj); contrast_table$family <- id; contrast_table$factor <- f
        contrast_table$level1 <- a; contrast_table$level2 <- b; contrast_table$p_raw <- raw$p.value
        contrast_table$adjust <- adjust; contrast_table$df_method <- df$method
        contrast_table$test_scale <- test_scale; contrast_table$unit_columns <- support$unit_columns
        contrast_table$alpha <- alpha; contrast_table$fragile_df <- is.finite(adj$df)&adj$df<5
        if(any(contrast_table$fragile_df,na.rm=TRUE)) ledger$note <- paste(ledger$note,"Contrast df below 5; approximation may be fragile.")
        contrasts[[id]] <- contrast_table
        if(any(!is.finite(adj$p.value)) || any(!is.finite(raw$p.value)) || anyNA(adj$df) || any(adj$df<=0)) ledger$status <- "nonestimable_contrast"
        else if((df$method=="asymptotic" && any(is.finite(adj$df))) || (df$method!="asymptotic" && any(!is.finite(adj$df)))) ledger$status <- "df_method_unverified"
        else {
          for(k in seq_along(a)) mat[a[k],b[k]] <- mat[b[k],a[k]] <- adj$p.value[k]<alpha
          out[[lcol]][ii] <- unname(.mf_factorial_letters(mat,j)[keys]); ledger$status <- "letters_returned"
        }
        ledger$backend_notes <- paste(attr(adj,"mesg"),collapse="; ")
      } else ledger$backend_notes <- ""
      ledgers[[id]] <- ledger
    }
  }
  cols <- paste0("letter_",seq_along(factors))
  out$.group <- apply(out[cols],1L,function(x) if(anyNA(x)) NA_character_ else paste(x,collapse=" | "))
  families <- do.call(rbind,ledgers); rownames(families) <- NULL
  if(any(families$status!="letters_returned")) warning("At least one factorial family was withheld; inspect attr(result, 'families').",call.=FALSE)
  attr(out,"families") <- families; attr(out,"contrasts") <- if(length(contrasts)) do.call(rbind,contrasts) else data.frame()
  attr(out,"means_link") <- link_data
  attr(out,"inference") <- list(factors=factors,alpha=alpha,level=level,adjust=adjust,family_scope="one factor within each combination of other factors",df_method=df$method,df_note=df_note,display_scale=scale,test_scale=test_scale,design_status=status,weights=emm_args$weights %||% "emmeans default",notes="Shared symbols indicate non-rejection, not equivalence. Marginal mean intervals are pointwise. Unit counts and df are not proof of independent replication. No pooled adjustment across families. BH and BY letters encode FDR-adjusted decisions, not FWER or equivalence. Response display is back-transformed, not integrated over random effects.")
  out
}
