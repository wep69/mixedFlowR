# Contracts for fixed-effect inference. No backend substitution.
.mf_inference_design <- function(object, design_check=c("warn","error")) {
  design_check <- match.arg(design_check)
  a <- if (inherits(object,"mixedflow_fit")) object$audit$analysis_design else NULL
  if (is.null(a)) {
    status <- if (inherits(object,"mixedflow_fit") && !is.null(object$design)) "analysis_units_unverified" else "not_declared"
  } else {
    risk <- any(vapply(a$replication_by_treatment,function(x) isTRUE(x$unreplicated) || isTRUE(x$assignment_conflict),logical(1))) ||
      is.null(a$randomization) || length(a$undeclared_treatments)>0L || length(a$measurement_keys$duplicate_rows)>0L || (length(a$repeat_axes)>0L && is.null(a$measurement_keys))
    stratum_risk <- any(object$audit$stratum_check$status!="group_partition_present")
    status <- if (risk) "replication_risk" else if(stratum_risk) "stratum_unverified" else "declared_not_model_certified"
  }
  if (status %in% c("replication_risk","analysis_units_unverified","stratum_unverified") || (design_check=="error" && status=="not_declared")) {
    msg <- paste("Experimental-unit audit:",status,". Inference cannot establish independent replication.")
    if (design_check=="error") stop(msg,call.=FALSE) else warning(msg,call.=FALSE)
  }
  status
}

.mf_fixed_matrix <- function(m) {
  if (inherits(m,"lme") && !inherits(m,"nlme")) {
    s <- .mf_sample(m)
    if (!isTRUE(s$verified)) stop("Cannot establish nlme fixed design matrix.",call.=FALSE)
    return(stats::model.matrix(stats::delete.response(stats::terms(m)),s$frame,contrasts.arg=m$contrasts))
  }
  if (inherits(m,"glmmTMB")) return(stats::model.matrix(m,component="cond"))
  stats::model.matrix(m)
}

.mf_fixed_design_guard <- function(m) {
  if (inherits(m,"glmmTMB") && (!isTRUE(m$sdr$pdHess) || !isTRUE(m$fit$convergence==0)))
    stop("glmmTMB convergence or Hessian not verified; inference withheld.",call.=FALSE)
  if (inherits(m,c("lmerMod","glmerMod"))) {
    oi <- m@optinfo; msgs <- as.character(oi$conv$lme4$messages)
    if (!isTRUE(oi$conv$opt==0) || any(!grepl("boundary (singular)",msgs,fixed=TRUE)))
      stop("lme4 convergence not verified; inference withheld.",call.=FALSE)
    if (lme4::isSingular(m)) warning("Singular fit: inference may be fragile; no automatic simplification.",call.=FALSE)
  }
  X <- .mf_fixed_matrix(m)
  if (!is.matrix(X) || !ncol(X) || any(!is.finite(X)) || length(attr(X,"col.dropped")) || qr(X)$rank != ncol(X))
    stop("Rank-deficient or unverifiable fixed design. Specify estimable contrasts; no omnibus or coefficient table certified.",call.=FALSE)
  X
}

.mf_tmb_ddf_guard <- function(m, ddf, method_class) {
  .mf_need("glmmTMB","glmmTMB inference")
  .mf_check_tmb()
  if (method_class=="Anova") .mf_need("car","glmmTMB omnibus inference")
  method <- utils::getS3method(method_class,"glmmTMB",optional=TRUE)
  if (is.null(method) && method_class=="Anova") method <- utils::getS3method("Anova","glmmTMB",optional=TRUE,envir=asNamespace("car"))
  if (is.null(method) || !"ddf" %in% names(formals(method)))
    stop("Installed glmmTMB method lacks explicit ddf capability; upgrade to a documented compatible version. No fallback.",call.=FALSE)
  f <- stats::family(m)
  if (!identical(f$family,"gaussian") || !identical(f$link,"identity"))
    stop("Small-sample glmmTMB corrections are restricted to Gaussian identity models pending GLMM validation.",call.=FALSE)
  vc <- glmmTMB::VarCorr(m)
  if (!length(vc$cond) || length(glmmTMB::fixef(m)$zi) ||
      !identical(names(glmmTMB::fixef(m)$disp),"(Intercept)") || !is.finite(stats::sigma(m)) || stats::sigma(m)<=0)
    stop("Small-sample glmmTMB correction requires conditional random effects and an estimated homogeneous residual dispersion, without zero inflation.",call.=FALSE)
  if (ddf=="Kenward-Roger" && !isTRUE(m$modelInfo$REML)) stop("Kenward-Roger requires REML.",call.=FALSE)
  if (!is.null(stats::getCall(m)$map)) stop("Mapped coefficients are not supported for small-sample inference.",call.=FALSE)
  invisible(TRUE)
}

.mf_lmer_ddf <- function(m,ddf) {
  .mf_need("lmerTest","small-sample fixed-effect inference")
  if (ddf=="Kenward-Roger") {
    .mf_need("pbkrtest","Kenward-Roger inference")
    if (!lme4::isREML(m)) stop("Kenward-Roger requires a REML fit.",call.=FALSE)
  }
  if (inherits(m,"lmerModLmerTest")) m else lmerTest::as_lmerModLmerTest(m)
}

.mf_coefficient_summary <- function(object,ddf) {
  m <- .mf_model(object); eng <- .mf_engine(object)
  if (eng=="lme4" && inherits(m,"lmerMod") && ddf %in% c("Satterthwaite","Kenward-Roger")) {
    s <- stats::coef(summary(.mf_lmer_ddf(m,ddf),ddf=ddf)); method <- ddf
  } else if (eng=="nlme" && inherits(m,"lme") && !inherits(m,"nlme") && ddf=="backend") {
    s <- summary(m)$tTable; method <- "nlme containment approximation (native)"
  } else if (eng=="glmmTMB" && ddf %in% c("Satterthwaite","Kenward-Roger")) {
    .mf_tmb_ddf_guard(m,ddf,"summary")
    s <- summary(m,ddf=tolower(ddf))$coefficients$cond; method <- ddf
  } else if (ddf=="asymptotic" && eng %in% c("lme4","nlme","glmmTMB") && !inherits(m,"nlme")) {
    if (eng=="glmmTMB") {
      b <- glmmTMB::fixef(m)$cond; V <- stats::vcov(m)$cond
      if (!identical(names(b),rownames(V))) stop("Conditional covariance names differ.",call.=FALSE)
      s <- cbind(Estimate=b,`Std. Error`=sqrt(diag(V)))
    } else {
      d <- .mf_tidy_fixed(object)
      s <- cbind(Estimate=d$estimate,`Std. Error`=d$std.error); rownames(s)<-d$term
    }
    method <- "asymptotic Wald normal"
  } else if (eng=="lme4" && inherits(m,"glmerMod") && ddf=="backend") {
    s <- stats::coef(summary(m)); method <- "asymptotic Wald normal"
  } else if (eng=="glmmTMB" && ddf=="backend") {
    # Explicit normal approximation, independent of global glmmTMB.df option.
    return(.mf_coefficient_summary(object,"asymptotic"))
  } else if (eng=="lme4" && inherits(m,"lmerMod") && ddf=="backend") {
    s <- stats::coef(summary(m)); method <- "native lmer (no denominator df or P)"
  } else stop("Requested coefficient inference is unavailable for this engine/class; no fallback.",call.=FALSE)
  if (!is.matrix(s) || is.null(rownames(s)) || anyDuplicated(rownames(s))) stop("Unexpected native coefficient summary.",call.=FALSE)
  dfcol <- which(tolower(colnames(s)) %in% c("df","den df","dendf"))
  finite_df <- ddf %in% c("Satterthwaite","Kenward-Roger") || (eng=="nlme" && ddf=="backend")
  if (finite_df && (length(dfcol)!=1L || any(!is.finite(s[,dfcol])) || any(s[,dfcol]<=0))) stop("Requested denominator degrees of freedom unavailable; no fallback.",call.=FALSE)
  est <- unname(s[,1L]); se <- unname(s[,2L]); stat <- est/se
  if (any(!is.finite(est)) || any(!is.finite(se)|se<=0)) stop("Nonfinite or nonpositive coefficient uncertainty.",call.=FALSE)
  df <- if (finite_df) unname(s[,dfcol]) else if (startsWith(method,"native lmer")) rep(NA_real_,length(est)) else rep(Inf,length(est))
  pv <- ifelse(is.na(df),NA_real_,2*stats::pt(abs(stat),df=df,lower.tail=FALSE))
  data.frame(term=rownames(s),estimate=est,std.error=se,df=df,statistic=stat,p.value=pv,ddf.method=method,row.names=NULL)
}

.mf_fixed_report <- function(object,ddf=c("backend","Satterthwaite","Kenward-Roger","asymptotic"),
                             ci="wald",level=.95,scale=c("link","response","both"),B=999L,seed=123L,
                             design_check=c("warn","error"),min_valid=.95) {
  ddf <- match.arg(ddf); scale<-match.arg(scale); design_check<-match.arg(design_check)
  ci <- match.arg(ci,c("wald","profile","bootstrap"),several.ok=TRUE)
  if (!is.numeric(level) || length(level)!=1L || !is.finite(level) || level<=0 || level>=1) stop("level must be in (0,1).",call.=FALSE)
  status <- .mf_inference_design(object,design_check)
  m <- .mf_model(object); eng <- .mf_engine(object)
  if (!eng %in% c("lme4","nlme","glmmTMB") || inherits(m,"nlme")) stop("Enhanced fixed report is unavailable for this model class.",call.=FALSE)
  X <- .mf_fixed_design_guard(m)
  d <- .mf_coefficient_summary(object,ddf)
  if (!identical(colnames(X),d$term)) stop("Coefficient names and fixed design columns differ.",call.=FALSE)
  d$level<-level; d$component<-"conditional"; d$design.status<-status
  f <- if (eng=="nlme") stats::gaussian() else stats::family(m)
  d$link<-f$link; d$scale<-"link"; d$estimand<-"conditional coefficient"; d$null<-0
  if ("wald" %in% ci) {
    # Native lmer does not supply denominator df. The normal Wald interval is explicitly labeled, not a t test.
    q <- stats::qt((1+level)/2,ifelse(is.na(d$df),Inf,d$df))
    d$wald.lower <- d$estimate-q*d$std.error; d$wald.upper<-d$estimate+q*d$std.error
    d$wald.method<-ifelse(!is.na(d$df) & is.finite(d$df),"t interval", "normal approximation")
  }
  if ("profile" %in% ci) {
    if (eng!="lme4") stop("Profile fixed intervals currently available only for lme4; no fallback.",call.=FALSE)
    z <- stats::confint(m,parm=d$term,level=level,method="profile")
    if (!setequal(rownames(z),d$term) || any(!is.finite(z))) stop("Profile intervals missing or nonfinite.",call.=FALSE)
    d$profile.lower<-z[d$term,1L]; d$profile.upper<-z[d$term,2L]
  }
  boot <- NULL
  if ("bootstrap" %in% ci) {
    if (!eng %in% c("lme4","glmmTMB")) stop("Audited fixed bootstrap requires lme4 or eligible glmmTMB; no fallback.",call.=FALSE)
    B <- .mf_boot_integer(B,"B",20L)
    boot <- mixed_boot(object,"fixed",B=B,level=level,seed=seed,min_valid=min_valid,design_check=design_check)
    if(!identical(names(boot$t0),d$term)||!isTRUE(all.equal(unname(boot$t0),d$estimate,tolerance=1e-8))) stop("Fixed bootstrap estimand mismatch.",call.=FALSE)
    d$bootstrap.lower<-boot$confint[,1L]; d$bootstrap.upper<-boot$confint[,2L]; d$bootstrap.B<-B
    d$bootstrap.singular<-sum(boot$ledger$singular %in% TRUE); d$bootstrap.seed<-seed
    d$bootstrap.valid<-unname(boot$valid); d$bootstrap.failed<-unname(boot$failed)
    d$bootstrap.method<-ifelse(is.finite(d$bootstrap.lower),"parametric percentile; pointwise","withheld")
  }
  if (scale!="link") {
    if (!f$link %in% c("identity","log","logit")) stop("Coefficient response transformation is undefined here; use EMMs/predictions with explicit estimand.",call.=FALSE)
    r <- d; r$scale <- if (f$link=="identity") "response" else "ratio"
    if (f$link!="identity") {
      r$estimand <- if (f$link=="log") "conditional multiplicative coefficient" else "conditional odds multiplier"
      r$estimand[r$term=="(Intercept)"] <- if (f$link=="log") "conditional baseline mean" else "conditional baseline odds"
      r$scale[r$term=="(Intercept)"] <- if (f$link=="log") "response" else "odds"
      r$estimate<-exp(d$estimate); r$std.error<-r$estimate*d$std.error; r$null<-1
      for (nm in grep("[.](lower|upper)$",names(r),value=TRUE)) r[[nm]]<-exp(r[[nm]])
      if (any(!is.finite(r$estimate)|r$estimate<=0) || any(!is.finite(r$std.error)|r$std.error<=0) ||
          any(vapply(r[grep("[.](lower|upper)$",names(r),value=TRUE)],function(x) any(!is.na(x)&(!is.finite(x)|x<=0)),logical(1)))) stop("Transformed coefficient uncertainty overflow/underflow.",call.=FALSE)
      # Tests still refer to beta=0 on link scale; not a response-scale Wald statistic.
    }
    d <- if (scale=="both") rbind(d,r) else r
  }
  d$test.scale <- "link"
  d$statistic.type <- ifelse(is.na(d$df),"t ratio without reference df",ifelse(is.finite(d$df),"t","z"))
  if(!is.null(boot)) attr(d,"bootstrap")<-boot
  attr(d,"coding")<-attr(X,"contrasts")
  attr(d,"factor_levels")<-tryCatch(lapply(Filter(is.factor, .mf_sample(m)$frame),levels),error=function(e) NULL)
  attr(d,"notes")<-c("Coefficients use the fitted design coding; interactions condition main effects on reference values.","Log/logit exponentiation gives conditional coefficient multipliers, not marginal response means. Intercept is a baseline mean/odds at zero predictor values and random effects zero.","P values are unadjusted tests on the link scale. Native lmer lacks denominator df; normal Wald intervals do not supply small-sample inference.","Experimental-unit audit is not proof that the fitted covariance matches randomization.")
  d
}
