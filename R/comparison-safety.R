# Internal comparison contracts. Unknown evidence is never treated as equality.
.mf_sample <- function(m) {
  tryCatch({
    n <- stats::nobs(m)
    if (inherits(m, "lme") && !inherits(m, "nlme")) {
      dat <- nlme::getData(m)
      if (!is.data.frame(dat)) stop("nlme analysis rows unavailable")
      # getData may retain excluded rows under na.exclude. Use native group row IDs.
      ids <- rownames(m$groups)
      if (is.null(ids) || length(ids)!=n || anyDuplicated(ids) || !all(ids %in% rownames(dat)))
        stop("nlme analysis-row IDs unavailable")
      dat <- dat[match(ids,rownames(dat)),,drop=FALSE]
      mf <- stats::model.frame(stats::formula(m), data=dat, na.action=stats::na.fail)
      ids <- rownames(dat)
    } else if (inherits(m, "nlme")) {
      # Nonlinear nlme fits: model.frame() cannot evaluate self-start
      # terms, and getData() cannot re-evaluate the recorded data symbol.
      # The wrapper binds the fitting data in the formula environment;
      # native group row names identify the analysis rows in order.
      ids <- rownames(m$groups)
      if (is.null(ids) || length(ids)!=n || anyDuplicated(ids))
        stop("nlme analysis-row IDs unavailable")
      env <- environment(stats::formula(m))
      dat <- if (!is.null(env) && exists("..mf_data",envir=env,inherits=FALSE))
        get("..mf_data",envir=env,inherits=FALSE) else
        tryCatch(nlme::getData(m),error=function(e) NULL)
      if (!is.data.frame(dat) || !all(ids %in% rownames(dat)))
        stop("nlme analysis rows unavailable")
      dat <- dat[match(ids,rownames(dat)),,drop=FALSE]
      vars <- intersect(all.vars(stats::formula(m)),names(dat))
      lhs <- stats::formula(m)[[2L]]
      if (!is.symbol(lhs) || !as.character(lhs) %in% names(dat))
        stop("nlme analysis response unavailable")
      mf <- dat[,unique(c(as.character(lhs),vars)),drop=FALSE]
      if (anyNA(mf)) stop("nlme analysis frame contains missing values")
    } else if (inherits(m, c("lmerMod", "glmerMod", "glmmTMB", "rlmerMod"))) {
      mf <- stats::model.frame(m)
      ids <- rownames(mf)
      dat <- mf
    } else stop("analysis-row adapter unavailable")
    if (is.null(ids) || length(ids)!=n || nrow(mf)!=n || anyNA(ids) || anyDuplicated(ids))
      stop("analysis rows cannot be uniquely identified")
    y <- if (inherits(m,"nlme")) mf[[1L]] else stats::model.response(mf)
    if (is.null(y) || anyNA(y)) stop("analysis response unavailable")
    w <- stats::model.weights(mf); if (is.null(w)) w <- rep(1,n)
    o <- stats::model.offset(mf); if (is.null(o)) o <- rep(0,n)
    list(verified=TRUE, ids=ids, response=y, weights=as.numeric(w),
         offset=as.numeric(o), frame=mf, n=n)
  }, error=function(e) list(verified=FALSE, reason=conditionMessage(e)))
}

.mf_equal <- function(a,b) isTRUE(all.equal(a,b,tolerance=0,check.attributes=TRUE))

.mf_fit_sample <- function(x) {
  m <- .mf_model(x)
  # The wrapper stores the snapshot taken at fitting time, not a new evaluation.
  if (inherits(x,"mixedflow_fit") && !is.null(x$audit$sample)) x$audit$sample else .mf_sample(m)
}

.mf_comparison_record <- function(x) {
  m <- .mf_model(x); eng <- .mf_engine(x)
  supported <- inherits(m,c("lmerMod","glmerMod","glmmTMB")) ||
    (inherits(m,"lme") && !inherits(m,"nlme"))
  if (!supported || !eng %in% c("lme4","nlme","glmmTMB"))
    stop("Likelihood comparison is unavailable for this engine/model class. Use its dedicated comparison workflow.",call.=FALSE)
  s <- .mf_fit_sample(x)
  if (!isTRUE(s$verified)) stop("Cannot verify analysis rows: ",s$reason,call.=FALSE)
  f <- if (eng=="nlme") stats::gaussian() else stats::family(m)
  ll <- stats::logLik(m)
  reml <- if (eng=="nlme") identical(m$method,"REML") else if (eng=="lme4") {
    lme4::isREML(m)
  } else {
    # logLik's REML attribute is not guaranteed on all versions.
    value <- m$modelInfo$REML
    if (!is.logical(value) || length(value)!=1L || is.na(value))
      stop("Cannot establish glmmTMB likelihood method.",call.=FALSE)
    value
  }
  if (reml && !identical(f$family,"gaussian")) stop("Non-Gaussian REML comparisons are not certified.",call.=FALSE)
  X <- if (eng=="nlme") stats::model.matrix(stats::delete.response(stats::terms(m)),
     data=s$frame, contrasts.arg=m$contrasts) else stats::model.matrix(m)
  if (nrow(X)!=s$n || any(!is.finite(X))) stop("Fixed design matrix unavailable.",call.=FALSE)
  df <- attr(ll,"df")
  if (length(df)!=1L || !is.finite(df)) stop("Likelihood parameter count unavailable.",call.=FALSE)
  conv <- NA; singular <- NA
  if (eng=="lme4") {
    oi <- m@optinfo
    conv <- if (is.null(oi$conv$opt)) NA else isTRUE(oi$conv$opt==0) &&
      !length(grep("boundary (singular)", as.character(oi$conv$lme4$messages), fixed=TRUE, invert=TRUE))
    singular <- lme4::isSingular(m)
  } else if (eng=="glmmTMB") {
    conv <- isTRUE(m$sdr$pdHess) && isTRUE(m$fit$convergence==0)
  }
  if (identical(conv,FALSE)) {
    detail <- if (eng=="glmmTMB") paste(as.character(m$fit$message),collapse="; ") else
      paste(as.character(m@optinfo$conv$lme4$messages),collapse="; ")
    stop("Model has convergence or Hessian warnings (",eng,
         if (nzchar(detail)) paste0(": ",detail),
         "); resolve before likelihood comparison. A non-finite log ",
         "likelihood from such a fit is not compared.",call.=FALSE)
  }
  if (!is.finite(as.numeric(ll)))
    stop("Non-finite log likelihood for ",eng," model; likelihood ",
         "comparison withheld.",call.=FALSE)
  if (eng=="lme4" && inherits(m,"glmerMod")) {
    nagq <- unname(lme4::getME(m,"devcomp")$dims["nAGQ"])
  } else nagq <- NULL
  list(model=m, engine=eng, sample=s, family=f$family, link=f$link,
       lhs=.mf_formula_text(stats::formula(m)[[2L]]), reml=reml, X=X,
       ll=as.numeric(ll), df=df, convergence=conv, singular=singular, nagq=nagq)
}

.mf_comparison_guard <- function(xs, allow_reml_fixed=FALSE) {
  rs <- lapply(xs,.mf_comparison_record)
  if (length(rs)<2L) return(rs)
  for (i in seq_len(length(rs)-1L)) for (j in seq.int(i+1L,length(rs))) {
    a <- rs[[i]]; b <- rs[[j]]
    if (!identical(a$engine,b$engine)) stop("Cross-engine likelihood comparison is not certified; likelihood constants may differ.",call.=FALSE)
    if (!identical(a$family,b$family) || !identical(a$link,b$link) || !identical(a$lhs,b$lhs))
      stop("Models must use the same response transformation, family and link.",call.=FALSE)
    if (!identical(a$sample$ids,b$sample$ids) || !.mf_equal(a$sample$response,b$sample$response))
      stop("Models must use identical analysis rows in the same order and identical response values.",call.=FALSE)
    if (!.mf_equal(a$sample$weights,b$sample$weights) || !.mf_equal(a$sample$offset,b$sample$offset))
      stop("Models have different prior weights or offsets.",call.=FALSE)
    shared <- intersect(names(a$sample$frame),names(b$sample$frame))
    if (!all(vapply(shared,function(n) .mf_equal(a$sample$frame[[n]],b$sample$frame[[n]]),logical(1))))
      stop("Shared model-frame variables differ between models.",call.=FALSE)
    if (!identical(a$reml,b$reml)) stop("Do not mix ML and REML likelihoods.",call.=FALSE)
    if (!identical(a$nagq,b$nagq)) stop("GLMM likelihood approximation (nAGQ) differs.",call.=FALSE)
    if (a$reml && !allow_reml_fixed && !.mf_equal(a$X,b$X)) stop("Different fixed effects require ML, not REML, for likelihood comparisons.",call.=FALSE)
    if (a$reml && a$engine=="glmmTMB") {
      for (component in c("zi","disp")) {
        if (!.mf_equal(stats::model.matrix(a$model,component=component),stats::model.matrix(b$model,component=component)))
          stop("REML comparison requires identical additional fixed-effect components.",call.=FALSE)
      }
    }
  }
  rs
}

.mf_fixed_nested <- function(small,large) {
  # Column-space containment, rather than number of coefficients or term names.
  x <- small$X; z <- large$X
  if (length(attr(x,"col.dropped")) || length(attr(z,"col.dropped"))) return(FALSE)
  q <- qr(z,tol=1e-8)
  if (qr(x,tol=1e-8)$rank != ncol(x) || q$rank != ncol(z) || ncol(x)>=ncol(z)) return(FALSE)
  if (ncol(x)==0L) return(TRUE)
  err <- qr.resid(q,x)
  max(abs(err)) <= 1e-8 * max(1,max(abs(x)))
}

.mf_fixed_test_guard <- function(rs) {
  if (length(rs)!=2L || !all(vapply(rs,function(r) inherits(r$model,"lmerMod"),logical(1))))
    stop("Certified fixed-effect test currently requires exactly two lmer models. Other engines and variance-component tests require a dedicated method.",call.=FALSE)
  ord <- order(vapply(rs,function(r) ncol(r$X),integer(1)))
  s <- rs[[ord[1L]]]; l <- rs[[ord[2L]]]
  if (!.mf_fixed_nested(s,l)) stop("Fixed-effect models must be strictly nested and full rank.",call.=FALSE)
  for (nm in c("Zt","Lind","lower","cnms","flist")) {
    if (!.mf_equal(lme4::getME(s$model,nm),lme4::getME(l$model,nm)))
      stop("Random-effect structures differ; use a dedicated variance-component or covariance comparison.",call.=FALSE)
  }
  if (any(vapply(rs,function(r) !isTRUE(r$convergence),logical(1))))
    stop("Convergence must be established before fixed-effect testing.",call.=FALSE)
  if (any(vapply(rs,function(r) isTRUE(r$singular),logical(1))))
    warning("At least one fit is singular; fixed-effect inference needs sensitivity review.",call.=FALSE)
  list(small=s,large=l,order=ord)
}
