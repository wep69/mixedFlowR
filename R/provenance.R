# Capture warnings without suppressing their native display or replacing errors.
.mf_capture_fit <- function(expr) {
  warnings <- character()
  model <- withCallingHandlers(force(expr),warning=function(w) warnings <<- c(warnings,conditionMessage(w)))
  attr(model,"mixedflow_fit_warnings") <- unique(warnings)
  model
}

# Internal audit contracts. Unavailable evidence is represented explicitly.
.mf_provenance <- function(model, engine) {
  pkgs <- unique(c(engine, "mixedFlowR", intersect(c("Matrix", "TMB", "RcppEigen",
    "lme4", "nlme", "glmmTMB", "clubSandwich", "rstan", "StanHeaders", "cmdstanr"), loadedNamespaces())))
  versions <- vapply(pkgs, function(p) tryCatch(as.character(if(p %in% loadedNamespaces()) getNamespaceVersion(p) else utils::packageVersion(p)),
    error=function(e) NA_character_), character(1))
  list(R=R.version.string, platform=R.version$platform, packages=versions,
       model_class=class(model), backend_call=tryCatch(stats::getCall(model),error=function(e) NULL),
       contrasts=getOption("contrasts"), captured_at=as.character(Sys.time()))
}

.mf_check_tmb <- function() {
  # glmmTMB does not export a binary-compatibility checker (the former
  # glmmTMB::checkDepPackageVersion call never existed). Compare the
  # installed TMB version with the version glmmTMB was built against,
  # when that build record is available; otherwise report unverified
  # instead of warning on every fit.
  built <- tryCatch(utils::getFromNamespace(".TMB.build.version","glmmTMB"),
                    error=function(e) NULL)
  if (is.null(built) || length(built)!=1L) {
    warning("glmmTMB/TMB binary compatibility is unverified; ",
            "no build-version record is available.",call.=FALSE)
    return(invisible(NA))
  }
  current <- tryCatch(utils::packageVersion("TMB"),error=function(e) NULL)
  if (is.null(current)) {
    warning("glmmTMB/TMB binary compatibility is unverified; ",
            "TMB is not installed.",call.=FALSE)
    return(invisible(NA))
  }
  ok <- identical(as.character(current),as.character(built))
  if (!ok) stop("glmmTMB was built with TMB ",built," but TMB ",current,
                " is installed. Reinstall compatible dependencies and ",
                "restart R; no alternative model was fitted.",call.=FALSE)
  invisible(TRUE)
}

# A named vector may contain padding from na.exclude. Only omitted entries
# with missing values may be discarded. Never infer IDs from group labels.
.mf_align_values <- function(x, ids, label) {
  if (!is.numeric(x) || !is.null(dim(x))) stop(label," is not a numeric vector.",call.=FALSE)
  nm <- names(x)
  if (is.null(nm) || anyNA(nm) || anyDuplicated(nm) || !all(ids %in% nm))
    stop("Cannot verify observation IDs for ",label,".",call.=FALSE)
  extra <- !nm %in% ids
  if (any(extra) && any(!is.na(x[extra]))) stop("Unexpected nonmissing observations in ",label,".",call.=FALSE)
  out <- unname(x[match(ids,nm)])
  if (any(!is.finite(out))) stop("Nonfinite analysis values in ",label,".",call.=FALSE)
  out
}

.mf_residual_data <- function(object) {
  s <- .mf_fit_sample(object); m <- .mf_model(object); eng <- .mf_engine(object)
  if (!isTRUE(s$verified)) stop("Analysis observation IDs unavailable: ",s$reason,call.=FALSE)
  if (!eng %in% c("lme4","nlme","glmmTMB","robustlmm"))
    stop("Aligned residual adapter unavailable for this engine.",call.=FALSE)
  r <- stats::residuals(m,type="response"); f <- stats::fitted(m)
  # Native lme matrices carry observation row names, while some nlme
  # vector methods label observations by grouping factor instead.
  if (eng=="nlme" && inherits(m,"lme") && !inherits(m,"nlme")) {
    if (is.matrix(m$residuals) && is.matrix(m$fitted)) {
      r <- stats::setNames(m$residuals[,ncol(m$residuals)],rownames(m$residuals))
      f <- stats::setNames(m$fitted[,ncol(m$fitted)],rownames(m$fitted))
    }
  }
  # Some native fitted methods return an unnamed vector in model-frame order.
  # Restrict this fallback to supported merMod/glmmTMB classes and a full
  # verified model frame, with exact length and no missing-value padding.
  if (inherits(m,"nlme")) {
    # Nonlinear nlme residuals/fitted values are labelled by group, not
    # by observation, but are stored in native group-row (analysis)
    # order. Accept the positional alignment only when fitted plus
    # residual reproduces the verified response exactly.
    if (length(r)==s$n && length(f)==s$n && is.null(dim(r)) && is.null(dim(f)) &&
        isTRUE(all.equal(unname(f)+unname(r),unname(as.numeric(s$response)),
                         tolerance=1e-8,check.attributes=FALSE))) {
      names(r) <- s$ids; names(f) <- s$ids
    }
  }
  if (inherits(m,c("lmerMod","glmerMod","glmmTMB","rlmerMod"))) {
    mf <- stats::model.frame(m)
    if (identical(rownames(mf),s$ids) && nrow(mf)==s$n) {
      if (is.null(names(r)) && length(r)==s$n && is.null(dim(r))) names(r) <- s$ids
      if (is.null(names(f)) && length(f)==s$n && is.null(dim(f))) names(f) <- s$ids
    }
  }
  data.frame(index=seq_along(s$ids), observation_id=s$ids,
    fitted=.mf_align_values(f,s$ids,"fitted values"),
    residual=.mf_align_values(r,s$ids,"response residuals"),stringsAsFactors=FALSE)
}

.mf_cluster_ids <- function(object, cluster, ids) {
  s <- .mf_fit_sample(object)
  if (!isTRUE(s$verified) || !all(ids %in% s$ids)) stop("Cluster alignment requires verified analysis IDs.",call.=FALSE)
  dat <- if (inherits(object,"mixedflow_fit")) object$data else s$frame
  if (is.character(cluster) && length(cluster)==1L) {
    if (is.null(dat) || !cluster %in% names(dat)) stop("Unknown cluster column.",call.=FALSE)
    values <- dat[[cluster]]; keys <- rownames(dat)
  } else if (!is.null(names(cluster))) {
    values <- cluster; keys <- names(cluster)
  } else if (!is.null(dat) && length(cluster)==nrow(dat)) {
    values <- cluster; keys <- rownames(dat)
  } else if (length(cluster)==s$n) {
    values <- cluster; keys <- s$ids
  } else stop("Cluster vector must align to input or analysis rows.",call.=FALSE)
  if (is.null(keys) || anyNA(keys) || anyDuplicated(keys) || !all(ids %in% keys))
    stop("Cannot align cluster IDs.",call.=FALSE)
  out <- values[match(ids,keys)]
  if (anyNA(out)) stop("Missing cluster labels in analysis rows.",call.=FALSE)
  unname(out)
}
