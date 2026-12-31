# Native covariance diagnostics. Never reinterpret a residual covariance as a random term.
.mf_cov_matrix_screen <- function(x) {
  x <- as.matrix(x)
  if(!is.numeric(x)||nrow(x)!=ncol(x)||!nrow(x)||any(!is.finite(x))||!isSymmetric(unname(x),tol=1e-8)) stop("Native covariance matrix is not finite and symmetric.",call.=FALSE)
  ev <- eigen(x,symmetric=TRUE,only.values=TRUE)$values
  scale <- max(abs(ev)); tol <- 1e-8*scale
  data.frame(dimension=nrow(x),min_eigen=min(ev),max_eigen=max(ev),
             positive_definite=min(ev)>0,near_boundary=min(ev)<=tol,
             condition_number=if(min(ev)>0) max(ev)/min(ev) else Inf)
}

.mf_covariance_diagnostics <- function(object,max_dim=200L) {
  if(!is.numeric(max_dim)||length(max_dim)!=1L||!is.finite(max_dim)||max_dim<2||max_dim!=floor(max_dim)) stop("max_dim must be an integer of at least two.",call.=FALSE)
  m <- .mf_model(object); eng <- .mf_engine(object)
  if(eng=="sommer" && inherits(m,"mmes")) {
    .mf_need_version("sommer","4.5.32","native covariance matrix diagnostics")
    if(!length(m$covStruct)||!"covmatrix_mmes" %in% getNamespaceExports("sommer")) stop("Native residual covariance extractor unavailable.",call.=FALSE)
    i <- length(m$covStruct)
    a <- sommer::covmatrix_mmes(m,term=i,se=FALSE,max.dim=as.integer(max_dim))
    # Delta-method uncertainty may not be computed; retain the native error.
    uncertainty <- tryCatch(list(value=sommer::covmatrix_mmes(m,term=i,se=TRUE,max.dim=as.integer(max_dim)),error=NULL),error=function(e) list(value=NULL,error=conditionMessage(e)))
    return(list(status="native_coordinate_matrix",level="residual",matrix=a$covariance,correlation=a$correlation,
                screen=.mf_cov_matrix_screen(a$covariance),native_parameters=m$covParNative,
                uncertainty=uncertainty,convergence=if(is.logical(m$convergence)&&length(m$convergence)==1L) m$convergence else NA,
                native_boundary=m$toBoundary,native_omissions=m$remlOmissions,
                axis_support=if(inherits(object,"mixedflow_fit")) object$specification$axis_support else NULL,
                note="Coordinate covariance, not observation-order marginal V. Delta SEs are approximate, not confidence intervals. Independent units and native pairing are not certified."))
  }
  if(eng=="nlme" && inherits(m,"lme")&&!inherits(m,"nlme")) {
    sample <- .mf_fit_sample(object)
    if(!isTRUE(sample$verified)) stop("Cannot verify analysis rows for covariance diagnostics.",call.=FALSE)
    if(nrow(m$groups)!=sample$n||ncol(m$groups)!=1L) stop("Conditional covariance diagnostics currently require one native grouping level.",call.=FALSE)
    g <- m$groups[[1L]]; counts <- table(g)
    if(any(counts>max_dim)||sum(as.double(counts)^2)>1e6) stop("Native covariance matrices exceed diagnostic size limit.",call.=FALSE)
    groups <- names(counts)[counts>0L]
    mats <- lapply(groups,function(id) {
      v <- nlme::getVarCov(m,individuals=id,type="conditional")
      if(is.list(v)) {if(length(v)!=1L) stop("Ambiguous native conditional covariance block.",call.=FALSE); v <- v[[1L]]}
      v <- as.matrix(v)
      if(nrow(v)!=counts[[id]]) stop("Conditional covariance dimension does not match observed group size.",call.=FALSE)
      v
    }); names(mats)<-groups
    screens <- do.call(rbind,lapply(groups,function(id) cbind(group=id,.mf_cov_matrix_screen(mats[[id]]))))
    cs <- m$modelStruct$corStruct; vs <- m$modelStruct$varStruct
    # Native ACF uses within-group observation lags. Only use when time order and grid are established.
    acf <- NULL; variogram <- NULL; notes <- character()
    if(!is.null(cs)&&inherits(cs,"corSpatial")) {
      variogram <- tryCatch(nlme::Variogram(m,resType="normalized"),error=function(e) {notes <<- c(notes,conditionMessage(e)); NULL})
    } else if(!is.null(cs)&&inherits(cs,c("corAR1","corARMA","corCAR1"))) {
      cv <- nlme::getCovariate(cs)
      if(!is.list(cv)) cv <- list(cv)
      dif <- lapply(cv,diff); steps <- unlist(dif,use.names=FALSE)
      if(length(steps)&&all(is.finite(steps))&&all(steps>0)&&all(abs(steps-steps[1L])<=1e-8*max(1,abs(steps[1L])))) {
        acf <- tryCatch(nlme::ACF(m,resType="normalized"),error=function(e) {notes <<- c(notes,conditionMessage(e)); NULL})
      } else notes <- c(notes,"ACF by row lag suppressed: native times are irregular, gapped or not ordered.")
    }
    return(list(status="native_conditional_blocks",level="residual_conditional",matrices=mats,screen=screens,
                correlation_parameters=if(!is.null(cs)) stats::coef(cs,unconstrained=FALSE) else NULL,
                variance_parameters=if(!is.null(vs)) stats::coef(vs,unconstrained=FALSE) else NULL,
                residual_scale=stats::sigma(m),acf=acf,variogram=variogram,notes=notes,
                note="Conditional covariance excludes random-effect variation. Diagnostics are descriptive; row-lag ACF is not a distance-based ACF."))
  }
  stop("Native covariance diagnostics unavailable for this model; no alternate covariance was substituted.",call.=FALSE)
}

# Same fixed design and random grouping/model specification; vary only residual structure.
.mf_covariance_information <- function(xs,rs,design_check) {
  if(!all(vapply(rs,function(r) r$engine=="nlme" && inherits(r$model,"lme"),logical(1)))) stop("Covariance-only comparison currently supports native nlme residual candidates; sommer and other engines require separate validation.",call.=FALSE)
  for(x in xs) .mf_inference_design(x,design_check)
  a <- rs[[1L]]
  for(b in rs[-1L]) {
    if(!.mf_equal(a$X,b$X)) stop("Covariance comparison requires the identical fixed design matrix.",call.=FALSE)
    if(!.mf_equal(a$model$groups,b$model$groups)||!identical(class(a$model$modelStruct$reStruct),class(b$model$modelStruct$reStruct))||
       !.mf_equal(lapply(a$model$modelStruct$reStruct,class),lapply(b$model$modelStruct$reStruct,class))||
       !.mf_equal(lapply(a$model$modelStruct$reStruct,function(z) .mf_formula_text(stats::formula(z))),lapply(b$model$modelStruct$reStruct,function(z) .mf_formula_text(stats::formula(z)))))
      stop("Covariance comparison requires the same random-effects specification and grouping.",call.=FALSE)
  }
  nm <- names(xs); if(is.null(nm)) nm <- rep("",length(xs)); nm[nm==""] <- paste0("model",which(nm==""))
  out <- do.call(rbind,lapply(seq_along(rs),function(i) {
    r <- rs[[i]]; z <- r$model$modelStruct
    data.frame(model=nm[i],correlation=if(is.null(z$corStruct)) "independent" else class(z$corStruct)[1L],
               variance=if(is.null(z$varStruct)) "homogeneous" else class(z$varStruct)[1L],
               n_used=r$sample$n,likelihood=if(r$reml) "REML" else "ML",npar=r$df,
               logLik=r$ll,AIC=stats::AIC(r$model),BIC=stats::BIC(r$model),convergence=r$convergence)
  }))
  out$delta_AIC <- out$AIC-min(out$AIC); out$delta_BIC <- out$BIC-min(out$BIC)
  attr(out,"interpretation") <- "Descriptive criteria only. No likelihood-ratio P values, automatic selection, or certification of independent replication. Unknown convergence remains unknown."
  out
}
