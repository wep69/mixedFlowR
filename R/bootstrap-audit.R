# An audited parametric bootstrap preserving the fitted design and covariance.
.mf_boot_integer <- function(x, label, lower=1) {
  if(!is.numeric(x)||length(x)!=1L||!is.finite(x)||x!=floor(x)||x<lower||x>.Machine$integer.max)
    stop(label," must be an integer >= ",lower,".",call.=FALSE)
  as.integer(x)
}

.mf_boot_keys <- function(d, cols) {
  if(!length(cols)) return(rep("overall",nrow(d)))
  parts <- lapply(d[,cols,drop=FALSE],function(x) {
    x <- as.character(x); ifelse(is.na(x),"NA",paste0(nchar(x,type="bytes"),":",x))
  })
  do.call(paste,c(unname(Map(function(n,v) paste0(n,"=",v),names(parts),parts)),list(sep="|")))
}

.mf_boot_vector <- function(x, keys) {
  if(!is.numeric(x)||!length(x)||length(x)!=length(keys)||anyNA(keys)||anyDuplicated(keys))
    stop("Bootstrap estimand keys are invalid or ambiguous.",call.=FALSE)
  stats::setNames(as.numeric(x),keys)
}

.mf_boot_status <- function(m) {
  if(inherits(m,c("lmerMod","glmerMod"))) {
    oi <- m@optinfo; msg <- as.character(oi$conv$lme4$messages)
    conv <- isTRUE(oi$conv$opt==0) && !any(!grepl("boundary (singular)",msg,fixed=TRUE))
    return(list(converged=conv,singular=lme4::isSingular(m),message=paste(msg,collapse="; ")))
  }
  if(inherits(m,"glmmTMB")) return(list(converged=isTRUE(m$sdr$pdHess)&&isTRUE(m$fit$convergence==0),
    singular=NA, message=paste(m$fit$message,collapse="; ")))
  stop("Bootstrap convergence adapter unavailable.",call.=FALSE)
}

.mf_boot_context <- function(object, design_check) {
  status <- .mf_inference_design(object,design_check)
  if(status=="not_declared") warning("No declared randomization; bootstrap preserves the fitted model, not necessarily the scientific design.",call.=FALSE)
  if(status %in% c("replication_risk","analysis_units_unverified","stratum_unverified"))
    stop("Bootstrap withheld for unresolved experimental-unit or stratum risk.",call.=FALSE)
  m <- .mf_model(object); eng <- .mf_engine(object)
  if(!eng %in% c("lme4","glmmTMB") || !inherits(m,c("lmerMod","glmerMod","glmmTMB")))
    stop("Audited parametric bootstrap supports lme4 and restricted glmmTMB models only; no covariance fallback.",call.=FALSE)
  .mf_need("lme4","native refit generic"); .mf_need_version("withr","2.5.0","local reproducible RNG")
  s <- .mf_fit_sample(object); now <- .mf_sample(m)
  if(!isTRUE(s$verified)||!isTRUE(now$verified)||!identical(s$ids,now$ids)||!.mf_equal(s$frame,now$frame))
    stop("Bootstrap requires unchanged, verified analysis rows.",call.=FALSE)
  X <- .mf_fixed_design_guard(m); st <- .mf_boot_status(m)
  glmm_data <- NULL; response_name <- NULL
  if(!isTRUE(st$converged)) stop("Original model convergence not verified.",call.=FALSE)
  if(eng=="glmmTMB") {
    .mf_need("glmmTMB","native glmmTMB simulation and refit"); .mf_check_tmb()
    f <- stats::formula(m); cl <- stats::getCall(m)
    dat <- tryCatch(eval(cl$data,environment(f)),error=function(e) NULL)
    # Native refit is experimental and requires the original data and a simple response.
    if(!is.symbol(f[[2L]])||!is.numeric(s$response)||!is.null(dim(s$response))||
       !is.data.frame(dat)||!identical(rownames(dat),s$ids)||
       !.mf_equal(unname(dat[[as.character(f[[2L]])]]),unname(s$response))||
       !all(s$weights==1)||!all(s$offset==0)||!stats::family(m)$family %in% c("gaussian","poisson","nbinom1","nbinom2")||
       !is.null(cl$map)||!is.null(cl$start)||!is.null(cl$subset)||!is.null(cl$weights)||!is.null(cl$offset))
      stop("Experimental glmmTMB refit requires complete original data in analysis order, a numeric single-column response, supported family, and no explicit weights, offsets, subset, map or start.",call.=FALSE)
    # Check original raw columns against the native model frame, including grouping factors.
    common <- intersect(names(s$frame),names(dat))
    if(!all(vapply(common,function(n) .mf_equal(s$frame[[n]],dat[[n]]),logical(1))))
      stop("Original glmmTMB data differ from fitted frame.",call.=FALSE)
    # Keep the verified original data for refitting: re-evaluating the
    # recorded call would look up the caller's data symbol in whatever
    # environment happens to be active (it fails inside testthat and
    # other non-global scopes).
    glmm_data <- dat; response_name <- as.character(f[[2L]])
  }
  group_levels <- integer()
  if(eng=="lme4") {
    group_levels <- vapply(lme4::getME(m,"flist"),nlevels,integer(1))
    if(any(group_levels<5)) warning("Fewer than five fitted levels in at least one random grouping factor; assess bootstrap sensitivity and true replication.",call.=FALSE)
  } else {
    re <- tryCatch(glmmTMB::ranef(m)$cond,error=function(e) NULL)
    if(length(re)) group_levels <- vapply(re,nrow,integer(1))
  }
  min_levels <- if(length(group_levels)) min(group_levels) else NA_integer_
  list(model=m,engine=eng,sample=s,X=X,design_status=status,original_status=st,
       glmm_data=glmm_data,response_name=response_name,
       group_levels=group_levels,min_levels=min_levels,
       few_blocks=isTRUE(min_levels<8L))
}

.mf_boot_refit_check <- function(fit, ctx, y) {
  s <- .mf_sample(fit); old <- ctx$sample
  if(!isTRUE(s$verified)||!identical(s$ids,old$ids)||!identical(names(s$frame),names(old$frame))||
     !.mf_equal(s$frame[-1L],old$frame[-1L])||!.mf_equal(s$weights,old$weights)||!.mf_equal(s$offset,old$offset)||
     !.mf_equal(.mf_fixed_matrix(fit),ctx$X)||
     !identical(.mf_formula_text(stats::formula(fit)),.mf_formula_text(stats::formula(ctx$model))))
    stop("Refit changed analysis rows, covariates, weights, offset or fixed model matrix.",call.=FALSE)
  if(ctx$engine=="lme4" && (!.mf_equal(lme4::getME(fit,"flist"),lme4::getME(ctx$model,"flist"))||!.mf_equal(lme4::getME(fit,"Zt"),lme4::getME(ctx$model,"Zt"))))
    stop("Refit changed random grouping structure.",call.=FALSE)
  if(ctx$engine=="glmmTMB") {
    if(!is.numeric(y)||!is.null(dim(y))||!isTRUE(all.equal(as.numeric(s$response),as.numeric(y),tolerance=0)))
      stop("Native refit did not preserve the simulated response in analysis order.",call.=FALSE)
    if(!identical(stats::family(fit)$family,stats::family(ctx$model)$family)||!identical(stats::family(fit)$link,stats::family(ctx$model)$link)||
      !identical(fit$modelInfo$REML,ctx$model$modelInfo$REML)) stop("Refit changed family, link or likelihood method.",call.=FALSE)
    for(k in c("zi","disp")) if(!.mf_equal(stats::model.matrix(fit,component=k),stats::model.matrix(ctx$model,component=k)))
      stop("Refit changed zero-inflation or dispersion model matrix.",call.=FALSE)
    for(k in c("cond","zi","disp")) {
      a <- glmmTMB::VarCorr(fit)[[k]]; b <- glmmTMB::VarCorr(ctx$model)[[k]]
      if(!identical(names(a),names(b))||!identical(lapply(a,dimnames),lapply(b,dimnames)))
        stop("Refit changed covariance block keys.",call.=FALSE)
    }
  }
  invisible(TRUE)
}

.mf_boot_emm <- function(m,specs,by,contrast_method,emm_args,scale,statistic) {
  .mf_need("emmeans","bootstrap EMMs and contrasts")
  if(is.null(specs)) stop("Declare specs for EMMs, contrasts and probabilities.",call.=FALSE)
  if(!is.list(emm_args)|| (length(emm_args) && (is.null(names(emm_args))||anyDuplicated(names(emm_args))||
      !all(names(emm_args) %in% c("at","weights","cov.reduce","nesting","component","lmer.df")))))
    stop("emm_args permits only named at, weights, cov.reduce, nesting, component and lmer.df.",call.=FALSE)
  if(statistic=="probability") {
    if(!stats::family(m)$family %in% c("binomial","bernoulli")||
       (!is.null(emm_args$component)&&!identical(emm_args$component,"cond"))) stop("Probability requires a binomial conditional-mean model.",call.=FALSE)
    scale <- "response"
  }
  grid <- do.call(emmeans::emmeans,c(list(object=m,specs=specs,by=by),emm_args))
  if(!inherits(grid,"emmGrid")) stop("Use one explicit EMM grid; combined EMM lists are not supported.",call.=FALSE)
  if(statistic=="contrast") {
    if(is.null(contrast_method)) stop("Declare contrast_method explicitly.",call.=FALSE)
    if(scale=="response") grid <- emmeans::regrid(grid,transform="response")
    grid <- emmeans::contrast(grid,method=contrast_method,adjust="none")
  }
  z <- summary(grid,type=if(statistic=="contrast") "link" else scale,infer=c(FALSE,FALSE),adjust="none")
  nm <- attr(z,"estName",exact=TRUE)
  if(length(nm)!=1L||!nm %in% names(z)) stop("Cannot identify the native EMM estimate column.",call.=FALSE)
  keycols <- names(z)[seq_len(match(nm,names(z))-1L)]
  .mf_boot_vector(z[[nm]],.mf_boot_keys(z,keycols))
}

.mf_boot_extract <- function(statistic, scale, specs, by, contrast_method, emm_args, shared_groups) {
  force(statistic); force(scale); force(specs); force(by); force(contrast_method); force(emm_args); force(shared_groups)
  function(m) {
    if(statistic=="fixed") {
      v <- if(inherits(m,"glmmTMB")) glmmTMB::fixef(m)$cond else lme4::fixef(m)
      return(.mf_boot_vector(v,names(v)))
    }
    if(statistic=="variance" && !inherits(m,"glmmTMB")) return(.mf_boot_fun("variance")(m)) # legacy SD estimand
    if(statistic %in% c("variance","covariance","vpc","icc")) {
      z <- if(statistic %in% c("vpc","icc")) .mf_vpc(m,if(statistic=="icc") shared_groups else NULL) else .mf_random_points(m)
      if(statistic=="variance") {z<-z[z$parameter=="sd",,drop=FALSE]; return(.mf_boot_vector(z$estimate,.mf_boot_keys(z,c("component","group","block","term","parameter"))))}
      if(statistic=="icc") z <- z[z$parameter=="ICC",,drop=FALSE]
      .mf_boot_vector(z$estimate,.mf_boot_keys(z,c("component","group","block","term","term2","parameter")))
    } else .mf_boot_emm(m,specs,by,contrast_method,emm_args,scale,statistic)
  }
}


# --- Fase E: interval construction on a transformed scale -------------
# Bounded estimands are intervalled on a scale that respects their
# parameter space (log for SD/variance, logit for ICC/VPC, atanh for
# correlations); everything else keeps the identity scale, declared.
.mf_boot_kind <- function(nm, statistic="") {
  if(grepl("parameter=(ICC|VPC)",nm)) return("logit")
  if(grepl("parameter=correlation",nm)) return("atanh")
  if(grepl("parameter=(variance|sd)",nm)) return("log")
  if(identical(statistic,"variance") && (grepl(":sd$",nm)||identical(nm,"residual_sd"))) return("log")
  if(statistic %in% c("icc","vpc")) return("logit")
  "identity"
}
.mf_boot_g <- function(x,kind) switch(kind,log=log(x),logit=stats::qlogis(x),
  atanh=atanh(pmax(-1,pmin(1,x))),x)
.mf_boot_ginv <- function(x,kind) switch(kind,log=exp(x),logit=stats::plogis(x),
  atanh=tanh(x),x)
.mf_boot_boundary <- function(x,kind) switch(kind,
  log=mean(x<=0),logit=mean(x<=0|x>=1),atanh=mean(abs(x)>=1-1e-12),0)
.mf_boot_at_boundary <- function(t0,kind) switch(kind,
  log=!is.finite(t0)||t0<=0,logit=!is.finite(t0)||t0<=0||t0>=1,
  atanh=!is.finite(t0)||abs(t0)>=1,!is.finite(t0))
# Approximate Monte Carlo SE of a quantile endpoint (order-statistic
# density on the transformed scale, delta method back). NA when the
# spacing is not finite (e.g. mass on the boundary), declared as such.
.mf_boot_mcse <- function(gdraws,prob,kind,endpoint_g) {
  g <- sort(gdraws[is.finite(gdraws)]); n <- length(g)
  if(n<20L) return(NA_real_)
  h <- min(0.05,prob/2,(1-prob)/2); if(h<=0) return(NA_real_)
  qs <- stats::quantile(g,c(prob-h,prob+h),names=FALSE)
  if(!all(is.finite(qs))||qs[2L]<=qs[1L]) return(NA_real_)
  dens <- (2*h)/(qs[2L]-qs[1L])
  se_g <- sqrt(prob*(1-prob)/n)/dens
  deriv <- switch(kind,log=exp(endpoint_g),
    logit={p<-stats::plogis(endpoint_g); p*(1-p)},
    atanh=1-tanh(endpoint_g)^2,1)
  if(!is.finite(deriv)) return(NA_real_)
  se_g*abs(deriv)
}
# One estimand: returns c(lower,upper) plus audit fields.
.mf_boot_ci_one <- function(draws,t0,level,interval,kind,df) {
  alpha <- (1-level)/2; d <- draws[is.finite(draws)]
  fallback <- FALSE; method_used <- interval
  if(interval=="percentile" || .mf_boot_at_boundary(t0,kind)) {
    if(interval!="percentile") {fallback <- TRUE; method_used <- "percentile (boundary fallback)"}
    q <- stats::quantile(d,c(alpha,1-alpha),names=FALSE)
    g <- .mf_boot_g(d,kind)
    return(list(ci=q,method_used=method_used,fallback=fallback,
      mcse=c(.mf_boot_mcse(g,alpha,kind,.mf_boot_g(q[1L],kind)),
             .mf_boot_mcse(g,1-alpha,kind,.mf_boot_g(q[2L],kind)))))
  }
  g <- .mf_boot_g(d,kind); g0 <- .mf_boot_g(t0,kind)
  # Boundary draws map to +-Inf on the transformed scale and are kept:
  # a quantile at -Inf yields an infinite pivotal endpoint, declared,
  # instead of silently discarding boundary replicates.
  q <- stats::quantile(g,c(alpha,1-alpha),names=FALSE)
  if(interval=="transformed") {
    ci_g <- c(2*g0-q[2L],2*g0-q[1L])
  } else { # "t": transformed percentile widened by qt/qnorm, df = blocks-1
    k <- if(is.finite(df)&&df>=1) stats::qt(1-alpha,df)/stats::qnorm(1-alpha) else 1
    ci_g <- g0+(q-g0)*k
  }
  list(ci=.mf_boot_ginv(ci_g,kind),method_used=method_used,fallback=FALSE,
    mcse=c(.mf_boot_mcse(g,alpha,kind,ci_g[1L]),
           .mf_boot_mcse(g,1-alpha,kind,ci_g[2L])))
}

# Each replicate receives its own stream, independent of worker scheduling.
.mf_boot_streams <- function(B,seed) {
  withr::with_seed(seed, {
    streams <- vector("list",B); streams[[1L]] <- get(".Random.seed",envir=.GlobalEnv)
    if(B>1L) for(i in 2:B) streams[[i]] <- parallel::nextRNGStream(streams[[i-1L]])
    streams
  }, .rng_kind="L'Ecuyer-CMRG", .rng_normal_kind="Inversion", .rng_sample_kind="Rejection")
}

# Refit with a simulated response without re-evaluating caller symbols.
.mf_boot_refit <- function(ctx, y) {
  m <- ctx$model
  if (ctx$engine!="glmmTMB") return(lme4::refit(m,y))
  dat <- ctx$glmm_data
  if (is.null(dat) || is.null(ctx$response_name) || length(y)!=nrow(dat))
    stop("Restricted glmmTMB refit data unavailable.",call.=FALSE)
  dat[[ctx$response_name]] <- as.numeric(y)
  info <- m$modelInfo
  args <- list(formula=info$allForm$formula,data=dat,family=info$family,
               ziformula=info$allForm$ziformula,
               dispformula=info$allForm$dispformula,REML=info$REML,
               contrasts=info$contrasts)
  if (!is.null(info$priors)) args$priors <- info$priors
  cl <- stats::getCall(m)
  if (!is.null(cl$control)) {
    ctl <- tryCatch(eval(cl$control,environment(info$allForm$formula)),
                    error=function(e) NULL)
    if (is.null(ctl)) stop("Cannot recover glmmTMB control for refit.",call.=FALSE)
    args$control <- ctl
  }
  do.call(glmmTMB::glmmTMB,args)
}

.mf_boot_one <- function(stream,ctx,fn,t0,simulate_truth=NULL,simulate_y=NULL) {
  withr::with_seed(1L, {
    assign(".Random.seed",stream,envir=.GlobalEnv)
    warnings <- messages <- character(); stage <- "simulation"; err <- ""; st <- list(converged=NA,singular=NA)
    val <- tryCatch(withCallingHandlers({
      m <- ctx$model
      sim <- if(!is.null(simulate_truth)) simulate_truth(m) else if(!is.null(simulate_y)) list(y=simulate_y(m)) else list(y=if(ctx$engine=="lme4") stats::simulate(m,nsim=1,re.form=NA)[[1L]] else stats::simulate(m,nsim=1)[[1L]])
      stage <- "refit"; fit <- .mf_boot_refit(ctx,sim$y)
      stage <- "refit_check"; .mf_boot_refit_check(fit,ctx,sim$y)
      st <- .mf_boot_status(fit)
      if(!isTRUE(st$converged)) {stage <- "nonconvergence"; stop(st$message)}
      stage <- "extraction"; z <- fn(fit)
      if(!identical(names(z),names(t0))||length(z)!=length(t0)) stop("Bootstrap estimand keys changed.")
      if(!is.null(simulate_truth)) {
        if(!isTRUE(all.equal(as.numeric(.mf_sample(fit)$response),as.numeric(sim$y),tolerance=0))) stop("Refit response differs from simulated response.")
        if(!identical(names(sim$truth),names(t0))) stop("Latent truth keys changed.")
        z <- z-sim$truth
      }
      z[!is.finite(z)] <- NA_real_; z
    },warning=function(w){warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")},
      message=function(w){messages <<- c(messages,conditionMessage(w)); invokeRestart("muffleMessage")}),
      error=function(e){err <<- conditionMessage(e); NULL})
    list(value=if(is.null(val)) rep(NA_real_,length(t0)) else val,
      status=if(is.null(val)) paste0(stage,"_error") else if(!all(is.finite(val))) "partial_estimands" else if(isTRUE(st$singular)) "singular" else "ok",
      converged=st$converged,singular=st$singular,valid_parameters=sum(is.finite(val)),
      warnings=paste(unique(warnings),collapse="; "),messages=paste(unique(messages),collapse="; "),error=err)
  }, .rng_kind="L'Ecuyer-CMRG", .rng_normal_kind="Inversion", .rng_sample_kind="Rejection")
}

.mf_boot_parallel <- function(dots) {
  if(length(dots)&&(is.null(names(dots))||anyDuplicated(names(dots))||!all(names(dots)%in%c("parallel","ncpus")))) stop("Unsupported audited bootstrap arguments.",call.=FALSE)
  mode <- dots$parallel %||% "no"; n <- .mf_boot_integer(dots$ncpus %||% 1L,"ncpus")
  if(!is.character(mode)||length(mode)!=1L||is.na(mode)||!mode %in% c("no","snow") || (mode=="no"&&n!=1L) || (mode=="snow"&&n<2L)) stop("Use serial parallel='no', ncpus=1, or parallel='snow', ncpus>=2.",call.=FALSE)
  list(mode=mode,n=n)
}

.mf_boot_run <- function(ctx,fn,B,level,seed,min_valid,workers=list(mode="no",n=1L),simulate_truth=NULL,decision=FALSE,interval="percentile",statistic="",simulate_y=NULL) {
  B <- .mf_boot_integer(B,"B"); seed <- .mf_boot_integer(seed,"seed",0)
  .mf_probability_level(level); .mf_probability_level(min_valid)
  m <- ctx$model; t0 <- fn(m)
  if(!is.numeric(t0)||!length(t0)||is.null(names(t0))||anyNA(names(t0))||anyDuplicated(names(t0)))
    stop("Original estimands are not uniquely named.",call.=FALSE)
  streams <- .mf_boot_streams(B,seed)
  if(workers$mode=="snow") {
    if(ctx$engine!="lme4") stop("PSOCK is currently restricted to lme4; no serial fallback.",call.=FALSE)
    if(workers$n>B) stop("ncpus must not exceed B.",call.=FALSE)
    # The installed package must be available to fresh R worker processes.
    ns <- asNamespace("mixedFlowR"); path <- getNamespaceInfo(ns,"path")
    if(!file.exists(file.path(path,"Meta","package.rds"))) stop("Install mixedFlowR before PSOCK execution; source-load mode is not supported.",call.=FALSE)
    cl <- parallel::makePSOCKcluster(workers$n); on.exit(parallel::stopCluster(cl),add=TRUE)
    pkgs<-unique(c("mixedFlowR","lme4","withr",intersect(c("Matrix","Rcpp","reformulas","emmeans","lmerTest","pbkrtest","multcompView","mvtnorm","estimability"),loadedNamespaces())))
    versions <- parallel::clusterCall(cl,function(libs,pkgs){.libPaths(libs); vapply(pkgs,function(k) {loadNamespace(k); as.character(getNamespaceVersion(k))},character(1))},.libPaths(),pkgs)
    expected <- vapply(pkgs,function(k) as.character(getNamespaceVersion(k)),character(1))
    if(!all(vapply(versions,identical,logical(1),expected))) stop("PSOCK worker package versions differ.",call.=FALSE)
    results <- parallel::parLapply(cl,streams,.mf_boot_one,ctx=ctx,fn=fn,t0=t0,simulate_truth=simulate_truth,simulate_y=simulate_y)
  } else results <- lapply(streams,.mf_boot_one,ctx=ctx,fn=fn,t0=t0,simulate_truth=simulate_truth,simulate_y=simulate_y)
  draws <- do.call(rbind,lapply(results,`[[`,"value")); colnames(draws) <- names(t0)
  log <- do.call(rbind,lapply(seq_along(results),function(i) data.frame(rep=i,results[[i]][-1L],stringsAsFactors=FALSE)))
  valid <- colSums(is.finite(draws)); needed <- max(20L,ceiling(min_valid*B)); alpha <- (1-level)/2
  ci <- matrix(NA_real_,length(t0),2L,dimnames=list(names(t0),c("lower","upper")))
  df_blocks <- if(isTRUE(is.finite(ctx$min_levels))) max(1L,ctx$min_levels-1L) else NA_integer_
  ci_info <- data.frame(parameter=names(t0),kind=NA_character_,
    method_used=NA_character_,fallback=FALSE,boundary_prop=NA_real_,
    mcse_lower=NA_real_,mcse_upper=NA_real_,stringsAsFactors=FALSE)
  for(j in seq_along(t0)) {
    kind <- .mf_boot_kind(names(t0)[j],statistic); ci_info$kind[j] <- kind
    d <- draws[is.finite(draws[,j]),j]
    if(length(d)) ci_info$boundary_prop[j] <- .mf_boot_boundary(d,kind)
    if(!decision && is.finite(t0[j])&&valid[j]>=needed) {
      if(!is.null(simulate_truth)) {
        q <- stats::quantile(d,c(alpha,1-alpha),names=FALSE)
        ci[j,] <- t0[j]-rev(q); ci_info$method_used[j] <- "prediction-error"
      } else {
        one <- .mf_boot_ci_one(d,t0[j],level,interval,kind,df_blocks)
        ci[j,] <- one$ci; ci_info$method_used[j] <- one$method_used
        ci_info$fallback[j] <- one$fallback
        ci_info$mcse_lower[j] <- one$mcse[1L]; ci_info$mcse_upper[j] <- one$mcse[2L]
      }
    }
  }
  if(any(valid< B)||(!decision&&any(!is.finite(ci)))||(decision&&any(valid<needed))) warning("Some bootstrap results are withheld or use fewer than B replicates; inspect the ledger and valid counts.",call.=FALSE)
  if(any(log$singular %in% TRUE)) warning("Singular refits retained; review the ledger and boundary sensitivity.",call.=FALSE)
  list(t0=t0,t=draws,confint=ci,ci_info=ci_info,ledger=log,valid=valid,failed=B-valid,min_required=needed,
       group_levels=ctx$group_levels,min_levels=ctx$min_levels,
       few_blocks=isTRUE(ctx$few_blocks),df_blocks=df_blocks,
       execution=workers,rng="L'Ecuyer-CMRG per replicate",
       rates=c(failed=mean(!log$status %in% c("ok","singular","partial_estimands")),
         nonconvergence=mean(log$converged %in% FALSE),convergence_unknown=mean(is.na(log$converged)),singular=mean(log$singular %in% TRUE),
         singular_unknown=mean(is.na(log$singular)),warning=mean(nzchar(log$warnings))))
}
