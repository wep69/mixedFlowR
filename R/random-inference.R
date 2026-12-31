# Random-effect inference contracts. No substitution of covariance layers.
.mf_probability_level <- function(level) {
  if (!is.numeric(level) || length(level)!=1L || !is.finite(level) || level<=0 || level>=1)
    stop("level must be strictly between zero and one.",call.=FALSE)
}

.mf_random_status <- function(m) {
  if (inherits(m,c("lmerMod","glmerMod"))) {
    oi <- m@optinfo; msgs <- as.character(oi$conv$lme4$messages)
    if (!isTRUE(oi$conv$opt==0) || any(!grepl("boundary (singular)",msgs,fixed=TRUE)))
      stop("lme4 convergence not verified; random inference withheld.",call.=FALSE)
    return(lme4::isSingular(m))
  }
  if (inherits(m,"glmmTMB") && (!isTRUE(m$sdr$pdHess) || !isTRUE(m$fit$convergence==0)))
    stop("glmmTMB convergence or Hessian not verified; random inference withheld.",call.=FALSE)
  NA
}

.mf_cov_rows <- function(mat, component, group, block) {
  mat <- as.matrix(mat); p <- nrow(mat); terms <- rownames(mat)
  if (!p || p!=ncol(mat) || is.null(terms) || anyDuplicated(terms) || !identical(terms,colnames(mat)) ||
      any(!is.finite(mat)) || any(diag(mat)<0) || !isSymmetric(unname(mat),tol=1e-8))
    stop("Native covariance matrix cannot be identified safely.",call.=FALSE)
  row <- function(kind,i,j,value) data.frame(component=component,group=group,block=block,
    term=terms[i],term2=if(is.na(j)) NA_character_ else terms[j],parameter=kind,estimate=value,
    stringsAsFactors=FALSE)
  out <- list()
  for(i in seq_len(p)) {
    out[[length(out)+1L]] <- row("variance",i,NA_integer_,mat[i,i])
    out[[length(out)+1L]] <- row("sd",i,NA_integer_,sqrt(mat[i,i]))
  }
  if(p>1L) for(i in seq_len(p-1L)) for(j in seq.int(i+1L,p)) {
    out[[length(out)+1L]] <- row("covariance",i,j,mat[i,j])
    den <- sqrt(mat[i,i])*sqrt(mat[j,j]); r <- if(den>0) mat[i,j]/den else NA_real_
    if(is.finite(r) && abs(r)>1+1e-8) stop("Invalid native correlation.",call.=FALSE)
    out[[length(out)+1L]] <- row("correlation",i,j,if(is.finite(r)) max(-1,min(1,r)) else NA_real_)
  }
  do.call(rbind,out)
}

.mf_random_points <- function(m) {
  eng <- .mf_engine(m); out <- list()
  add <- function(v,component) {
    if(!length(v)) return(invisible(NULL))
    if(is.null(names(v)) || anyNA(names(v))) stop("Native covariance groups unavailable.",call.=FALSE)
    for(i in seq_along(v)) out[[length(out)+1L]] <<- .mf_cov_rows(v[[i]],component,names(v)[i],i)
  }
  residual <- FALSE; layer <- "residual"
  if(eng=="lme4" && inherits(m,c("lmerMod","glmerMod"))) {
    add(lme4::VarCorr(m),"cond"); residual <- inherits(m,"lmerMod")
    if(residual && any(stats::weights(m)!=1)) layer <- "residual_base_weighted"
  } else if(eng=="glmmTMB") {
    v <- glmmTMB::VarCorr(m)
    for(n in intersect(c("cond","zi","disp"),names(v))) add(v[[n]],n)
    # Only a homogeneous identity-Gaussian dispersion is an ordinary residual SD.
    f <- stats::family(m); d <- glmmTMB::fixef(m)$disp
    residual <- identical(f$family,"gaussian") && identical(f$link,"identity") &&
      identical(names(d),"(Intercept)") && is.finite(stats::sigma(m)) && stats::sigma(m)>0
    if(residual && !isTRUE(all(stats::weights(m)==1))) layer <- "residual_base_weighted"
  } else if(eng=="nlme" && inherits(m,"lme") && !inherits(m,"nlme")) {
    v <- nlme::pdMatrix(m$modelStruct$reStruct)
    if(!is.list(v)) stop("nlme covariance blocks unavailable.",call.=FALSE)
    add(lapply(v,function(x) x*stats::sigma(m)^2),"cond")
    residual <- TRUE
    if(!is.null(m$modelStruct$varStruct) || !is.null(m$modelStruct$corStruct)) layer <- "residual_base_structured"
  } else stop("Standardized variance report unavailable for this engine/class.",call.=FALSE)
  if(residual) out[[length(out)+1L]] <- .mf_cov_rows(matrix(stats::sigma(m)^2,1,1,
    dimnames=list("Residual","Residual")),layer,"Residual",0L)
  if(!length(out)) stop("No supported covariance components found.",call.=FALSE)
  z <- do.call(rbind,out); rownames(z)<-NULL; z
}

# Name the boundary pattern behind a singular fit; magnitude, not a test of zero.
.mf_singularity_pattern <- function(m) {
  z <- tryCatch(.mf_random_points(m), error=function(e) NULL)
  if (is.null(z)) return(NA_character_)
  bits <- character()
  v <- z[z$parameter=="variance" & is.finite(z$estimate) & z$estimate<=1e-12,,drop=FALSE]
  if (nrow(v)) bits <- c(bits,paste0("variance at zero: ",
    paste(paste(v$component,v$group,v$term,sep="/"),collapse=", ")))
  r <- z[z$parameter=="correlation" & is.finite(z$estimate) & abs(z$estimate)>=1-1e-8,,drop=FALSE]
  if (nrow(r)) bits <- c(bits,paste0("correlation at boundary: ",
    paste(paste0(r$component,"/",r$group,"/",r$term,"~",r$term2),collapse=", ")))
  if (!length(bits)) "no zero variance or boundary correlation in covariance blocks"
  else paste(bits,collapse="; ")
}
.mf_latent_scale <- function(m) {
  f <- tryCatch(stats::family(m),error=function(e) NULL)
  if (is.null(f) || (identical(f$family,"gaussian") && identical(f$link,"identity")))
    "response scale (Gaussian identity)"
  else "linear-predictor (latent) scale"
}

# Constant VPCs only for additive independent random intercepts and iid residuals.
.mf_iid_intercepts <- function(m) {
  if (!inherits(m,"lmerMod")) return(FALSE)
  v <- lme4::VarCorr(m); cn <- lme4::getME(m,"cnms")
  length(v)>0L && length(v)==length(cn) && !anyDuplicated(names(v)) &&
    all(vapply(cn,function(x) identical(unname(x),"(Intercept)"),logical(1))) &&
    all(vapply(v,function(x) identical(dim(x),c(1L,1L)),logical(1))) &&
    length(lme4::getME(m,"theta"))==length(v) && isTRUE(all(stats::weights(m)==1))
}

.mf_vpc <- function(m, shared_groups=NULL) {
  if(!.mf_iid_intercepts(m)) stop("Constant VPC/ICC requires an unweighted Gaussian lmer with independent random intercepts and iid residuals; slopes, structured covariance and GLMM require an explicit estimand.",call.=FALSE)
  z <- .mf_random_points(m); z <- z[z$parameter=="variance",,drop=FALSE]
  total <- sum(z$estimate); if(!is.finite(total) || total<=0) stop("Total variance unavailable.",call.=FALSE)
  z$parameter <- "VPC"; z$estimate <- z$estimate/total
  if(!is.null(shared_groups)) {
    g <- z$group[z$component=="cond"]
    if(!is.character(shared_groups) || anyNA(shared_groups) || anyDuplicated(shared_groups) || !all(shared_groups %in% g))
      stop("shared_groups must identify distinct fitted random-intercept groups.",call.=FALSE)
    q <- z[1L,,drop=FALSE]; q$component <- "pair"; q$group <- if(length(shared_groups)) paste(shared_groups,collapse=" + ") else "none"
    q$block <- 0L; q$term <- "shared groups"; q$parameter <- "ICC"; q$estimate <- sum(z$estimate[z$component=="cond" & z$group %in% shared_groups])
    z <- rbind(z,q)
  }
  rownames(z)<-NULL; z
}

.mf_random_report <- function(object,ci=c("none","bootstrap"),level=.95,B=999,seed=123,
                              proportions=FALSE,shared_groups=NULL,design_check=c("warn","error"),min_valid=.95) {
  ci <- match.arg(ci); .mf_probability_level(level); design_check <- match.arg(design_check)
  status <- .mf_inference_design(object,design_check); m <- .mf_model(object)
  singular <- .mf_random_status(m); pattern <- .mf_singularity_pattern(m)
  if(isTRUE(singular)) warning("Singular fit (",pattern,"): covariance estimates and intervals require sensitivity review; report the magnitude, do not test zero or delete a design stratum.",call.=FALSE)
  if(!is.logical(proportions) || length(proportions)!=1L || is.na(proportions)) stop("proportions must be TRUE or FALSE.",call.=FALSE)
  extract <- function(x) {
    d <- .mf_random_points(x)
    if(proportions || !is.null(shared_groups)) d <- rbind(d,.mf_vpc(x,shared_groups))
    d
  }
  z <- extract(m); z$conf.low <- z$conf.high <- NA_real_; z$ci.method <- "not requested"
  z$valid.replicates <- NA_integer_; z$failed.replicates <- NA_integer_
  z$boundary <- ifelse(z$parameter %in% c("variance","sd"),z$estimate==0,
    ifelse(z$parameter=="correlation",abs(z$estimate)>=1-1e-8,NA))
  z$singular.fit <- singular; z$singular.pattern <- pattern; z$design.status <- status
  z$scale <- .mf_latent_scale(m)
  z$estimand <- ifelse(z$parameter=="ICC",
      "adjusted pair ICC (conditional on fixed effects and explicitly shared groups; not the null-model ICC)",
    ifelse(z$parameter=="VPC",
      "adjusted variance partition (conditional on fixed effects; not the null-model share)",
      "covariance parameter of the fitted block"))
  if(ci=="bootstrap") {
    if(!inherits(m,c("lmerMod","glmerMod","glmmTMB"))) stop("Audited covariance bootstrap requires lme4 or eligible glmmTMB; no covariance fallback.",call.=FALSE)
    B <- .mf_boot_integer(B,"B",20L)
    ctx <- .mf_boot_context(object,design_check)
    keycols <- c("component","group","block","term","term2","parameter")
    keys <- .mf_boot_keys(z,keycols)
    fun <- function(fit) {
      d <- extract(fit)
      .mf_boot_vector(d$estimate,.mf_boot_keys(d,keycols))
    }
    b <- .mf_boot_run(ctx,fun,B,level,seed,min_valid)
    if(!identical(keys,names(b$t0))||!isTRUE(all.equal(z$estimate,unname(b$t0),tolerance=1e-8))) stop("Covariance bootstrap estimand mismatch.",call.=FALSE)
    z$valid.replicates <- unname(b$valid); z$failed.replicates <- unname(b$failed)
    z$conf.low<-b$confint[,1L]; z$conf.high<-b$confint[,2L]
    z$ci.method<-ifelse(is.finite(z$conf.low),"parametric bootstrap percentile","withheld: insufficient valid replicates or undefined original estimand")
    attr(z,"bootstrap") <- c(list(B=B,seed=seed,level=level,simulates_new_random_effects=TRUE,scope="pointwise percentile"),b)
  }
  z$conf.level <- if(ci=="none") NA_real_ else level
  attr(z,"interpretation") <- paste("Variances refer to fitted covariance blocks on the stated scale;",
    "VPC and pair ICC are adjusted (conditional on fixed effects), not null-model shares, and the ICC is",
    "defined only for the explicitly shared groups. Heritability-like ratios are not interchangeable:",
    "name the definition (Cullis generalized h2 from mean PEV, Piepho-Moehring h2, or a variance ratio)",
    "and the network it refers to. A singular fit names its boundary pattern; report magnitude, do not",
    "test zero, and keep randomization strata. Residual base is not necessarily marginal residual variance.")
  z
}

.mf_blup_report <- function(object,group=NULL,level=.95,design_check=c("warn","error")) {
  .mf_probability_level(level); status <- .mf_inference_design(object,match.arg(design_check))
  m <- .mf_model(object); eng <- .mf_engine(object); singular <- .mf_random_status(m)
  pattern <- .mf_singularity_pattern(m)
  if(isTRUE(singular)) warning("Singular fit (",pattern,"): conditional predictions require sensitivity review; keep design strata.",call.=FALSE)
  if(eng=="lme4" && inherits(m,c("lmerMod","glmerMod"))) {
    d <- as.data.frame(lme4::ranef(m,condVar=TRUE)); d$component <- "cond"
  } else if(eng=="glmmTMB") {
    d <- as.data.frame(glmmTMB::ranef(m,condVar=TRUE))
  } else stop("Standardized conditional prediction intervals currently require lme4 or glmmTMB; use native extraction for other engines.",call.=FALSE)
  required <- c("component","grpvar","term","grp","condval","condsd")
  if(!all(required %in% names(d)) || !nrow(d)) stop("Native conditional variance table unavailable.",call.=FALSE)
  z <- data.frame(component=as.character(d$component),group=as.character(d$grpvar),term=as.character(d$term),
    level=as.character(d$grp),estimate=d$condval,conditional.sd=d$condsd,stringsAsFactors=FALSE)
  if(anyDuplicated(z[,c("component","group","term","level")])) stop("Random prediction keys ambiguous.",call.=FALSE)
  if(!is.null(group)) {
    if(!is.character(group) || length(group)!=1L || is.na(group) || !group %in% z$group) stop("Unknown grouping factor.",call.=FALSE)
    z <- z[z$group==group,,drop=FALSE]
  }
  ok <- is.finite(z$conditional.sd) & z$conditional.sd>=0 & is.finite(z$estimate)
  z$conf.low <- z$conf.high <- NA_real_; q <- stats::qnorm((1+level)/2)
  z$conf.low[ok] <- z$estimate[ok]-q*z$conditional.sd[ok]; z$conf.high[ok] <- z$estimate[ok]+q*z$conditional.sd[ok]
  z$interval.method <- ifelse(ok,"conditional normal, plug-in parameters","unavailable")
  # PEV / reliability / accuracy against the fitted term variance (plug-in).
  z$pev <- ifelse(ok,z$conditional.sd^2,NA_real_)
  pts <- tryCatch(.mf_random_points(m),error=function(e) NULL)
  z$term.variance <- NA_real_
  if (!is.null(pts)) {
    pv <- pts[pts$parameter=="variance",,drop=FALSE]
    key <- paste(pv$component,pv$group,pv$term,sep="\r")
    z$term.variance <- pv$estimate[match(paste(z$component,z$group,z$term,sep="\r"),key)]
  }
  z$reliability <- ifelse(is.finite(z$pev) & is.finite(z$term.variance) & z$term.variance>0,
                          1-z$pev/z$term.variance,NA_real_)
  z$accuracy <- ifelse(is.finite(z$reliability),sqrt(pmax(0,z$reliability)),NA_real_)
  z$conf.level <- level
  gaussian_id <- identical(.mf_latent_scale(m),"response scale (Gaussian identity)")
  z$prediction <- if(gaussian_id) "empirical BLUP (conditional mean)"
                  else "conditional mode on the link scale (not a strict BLUP)"
  z$singular.fit <- singular; z$singular.pattern <- pattern; z$design.status <- status
  z$scale <- .mf_latent_scale(m); rownames(z)<-NULL
  attr(z,"interpretation") <- paste("Shrinkage toward zero is model-based partial pooling: the variance of",
    "these predictions is smaller than the term variance, and overlapping pointwise intervals do not",
    "separate neighbouring levels. pev is the plug-in conditional prediction-error variance;",
    "reliability = 1 - pev/term.variance and accuracy = sqrt(reliability) (a generalized-h2 analogue",
    "only when the level is the selection unit, e.g. genotype; name the definition). In a GLMM the",
    "prediction is a conditional mode on the link scale, not a strict BLUP. Plug-in intervals are",
    "pointwise conditional uncertainty, not full prediction-error intervals, simultaneous intervals",
    "or tests of fixed effects.")
  z
}

.mf_rlrt <- function(object,nsim,seed,design_check) {
  m <- .mf_model(object); status <- .mf_inference_design(object,design_check)
  if(!.mf_iid_intercepts(m) || length(lme4::VarCorr(m))!=1L || !lme4::isREML(m))
    stop("exact-RLRT requires a REML Gaussian lmer with exactly one random-intercept variance, unit weights and iid residuals.",call.=FALSE)
  .mf_random_status(m); X <- .mf_fixed_design_guard(m)
  g <- lme4::getME(m,"flist")[[1L]]
  if(nlevels(g)<2L || any(table(g)<2L) || ncol(X)+nlevels(g)>=nrow(X)) stop("Insufficient within-group replication or residual dimension for exact-RLRT.",call.=FALSE)
  # A group fixed effect can absorb the tested random-effect design entirely.
  if(as.double(nrow(X))*nlevels(g)>1e7) stop("Exact-RLRT design rank check exceeds the supported matrix size.",call.=FALSE)
  Z <- as.matrix(lme4::getME(m,"Z"))
  if(nrow(Z)!=nrow(X) || ncol(Z)!=nlevels(g) || any(abs(rowSums(Z)-1)>1e-8) || any(!Z %in% c(0,1)))
    stop("Random-intercept design cannot be verified for exact-RLRT.",call.=FALSE)
  RZ <- qr.resid(qr(X),Z)
  if(max(abs(RZ))<1e-8) stop("Random-intercept design is absorbed by fixed effects; variance is not identifiable.",call.=FALSE)
  s <- .mf_fit_sample(object)
  if(!isTRUE(s$verified) || any(s$offset!=0)) stop("Verified rows and no offset are required for exact-RLRT.",call.=FALSE)
  if(!is.numeric(nsim) || length(nsim)!=1L || !is.finite(nsim) || nsim<100 || nsim!=floor(nsim) || nsim>.Machine$integer.max) stop("nsim must be an integer of at least 100.",call.=FALSE)
  if(!is.numeric(seed) || length(seed)!=1L || !is.finite(seed) || abs(seed)>.Machine$integer.max || seed!=floor(seed)) stop("seed must be a finite integer.",call.=FALSE)
  .mf_need("RLRsim","single-component exact restricted likelihood ratio test")
  .mf_need("withr","reproducible exact-RLRT")
  ans <- withr::with_seed(seed,RLRsim::exactRLRT(m,nsim=as.integer(nsim),seed=seed))
  attr(ans,"mixedflow") <- list(group=names(lme4::VarCorr(m))[1L],nsim=nsim,seed=seed,
    design_status=status,null="single random-intercept variance = 0",reference="simulated finite-sample RLRT",
    caveat="Never remove a randomization stratum solely because of this test; no evidence of independence follows from non-rejection.")
  ans
}
