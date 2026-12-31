# Candidate covariance contracts for 03I-03L. Estimation is delegated to native engines.
.mf_add_covariance_term <- function(response,fixed,term) {
  f <- .mf_fixed_formula(response,fixed)
  if(length(f)!=3L || !is.symbol(f[[2L]]) || !identical(as.character(f[[2L]]),response))
    stop("Fixed formula must use the declared response column.",call.=FALSE)
  stats::update(f,stats::as.formula(paste(". ~ . +",term),env=environment(f)))
}

.mf_spatial_prepare <- function(data,x,y,group,coordinate_scale,angle) {
  if(length(x)!=1L||length(y)!=1L||identical(x,y)) stop("Two distinct spatial coordinate columns are required.",call.=FALSE)
  .mf_design_columns(data,c(x,y),"spatial coordinates")
  if(!all(vapply(data[c(x,y)],function(v) is.numeric(v)&&all(is.finite(v)),logical(1)))) stop("Coordinates must be finite numeric values in compatible distance units.",call.=FALSE)
  if(!is.numeric(coordinate_scale)||length(coordinate_scale)!=2L||any(!is.finite(coordinate_scale))||any(coordinate_scale<=0)||!is.numeric(angle)||length(angle)!=1L||!is.finite(angle)) stop("Use two positive finite coordinate scales and one finite angle.",call.=FALSE)
  if(any(c(".mf_x",".mf_y",".mf_pos",".mf_spatial_group") %in% names(data))) stop("Reserved spatial columns already exist.",call.=FALSE)
  if(is.null(group)) {
    warning("Assuming one spatial covariance field. Supply group for independent fields; coordinates are not replicates.",call.=FALSE)
    data$.mf_spatial_group <- factor(rep(1,nrow(data))); group <- ".mf_spatial_group"
  }
  if(length(group)!=1L||group %in% c(x,y)) stop("Use a distinct globally unique field ID column.",call.=FALSE)
  .mf_design_columns(data,group,"spatial field")
  if(anyDuplicated(data[c(group,x,y)])) stop("Duplicate field-coordinate keys; repeated observations require an explicit measurement or space-time model.",call.=FALSE)
  if(!anyDuplicated(data[group])) stop("No repeated spatial locations within fields.",call.=FALSE)
  theta <- (angle %% 360)*pi/180
  data$.mf_x <- (cos(theta)*data[[x]]+sin(theta)*data[[y]])/coordinate_scale[1L]
  data$.mf_y <- (-sin(theta)*data[[x]]+cos(theta)*data[[y]])/coordinate_scale[2L]
  if(any(!is.finite(data$.mf_x))||any(!is.finite(data$.mf_y))) stop("Transformed coordinates are nonfinite.",call.=FALSE)
  list(data=data,group=group)
}

.mf_prepare_separable <- function(data,response,fixed,axes,group,axis_structures,random_groups,design) {
  if(!is.character(axes)||!length(axes) %in% c(2L,3L)||anyNA(axes)||length(group)!=1L||length(response)!=1L||anyDuplicated(c(axes,group,response))) stop("Two or three distinct axes, a covariance block and a response are required.",call.=FALSE)
  n_axis <- length(axes)
  .mf_design_columns(data,c(axes,group),"separable covariance key")
  .mf_design_columns(data,response,"response")
  if(!is.numeric(data[[response]])||any(!is.finite(data[[response]]))) stop("Separable candidate requires complete finite Gaussian observations.",call.=FALSE)
  if(anyDuplicated(data[c(group,axes)])) stop("Duplicate covariance-block by axis keys; do not treat subsamples as independent observations.",call.=FALSE)
  types <- c(ar1="ar1m",arh1="ar1m",cs="csm",us="usm",diag="dsm",iid="ism")
  if(!is.character(axis_structures)||length(axis_structures)!=n_axis||anyNA(axis_structures)||!all(axis_structures %in% names(types))) stop("Supply one explicit supported axis_structures entry per axis.",call.=FALSE)
  if(!is.character(random_groups)||anyNA(random_groups)||anyDuplicated(random_groups)||any(random_groups %in% c(axes,response))) stop("Declare random_groups explicitly, using character(0) only if no random intercepts are scientifically needed.",call.=FALSE)
  if(length(random_groups)) .mf_design_columns(data,random_groups,"random groups")
  if(length(random_groups)>1L) for(pair in utils::combn(random_groups,2L,simplify=FALSE)) {
    u <- unique(data[pair]); if(!anyDuplicated(u[[1L]])&&!anyDuplicated(u[[2L]])) stop("Two random intercept terms identify the same partition; variance components are confounded.",call.=FALSE)
  }
  if(!is.list(design)||is.null(design$randomization)||!identical(design$subject,group)||!setequal(design$repeat_axes,axes)) stop("Declare design with subject=group, all repeat_axes and treatment randomization units.",call.=FALSE)
  a <- do.call(mixed_design_audit,c(list(data=data,response=response),design))
  if(length(a$undeclared_treatments)||length(a$measurement_keys$duplicate_rows)||any(vapply(a$replication_by_treatment,function(z) isTRUE(z$unreplicated)||isTRUE(z$assignment_conflict),logical(1)))) stop("Declared design has replication, assignment or measurement-key risks.",call.=FALSE)
  # A covariance block represents a repeated unit's residual dependence, not an additional random intercept.
  required <- a$unit_strata
  for(tr in names(a$randomization)) {
    ids <- a$randomization[[tr]]
    if(anyDuplicated(data[ids])) required <- c(required,stats::setNames(list(ids),paste0("treatment_",tr)))
  }
  for(n in names(required)) {
    u <- .mf_design_id(data,required[[n]])
    candidates <- if(n %in% names(a$unit_strata)) random_groups else unique(c(random_groups,group))
    ok <- any(vapply(candidates,function(g) { pairs<-unique(data.frame(u=u,g=data[[g]])); !anyDuplicated(pairs$u)&&!anyDuplicated(pairs$g) },logical(1)))
    if(!ok) stop("Required randomization or explicit random stratum is absent: ",n,".",call.=FALSE)
  }
  f <- .mf_fixed_formula(response,fixed)
  if(length(f)!=3L||!is.symbol(f[[2L]])||!identical(as.character(f[[2L]]),response)||.mf_has_random_bars(f)) stop("Supply a fixed-only formula for the declared response; use random_groups for random intercepts.",call.=FALSE)
  mf <- stats::model.frame(f,data=data,na.action=stats::na.fail)
  X <- stats::model.matrix(f,mf)
  if(nrow(X)!=nrow(data)||any(!is.finite(X))||qr(X)$rank!=ncol(X)) stop("Fixed design must be complete, finite and full rank.",call.=FALSE)
  if(!is.null(stats::model.offset(mf))) stop("Offsets are not yet admitted in the separable candidate.",call.=FALSE)
  reserved <- c(paste0(".mf_axis",seq_len(n_axis)),".mf_pair")
  if(any(reserved %in% names(data))) stop("Reserved separable covariance columns already exist.",call.=FALSE)
  dat <- data; terms <- character(n_axis)
  for(i in seq_len(n_axis)) {
    v <- data[[axes[i]]]; st <- axis_structures[i]
    if(is.numeric(v)&&any(!is.finite(v))) stop("Nonfinite covariance coordinate.",call.=FALSE)
    if(st %in% c("ar1","arh1")) {
      if(!is.numeric(v)||any(!is.finite(v))||any(v!=floor(v))||any(diff(sort(unique(v)))!=1)) stop("AR axes require consecutive integer indices; do not compress missing global visits.",call.=FALSE)
    }
    lev <- if(is.numeric(v)) sort(unique(v)) else if(is.factor(v)) levels(droplevels(v)) else sort(unique(as.character(v)))
    if(length(lev)<2L) stop("Each covariance axis needs at least two observed levels.",call.=FALSE)
    dat[[reserved[i]]] <- factor(v,levels=lev,ordered=st %in% c("ar1","arh1"))
    terms[i] <- paste0(types[[st]],"(",reserved[i],if(st=="arh1") ', variance="heterogeneous"' else "",")")
  }
  dat$.mf_pair <- factor(data[[group]])
  for(g in random_groups) {
    if(!is.factor(data[[g]]) && g %in% all.vars(f)) stop("A random ID also used in fixed effects must be explicitly factor-coded before fitting.",call.=FALSE)
    if(!is.factor(data[[g]])) dat[[g]] <- factor(data[[g]])
  }
  if(!anyDuplicated(dat$.mf_pair)) stop("No repeated observations within covariance blocks.",call.=FALSE)
  if(nlevels(dat$.mf_pair)<3L) warning("Fewer than three covariance blocks; identifiability and independent replication need special scrutiny.",call.=FALSE)
  rcov <- stats::as.formula(paste("~ vsm(",paste(c(terms,"ism(.mf_pair)"),collapse=", "),")"))
  random <- if(length(random_groups)) stats::as.formula(paste("~",paste(.mf_bt(random_groups),collapse=" + "))) else NULL
  sizes <- vapply(dat[reserved[seq_len(n_axis)]],nlevels,integer(1))
  # Parameter count on the normalized covariance-shape scale. This is a screen, not a rank test of the REML information matrix.
  shape_n <- vapply(seq_len(n_axis),function(i) {
    k <- as.double(sizes[i]); switch(axis_structures[i],iid=0,diag=k-1,cs=1,ar1=1,arh1=k,us=k*(k+1)/2-1)
  },numeric(1))
  total_par <- 1+sum(shape_n)+length(random_groups)
  residual_df <- nrow(X)-qr(X)$rank
  if(residual_df<=0 || total_par>residual_df) stop("Covariance parameter count exceeds available residual degrees of freedom; specify a defensible lower-dimensional structure explicitly.",call.=FALSE)
  # Require observed pairs within blocks along each non-IID correlation dimension.
  support <- lapply(seq_len(n_axis),function(i) {
    other <- c(group,axes[-i]); pairs <- split(data[[axes[i]]],.mf_design_id(data,other))
    observed <- sum(vapply(pairs,function(v) length(unique(v))>=2L,logical(1)))
    data.frame(axis=axes[i],structure=axis_structures[i],levels=sizes[i],shape_parameters=shape_n[i],matched_slices=observed)
  })
  support <- do.call(rbind,support)
  if(any(support$matched_slices==0 & support$structure %in% c("ar1","arh1","cs","us"))) warning("No matched within-block slices for a correlated axis; separability may be poorly identified. Review joint support before inference.",call.=FALSE)
  if(total_par>=nlevels(dat$.mf_pair)) warning("Covariance parameter count is at least the number of covariance blocks; inspect identifiability and few-block inference.",call.=FALSE)
  list(data=dat,fixed=f,random=random,rcov=rcov,audit=a,support=support,
       coordinate_dimension=prod(as.double(sizes)),covariance_parameters=total_par,residual_df_screen=residual_df)
}

.mf_fit_separable <- function(data,response,fixed,axes,group,axis_structures,random_groups,design,family,call) {
  family <- .mf_family(family)
  if(!identical(family$family,"gaussian")||!identical(family$link,"identity")) stop("Separable candidate is limited to Gaussian identity models; no working-scale GLMM substitution.",call.=FALSE)
  z <- .mf_prepare_separable(data,response,fixed,axes,group,axis_structures,random_groups,design)
  .mf_need_version("sommer","4.5.32","explicitly paired separable residual covariance")
  fit <- .mf_capture_fit(.mf_with_attached(c("sommer","enhancer"),sommer::mmes(fixed=z$fixed,random=z$random,rcov=z$rcov,data=z$data,method=sommer::mmes_method(objective="reml",integration="exact"))))
  out <- .mf_wrap(fit,"sommer",call,data,design=z$audit,specification=list(solver="mmes",covariance="separable_Kronecker",level="residual",axes=axes,axis_structures=axis_structures,group=group,random_groups=random_groups,random=z$random,rcov=z$rcov,family=family,likelihood="REML",axis_support=z$support,coordinate_dimension=z$coordinate_dimension,covariance_parameters=z$covariance_parameters,residual_df_screen=z$residual_df_screen))
  out$audit$design_screen <- "candidate_native_partition_unverified"
  out$audit$design_input_rows_only <- TRUE
  out$audit$native_missingness <- fit$obsInfo
  # Do not manufacture an analysis-row or grouping certificate for a new engine.
  out
}

# Keep the existing internal two-axis entry points for regression tests and extensions.
.mf_prepare_separable2 <- function(data,response,fixed,axes,group,axis_structures,random_groups,design) {
  if(length(axes)!=2L) stop("Two axes are required by this compatibility helper.",call.=FALSE)
  .mf_prepare_separable(data,response,fixed,axes,group,axis_structures,random_groups,design)
}
.mf_fit_separable2 <- function(data,response,fixed,axes,group,axis_structures,random_groups,design,family,call) {
  if(length(axes)!=2L) stop("Two axes are required by this compatibility helper.",call.=FALSE)
  .mf_fit_separable(data,response,fixed,axes,group,axis_structures,random_groups,design,family,call)
}
