# Observed design support, not reconstructed randomization.
.mf_repeat_audit <- function(data,response,subject,axes,types,measurement_id,strata) {
  if (!is.null(subject) && length(subject)!=1L) stop("Use a globally unique subject ID column; materialize composite IDs explicitly.",call.=FALSE)
  if (!is.null(types) && (!is.character(types) || is.null(names(types)) || anyDuplicated(names(types)) || !setequal(names(types),axes) || anyNA(types) || !all(types %in% c("time","space","ordered","categorical")))) stop("axis_types must name all repeat axes with valid types.",call.=FALSE)
  if (length(measurement_id)) {
    .mf_design_columns(data,measurement_id,"measurement_id")
    if (is.null(subject) || !length(axes) || any(measurement_id %in% c(subject,axes))) stop("Technical IDs require subject and distinct measurement axes.",call.=FALSE)
  }
  if (!is.null(strata)) {
    if (!is.list(strata) || !length(strata) || is.null(names(strata)) || anyNA(names(strata)) || any(!nzchar(names(strata))) || anyDuplicated(names(strata))) stop("unit_strata must be a named list of grouping ID columns.",call.=FALSE)
    for (ids in strata) {
      .mf_design_columns(data,ids,"unit_strata")
      if (any(ids %in% c(axes,measurement_id))) stop("Measurement axes or technical IDs cannot define randomization strata.",call.=FALSE)
    }
  }
  axis <- lapply(axes,function(n) {
    x <- data[[n]]; type <- if(is.null(types)) "unspecified" else unname(types[n]); numeric_axis <- is.numeric(x)
    if (type %in% c("time","space") && (!numeric_axis || any(!is.finite(x)))) stop("Time/space axes require finite numeric coordinates; convert dates explicitly.",call.=FALSE)
    if (type=="ordered" && !is.ordered(x) && !numeric_axis) stop("Ordered axis requires numeric values or an ordered factor.",call.=FALSE)
    v <- if(numeric_axis) sort(unique(x)) else if(is.ordered(x)) levels(x) else unique(as.character(x))
    gaps <- if(numeric_axis) diff(v) else numeric()
    data.frame(axis=n,type=type,n_levels=length(v),min_gap=if(length(gaps)) min(gaps) else NA_real_,max_gap=if(length(gaps)) max(gaps) else NA_real_,regular=if(length(gaps)) all(abs(gaps-gaps[1L])<=1e-8*max(1,abs(gaps[1L]))) else NA)
  })
  axis <- if(length(axis)) do.call(rbind,axis) else data.frame()
  support <- data.frame(); duplicates <- integer(); warnings <- character()
  if (!is.null(subject) && length(axes)) {
    k <- c(subject,axes); groups <- .mf_design_id(data,subject)
    planned <- prod(vapply(data[axes],function(x) if(is.factor(x)) nlevels(x) else length(unique(x)),integer(1)))
    support <- do.call(rbind,lapply(split(seq_len(nrow(data)),groups),function(i) {
      observed <- i[!is.na(data[[response]][i])]
      data.frame(subject=as.character(data[[subject]][i[1L]]),n_rows=length(i),n_observed=sum(!is.na(data[[response]][i])),n_cells=nrow(unique(data[i,axes,drop=FALSE])),n_observed_cells=nrow(unique(data[observed,axes,drop=FALSE])),reference_grid_cells=planned)
    }))
    if (length(measurement_id)) {
      full <- data[c(k,measurement_id)]; duplicates <- which(duplicated(full)|duplicated(full,fromLast=TRUE))
      if(anyDuplicated(data[k])) warnings <- c(warnings,"Technical or subsample IDs do not resolve repeated biological keys; specify an explicit measurement model or aggregate with justification.")
    }
  }
  ids <- lapply(strata,function(cols) .mf_design_id(data,cols)); relations <- data.frame()
  if(length(ids)>1L) relations <- do.call(rbind,lapply(utils::combn(names(ids),2L,simplify=FALSE),function(pair) {
    a<-ids[[pair[1L]]]; b<-ids[[pair[2L]]]; u<-unique(data.frame(a,b)); ab<-!anyDuplicated(u$a); ba<-!anyDuplicated(u$b)
    data.frame(first=pair[1L],second=pair[2L],relation=if(ab&&ba) "same_partition" else if(ab) "first_nested_in_second" else if(ba) "second_nested_in_first" else "crossed_or_partial")
  }))
  list(axes=axis,support=support,technical_duplicate_rows=duplicates,stratum_relations=relations,warnings=warnings,reference_grid_note="Grid uses observed axis levels, or declared factor levels; not a planned visit schedule. Missing cells are descriptive, not automatically errors.")
}

.mf_stratum_check <- function(m,data,audit) {
  required <- audit$unit_strata
  if(is.null(required)) required <- list()
  # Repeated randomization units must have a corresponding grouping. A single-row
  # unit may be represented by the residual, unless explicitly required by the user.
  for(tr in names(audit$randomization)) {
    cols <- audit$randomization[[tr]]
    if(anyDuplicated(data[cols])) required <- c(required,stats::setNames(list(cols),paste0("treatment_",tr)))
  }
  subject <- unname(audit$roles["subject"])
  if(length(subject)==1L && !is.na(subject) && length(audit$repeat_axes) && anyDuplicated(data[subject])) required <- c(required,list(repeated_subject=subject))
  if(!length(required)) return(data.frame(stratum=character(),status=character(),matched_group=character()))
  groups <- tryCatch({
    if(inherits(m,c("lmerMod","glmerMod"))) {
      if(!identical(rownames(stats::model.frame(m)),rownames(data))) stop("row order differs")
      as.list(lme4::getME(m,"flist"))
    } else if(inherits(m,"lme") && !inherits(m,"nlme")) {
      if(!identical(rownames(m$groups),rownames(data))) stop("row order differs")
      as.list(m$groups)
    } else NULL
  },error=function(e) NULL)
  do.call(rbind,lapply(seq_along(required),function(i) {
    n <- names(required)[i]; u <- .mf_design_id(data,required[[i]])
    match_group <- if(length(groups)) names(groups)[vapply(groups,function(g) {
      if(length(g)!=length(u)||anyNA(g)) return(FALSE)
      pairs <- unique(data.frame(u=u,g=g)); !anyDuplicated(pairs$u)&&!anyDuplicated(pairs$g)
    },logical(1))] else character()
    data.frame(stratum=n,status=if(length(match_group)) "group_partition_present" else if(length(groups)) "group_partition_missing" else "group_partition_unverified",matched_group=paste(match_group,collapse=", "))
  }))
}

# Do not compress calendar gaps into consecutive factor levels.
.mf_temporal_guard <- function(data,time,group,discrete,structured=FALSE) {
  if(length(time)!=1L || length(group)!=1L || identical(time,group)) stop("Distinct time and globally unique group columns are required.",call.=FALSE)
  .mf_design_columns(data,c(time,group),"temporal key")
  x <- data[[time]]
  if(!is.numeric(x) || any(!is.finite(x))) stop("Supply finite numeric time; encode ordered visits explicitly.",call.=FALSE)
  if(discrete && any(x!=floor(x))) stop("Discrete AR1/Toeplitz requires integer visit indices; use CAR1 for continuous time.",call.=FALSE)
  if(anyDuplicated(data[c(group,time)])) stop("Duplicate group-time keys; resolve subsampling or specify a measurement model.",call.=FALSE)
  if(length(unique(x))<2L || !anyDuplicated(data[group])) stop("At least two distinct repeated visits are required.",call.=FALSE)
  if(structured && any(diff(sort(unique(x)))!=1)) stop("Structured discrete covariance would compress missing global visits; use a complete explicit calendar or a continuous-time model.",call.=FALSE)
  invisible(TRUE)
}
.mf_temporal_result <- function(fit,type,level,time,group) {
  if(level=="structured_random") {
    sample <- fit$audit$sample
    if(!isTRUE(sample$verified)) stop("Cannot verify temporal levels after exclusions.",call.=FALSE)
    idx <- match(sample$ids,rownames(fit$data))
    if(anyNA(idx) || !setequal(fit$data[[time]][idx],fit$data[[time]])) stop("A complete visit level was lost during fitting; discrete covariance may compress the calendar.",call.=FALSE)
  }
  fit$specification$covariance <- type; fit$specification$level <- level
  fit$specification$time <- time; fit$specification$group <- group
  fit
}

.mf_temporal_formula <- function(data,time,group,correlation_group=NULL) {
  cols <- if(is.null(correlation_group)) group else correlation_group
  .mf_design_columns(data,cols,"correlation grouping")
  if(!identical(utils::tail(cols,1L),group) || time %in% cols) stop("Nested correlation groups must end in the declared subject group.",call.=FALSE)
  for(n in setdiff(cols,group)) if(anyDuplicated(unique(data[c(group,n)])[[group]])) stop("Subject IDs must be globally unique across parent strata.",call.=FALSE)
  stats::as.formula(paste("~",.mf_bt(time),"|",paste(.mf_bt(cols),collapse="/")))
}
