#' Audit an agronomic mixed-model design
#'
#' Examines factor support, balance, replication and the declared experimental hierarchy before a model is fitted.
#' The audit is descriptive and design-aware; it does not infer randomization that was not supplied by the user.
#'
#' @param data Data frame.
#' @param response Response column name.
#' @param block Optional block column name.
#' @param whole Optional whole-plot treatment column name.
#' @param sub Optional subplot treatment column name.
#' @param subject Optional repeated-measures subject column name.
#' @param time Optional time column name.
#' @param randomization Named list mapping each between-unit treatment column to its experimental-unit ID columns (possibly composite). The user declares the randomization, not the package.
#' @param repeat_axes Character vector of up to three measurement axes. These are not independent replicates.
#' @param axis_types Optional named character vector for all repeat axes: time, space, ordered, or categorical.
#' @param measurement_id Optional technical/subsample ID columns. Does not certify independence or resolve biological duplicates.
#' @param unit_strata Optional named list of required random grouping strata, each a vector of ID columns. Report observed nesting/crossing and check fitted group partitions.
#' @return A `mixedflow_audit` object with variable roles, cell counts, balance diagnostics and warnings.
#' @export
#' @examples
#' # Scenario 1: split-plot with declared randomization units per stratum
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' a1 <- mixed_design_audit(
#'   d1, "yield", block = "block", whole = "variety", sub = "nitrogen",
#'   randomization = list(variety = c("block", "variety"),
#'                        nitrogen = c("block", "variety", "nitrogen")))
#' a1$warnings
#' # Scenario 2: repeated measures, treatment randomized to subjects
#' library(mixedFlowR)
#' d2 <- mixed_data("longitudinal")
#' a2 <- mixed_design_audit(d2, "height", subject = "subject", time = "time",
#'                          randomization = list(treatment = "subject"))
#' a2$warnings
#' # Scenario 3: leaf subsamples within plots; plots are the units
#' library(mixedFlowR)
#' set.seed(301)
#' d3 <- data.frame(plot = factor(1:6), trt = factor(rep(c("a", "b"), each = 3)))
#' d3 <- d3[rep(1:6, each = 4), ]
#' d3$leaf <- rep(1:4, 6)
#' d3$y <- 10 + 2 * (d3$trt == "b") + rnorm(nrow(d3), 0, 1)
#' a3 <- mixed_design_audit(d3, "y", subject = "plot",
#'                          randomization = list(trt = "plot"))
#' a3$replication_by_treatment$trt$replication
#' @references
#' Hurlbert, S. H. (1984). Pseudoreplication and the design
#' of ecological field experiments. *Ecological Monographs*,
#' 54(2), 187--211. \doi{10.2307/1942661}
#'
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
mixed_design_audit <- function(data, response, block=NULL, whole=NULL, sub=NULL, subject=NULL, time=NULL, randomization=NULL, repeat_axes=NULL, axis_types=NULL, measurement_id=NULL, unit_strata=NULL) {
  .mf_design_columns(data, response, "response")
  if (length(response)!=1L) stop("Supply one response column.", call.=FALSE)
  roles <- c(response=response, block=block, whole=whole, sub=sub, subject=subject, time=time)
  roles <- roles[!vapply(roles, is.null, logical(1))]
  missing_vars <- setdiff(unname(roles), names(data))
  if (length(missing_vars)) stop("Missing design variables: ", paste(missing_vars, collapse=", "), call.=FALSE)
  factors <- unique(c(block, whole, sub, subject, time)); factors <- factors[!is.na(factors) & nzchar(factors)]
  if (length(factors)) .mf_design_columns(data, factors, "design roles")
  grid_size <- prod(vapply(data[factors],function(x) if(is.factor(x)) nlevels(x) else length(unique(x)),integer(1)))
  balance <- if (length(factors) && grid_size<=1e6) mixed_balance(data, factors) else data.frame()
  hierarchy <- mixed_hierarchy(data, block=block, whole=whole, sub=sub, subject=subject, time=time)
  # Default screening uses the highest declared treatment stratum, not subplot rows.
  default_cluster <- if (!is.null(whole) && !is.null(block)) c(block, whole) else subject
  pseudo <- mixed_pseudorep(data, response=response, cluster=default_cluster,
                            treatment=whole %||% sub, quiet=TRUE)
  if (is.null(repeat_axes)) repeat_axes <- time
  if (length(repeat_axes) > 3L || anyDuplicated(repeat_axes))
    stop("Declare at most three distinct measurement axes.", call.=FALSE)
  if (length(repeat_axes)) .mf_design_columns(data, repeat_axes, "repeat_axes")
  multidimensional <- .mf_repeat_audit(data,response,subject,repeat_axes,axis_types,measurement_id,unit_strata)
  by_treatment <- list()
  if (!is.null(randomization)) {
    if (!is.list(randomization) || !length(randomization) || is.null(names(randomization)) ||
        anyNA(names(randomization)) || any(!nzchar(names(randomization))) || anyDuplicated(names(randomization)))
      stop("randomization must be a named list of treatment columns and unit ID columns.", call.=FALSE)
    .mf_design_columns(data, names(randomization), "randomization treatments")
    if (any(names(randomization) %in% repeat_axes))
      stop("A repeated axis is not a between-unit treatment. Declare its assignment separately.", call.=FALSE)
    by_treatment <- lapply(names(randomization), function(tr) {
      ids <- randomization[[tr]]
      .mf_design_columns(data, ids, "randomization unit")
      if (any(ids %in% c(repeat_axes,measurement_id))) stop("Measurement axes cannot define independent randomization units.", call.=FALSE)
      if (tr %in% ids && length(ids) == 1L) stop("A treatment label alone is not a unit ID.", call.=FALSE)
      mixed_pseudorep(data, response, cluster=ids, treatment=tr, quiet=TRUE)
    })
    names(by_treatment) <- names(randomization)
  }
  measurement <- NULL
  if (!is.null(subject) && length(repeat_axes)) {
    key <- unique(c(subject, repeat_axes))
    .mf_design_columns(data, key, "measurement key")
    measurement <- list(columns=key, duplicate_rows=which(duplicated(data[key]) |
      duplicated(data[key], fromLast=TRUE)))
  }
  warnings <- multidimensional$warnings
  if(grid_size>1e6) warnings <- c(warnings,"Cartesian balance grid exceeds one million cells; use per-subject support instead.")
  if (anyNA(data[[response]])) warnings <- c(warnings, "Response contains missing values.")
  if (nrow(balance) && any(balance$n == 0)) warnings <- c(warnings, "At least one declared design cell is empty.")
  if (!is.null(subject) && !length(repeat_axes)) warnings <- c(warnings, "Subject was declared without an explicit time/order variable.")
  undeclared <- setdiff(unique(c(whole, sub)), names(by_treatment))
  if (length(undeclared)) warnings <- c(warnings, paste("Missing explicit randomization unit for:", paste(undeclared, collapse=", ")))
  if (length(repeat_axes) && is.null(subject)) warnings <- c(warnings, "Repeated axes declared without a subject ID; measurement keys cannot be audited.")
  if (is.null(randomization)) warnings <- c(warnings, "Randomization units not explicitly declared for each treatment; replication is not certified.")
  for (tr in names(by_treatment)) {
    z <- by_treatment[[tr]]
    if (isTRUE(z$unreplicated)) warnings <- c(warnings, paste("Fewer than two observed units for at least one level of", tr))
    if (isTRUE(z$assignment_conflict)) warnings <- c(warnings, paste("Multiple levels assigned to a declared between-unit treatment within one unit:", tr))
  }
  if (length(measurement$duplicate_rows)) warnings <- c(warnings, "Duplicate subject-by-measurement keys: declare subsampling or another measurement ID.")
  structure(list(n=nrow(data), roles=roles, balance=balance, hierarchy=hierarchy,
                 pseudoreplication=pseudo, randomization=randomization,
                 replication_by_treatment=by_treatment, undeclared_treatments=undeclared, repeat_axes=repeat_axes,
                 measurement_keys=measurement, multidimensional=multidimensional, unit_strata=unit_strata, warnings=unique(warnings)), class="mixedflow_audit")
}

`%||%` <- function(x, y) if (is.null(x) || length(x)==0L) y else x

#' Represent the declared experimental hierarchy
#'
#' Creates an edge list linking block, whole plot, subplot, subject and repeated-measure levels.
#' @param data Data frame.
#' @param block,whole,sub,subject,time Optional column names.
#' @return A list containing hierarchy roles and parent-child edges.
#' @export
#' @examples
#' # Scenario 1: split-plot hierarchy, block / whole plot / subplot
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' mixed_hierarchy(d1, block = "block", whole = "variety", sub = "nitrogen")
#' # Scenario 2: longitudinal hierarchy, subject / time
#' library(mixedFlowR)
#' d2 <- mixed_data("longitudinal")
#' mixed_hierarchy(d2, subject = "subject", time = "time")
#' # Scenario 3: repeated plants within blocks over time
#' library(mixedFlowR)
#' d3 <- expand.grid(block = factor(1:4), plant = factor(1:5), week = 0:3)
#' mixed_hierarchy(d3, block = "block", subject = "plant", time = "week")
#' @references
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
#'
#' Hurlbert, S. H. (1984). Pseudoreplication and the design
#' of ecological field experiments. *Ecological Monographs*,
#' 54(2), 187--211. \doi{10.2307/1942661}
mixed_hierarchy <- function(data, block=NULL, whole=NULL, sub=NULL, subject=NULL, time=NULL) {
  roles <- Filter(Negate(is.null), list(block=block, whole=whole, sub=sub, subject=subject, time=time))
  if (!length(roles)) return(list(roles=character(), edges=data.frame(parent=character(), child=character())))
  vars <- unlist(roles, use.names=TRUE)
  miss <- setdiff(vars, names(data)); if (length(miss)) stop("Unknown hierarchy variables: ", paste(miss, collapse=", "), call.=FALSE)
  ord <- c("block","whole","sub","subject","time"); present <- ord[ord %in% names(roles)]
  edges <- data.frame(parent=character(), child=character(), relation=character())
  if (length(present)>1L) for (i in seq_len(length(present)-1L)) {
    edges <- rbind(edges, data.frame(parent=roles[[present[i]]], child=roles[[present[i+1L]]], relation="declared nested/order"))
  }
  list(roles=vars, edges=edges)
}

#' Check balance and support of design cells
#'
#' Expands the Cartesian product of declared factors and reports the observed count in every cell.
#' @param data Data frame.
#' @param factors Character vector of factor columns.
#' @return A data frame with one row per possible cell and its count `n`.
#' @export
#' @examples
#' # Scenario 1: full cell support of the teaching split-plot
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' head(mixed_balance(d1, c("block", "variety", "nitrogen")))
#' # Scenario 2: treatment-by-time support in repeated measures
#' library(mixedFlowR)
#' d2 <- mixed_data("longitudinal")
#' mixed_balance(d2, c("treatment", "time"))
#' # Scenario 3: deliberately incomplete grid; empty cells have n = 0
#' library(mixedFlowR)
#' d3 <- expand.grid(block = factor(1:4), trt = factor(c("a", "b", "c")))
#' d3 <- d3[-c(2, 7, 11), ]
#' b3 <- mixed_balance(d3, c("block", "trt"))
#' b3[b3$n == 0, ]
#' @references
#' Cochran, W. G. and Cox, G. M. (1957). *Experimental Designs*,
#' 2nd edition. Wiley, New York.
#'
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
mixed_balance <- function(data, factors) {
  stopifnot(is.data.frame(data), length(factors)>=1L)
  miss <- setdiff(factors, names(data)); if (length(miss)) stop("Unknown factor columns: ", paste(miss, collapse=", "), call.=FALSE)
  lev <- lapply(data[factors], function(x) if (is.factor(x)) levels(x) else sort(unique(x)))
  names(lev) <- factors
  grid <- do.call(expand.grid, c(lev, stringsAsFactors=FALSE))
  obs <- stats::aggregate(rep(1, nrow(data)), data[factors], length); names(obs)[ncol(obs)] <- "n"
  out <- merge(grid, obs, by=factors, all.x=TRUE, sort=FALSE); out$n[is.na(out$n)] <- 0L
  out
}

#' Screen for potential pseudoreplication
#'
#' Reports how many observations occur within each declared experimental cluster and treatment. It is a screening tool,
#' not an automatic proof of pseudoreplication, because independence depends on randomization and the scientific design.
#' @param data Data frame.
#' @param response Response column name.
#' @param cluster Cluster/experimental-unit column name, vector of composite ID column names, or row-aligned vector of cluster IDs.
#' @param treatment Optional treatment column name.
#' @param quiet Suppress warnings when `TRUE`.
#' @return A list with replication counts and screening flags.
#' @export
#' @examples
#' # Scenario 1: repeated observations within each plant
#' library(mixedFlowR)
#' d1 <- mixed_data("longitudinal")
#' x1 <- mixed_pseudorep(d1, "height", cluster = "subject",
#'                       treatment = "treatment", quiet = TRUE)
#' x1$replication
#' # Scenario 2: whole plots as composite clusters in a split-plot
#' library(mixedFlowR)
#' d2 <- mixed_data("splitplot")
#' x2 <- mixed_pseudorep(d2, "yield", cluster = c("block", "variety"),
#'                       treatment = "variety", quiet = TRUE)
#' x2$replication
#' # Scenario 3: one plot per treatment with many leaf subsamples (unreplicated)
#' library(mixedFlowR)
#' set.seed(311)
#' d3 <- data.frame(plot = factor(rep(1:2, each = 20)),
#'                  trt = factor(rep(c("a", "b"), each = 20)),
#'                  y = rnorm(40, mean = rep(c(10, 13), each = 20)))
#' x3 <- mixed_pseudorep(d3, "y", cluster = "plot", treatment = "trt",
#'                       quiet = TRUE)
#' x3$replication
#' x3$unreplicated
#' @references
#' Hurlbert, S. H. (1984). Pseudoreplication and the design
#' of ecological field experiments. *Ecological Monographs*,
#' 54(2), 187--211. \doi{10.2307/1942661}
#'
#' Milliken, G. A. and Johnson, D. E. (2009). *Analysis of
#' Messy Data, Volume 1: Designed Experiments*, 2nd edition.
#' Chapman and Hall/CRC, Boca Raton.
mixed_pseudorep <- function(data, response, cluster=NULL, treatment=NULL, quiet=FALSE) {
  .mf_design_columns(data, response, "response")
  if (length(response) != 1L) stop("Supply one response column.", call.=FALSE)
  if (is.null(cluster)) {
    if (!quiet) warning("No experimental-unit/cluster variable was supplied; independence cannot be audited.", call.=FALSE)
    return(list(cluster_declared=FALSE, counts=data.frame(), potential_issue=NA))
  }
  if (is.character(cluster) && length(cluster) && all(cluster %in% names(data))) {
    cl <- .mf_design_id(data, cluster)
  } else {
    if (length(cluster)==1L && is.character(cluster)) stop("Unknown cluster column.", call.=FALSE)
    if (length(cluster)!=nrow(data)) stop("cluster must identify every row.", call.=FALSE)
    if (anyNA(cluster)) stop("Cluster IDs cannot be missing.", call.=FALSE)
    cl <- factor(cluster)
  }
  if (!is.null(treatment)) {
    .mf_design_columns(data, treatment, "treatment")
    if (length(treatment)!=1L) stop("Supply one treatment column.", call.=FALSE)
    tr <- if (is.factor(data[[treatment]])) data[[treatment]] else factor(data[[treatment]])
  } else tr <- factor(rep("all", nrow(data)))
  observed <- !is.na(data[[response]])
  tab <- as.data.frame(table(cluster=cl, treatment=tr), stringsAsFactors=FALSE)
  names(tab)[3] <- "n"; tab <- tab[tab$n>0, , drop=FALSE]
  obs <- table(cl[observed], tr[observed])
  counts <- data.frame(treatment=colnames(obs), n_units=colSums(obs>0),
                       n_observations=colSums(obs), row.names=NULL)
  issue <- any(tab$n>1)
  conflict <- any(rowSums(table(cl,tr)>0)>1)
  unreplicated <- any(counts$n_units<2L)
  if (!quiet && (issue || conflict || unreplicated))
    warning("Replication screen flagged repeated observations, multiple assignments or fewer than two observed units per level; review the design.", call.=FALSE)
  list(cluster_declared=TRUE, counts=tab, repeated_within_cluster=issue,
       potential_issue=issue || conflict || unreplicated, replication=counts,
       n_units_total=nlevels(cl), n_units_observed=sum(rowSums(obs)>0),
       assignment_conflict=conflict, unreplicated=unreplicated,
       note="Unit counts are declared, not proof of independence. Repetition alone does not prove pseudoreplication. Multiple treatment levels in one unit may be legitimate for within-unit designs.")
}

.mf_design_columns <- function(data, cols, role) {
  if (!is.data.frame(data) || !is.character(cols) || !length(cols) || anyNA(cols) ||
      any(!nzchar(cols)) || anyDuplicated(cols) || !all(cols %in% names(data)))
    stop("Invalid or unknown columns for ", role, ".", call.=FALSE)
  if (role != "response" && any(vapply(data[cols], anyNA, logical(1))))
    stop("Missing identifiers or levels in ", role, ".", call.=FALSE)
  invisible(TRUE)
}

.mf_design_id <- function(data, cols) {
  .mf_design_columns(data, cols, "cluster")
  # Integer level codes avoid collisions caused by separators inside labels.
  codes <- lapply(data[cols], function(x) as.integer(factor(x)))
  factor(do.call(paste, c(unname(codes), list(sep=":"))))
}
