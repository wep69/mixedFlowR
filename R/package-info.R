#' Inspect mixedFlowR backend capabilities
#' @return A data frame with package, installed (namespace loaded), version, and additional diagnostic columns present, usable, disk_version, minimum, status and detail. Loadability does not certify model or binary compatibility.
#' @export
#' @examples
#' # Scenario 1: all backend capabilities
#' library(mixedFlowR)
#' head(mixed_capabilities())
#' # Scenario 2: engines that are installed and usable
#' library(mixedFlowR)
#' caps2 <- mixed_capabilities()
#' caps2[caps2$installed, c("package", "version", "status")]
#' # Scenario 3: engines that are missing or not usable, with the reason
#' library(mixedFlowR)
#' caps3 <- mixed_capabilities()
#' caps3[!caps3$installed, c("package", "status", "detail")]
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Brooks, M. E., Kristensen, K., van Benthem, K. J.,
#' Magnusson, A., Berg, C. W., Nielsen, A., Skaug, H. J.,
#' Maechler, M. and Bolker, B. M. (2017). glmmTMB balances speed
#' and flexibility among packages for zero-inflated generalized
#' linear mixed modeling. *The R Journal*, 9(2), 378--400.
#' \doi{10.32614/RJ-2017-066}
mixed_capabilities <- function() {
  rows <- lapply(.mf_dependency_packages,.mf_dependency_probe)
  out <- do.call(rbind,lapply(rows,as.data.frame,stringsAsFactors=FALSE))
  out[c("package","installed","version","present","usable","disk_version","minimum","status","detail")]
}

#' Inspect the 70-block implementation registry
#' @param module Optional regular-expression filter for module names.
#' @return A data frame with block, module, public function and implementation status.
#' @export
#' @examples
#' # Scenario 1: the full 70-block implementation registry
#' library(mixedFlowR)
#' b1 <- mixed_blocks()
#' nrow(b1)
#' head(b1)
#' # Scenario 2: bootstrap-related blocks only
#' library(mixedFlowR)
#' mixed_blocks("Bootstrap")
#' # Scenario 3: spatial and field-trial blocks via a regular expression
#' library(mixedFlowR)
#' mixed_blocks("Spatial|field")
#' @references
#' Wickham, H. and Bryan, J. (2023). *R Packages*, 2nd
#' edition. O'Reilly Media, Sebastopol, CA.
#'
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
mixed_blocks <- function(module=NULL) {
  z<-do.call(rbind,lapply(seq_along(.mixedflow_blocks),function(i) data.frame(block=i,module=.mixedflow_blocks[[i]]$module,function_name=.mixedflow_blocks[[i]]$function_name,status=.mixedflow_blocks[[i]]$status,stringsAsFactors=FALSE)))
  if(!is.null(module)) z<-z[grepl(module,z$module,ignore.case=TRUE),,drop=FALSE]; rownames(z)<-NULL; z
}
