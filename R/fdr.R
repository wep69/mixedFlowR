# Full predeclared pool, no filtering and no repeated adjustment.
.mf_pool_p <- function(p,method) {
  if(length(method)!=1L || !method %in% c("BH","BY","holm","bonferroni")) stop("Unsupported pooled adjustment.",call.=FALSE)
  if(!is.numeric(p) || !length(p) || any(!is.finite(p)) || any(p<0 | p>1)) stop("The full pool must contain valid raw P values; no incomplete pool is adjusted.",call.=FALSE)
  stats::p.adjust(p,method=method,n=length(p))
}
