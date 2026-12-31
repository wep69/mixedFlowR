# Run in clean R sessions, once for each requested S3 load order.
# Produces evidence, not a release verdict. No installations or automatic upgrades.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)!=3L) stop("Usage: Rscript --vanilla tools/validate_dependencies.R SOURCE OUT ORDER (sandwich-first or club-first)")
pkg <- normalizePath(args[[1]],mustWork=TRUE)
out <- args[[2]]; order <- match.arg(args[[3]],c("sandwich-first","club-first"))
dir.create(out,recursive=TRUE,showWarnings=FALSE)
if(!dir.exists(out)) stop("Cannot create output directory.")
source(file.path(pkg,"R","dependency-guards.R"))
# Do not load all Suggests before recording the S3 experiment.
if(any(c("sandwich","clubSandwich") %in% loadedNamespaces())) stop("Use a fresh Rscript --vanilla session for S3 load-order evidence.")
owner <- function() {
  if(!"sandwich" %in% loadedNamespaces()) return("sandwich_not_loaded")
  m <- tryCatch(utils::getS3method("bread","mlm",optional=TRUE,envir=asNamespace("sandwich")),error=function(e) NULL)
  if(is.null(m)) "unavailable" else environmentName(environment(m))
}
order_pkgs <- if(order=="sandwich-first") c("sandwich","clubSandwich") else c("clubSandwich","sandwich")
s3 <- do.call(rbind,lapply(order_pkgs,function(p) {
  before <- owner(); x <- .mf_dependency_probe(p); after <- owner()
  data.frame(order=order,requested=p,before=before,after=after,status=x$status,detail=x$detail)
}))
utils::write.csv(s3,file.path(out,paste0("s3-",order,".csv")),row.names=FALSE)
# Optional dependencies may be missing; the record must distinguish missing and load_error.
pkgs <- unique(c(.mf_dependency_packages,"Matrix","TMB","RcppEigen","sandwich","rstan","StanHeaders","cmdstanr"))
rows <- do.call(rbind,lapply(lapply(pkgs,.mf_dependency_probe),as.data.frame,stringsAsFactors=FALSE))
utils::write.csv(rows,file.path(out,paste0("dependencies-",order,".csv")),row.names=FALSE)
# Direct namespace references from the static inventory are candidates, not universal requirements.
syms <- utils::read.csv(file.path(pkg,"audit","dependency_namespace_calls_10D.csv"),stringsAsFactors=FALSE)
syms$runtime_export_verified <- vapply(seq_len(nrow(syms)),function(i) {
  ns <- syms$package[i]; sym <- syms$symbol[i]
  if(!ns %in% loadedNamespaces()) return("namespace_not_loaded")
  if(sym %in% getNamespaceExports(ns)) "exported" else "not_exported_review_route"
},character(1))
utils::write.csv(syms,file.path(out,paste0("namespace-symbols-",order,".csv")),row.names=FALSE)

abi <- list(status="unverified",detail="glmmTMB native checker not loadable or exported")
if(isTRUE(rows$usable[match("glmmTMB",rows$package)]) && "checkDepPackageVersion" %in% getNamespaceExports("glmmTMB")) {
  abi <- tryCatch({z <- glmmTMB::checkDepPackageVersion(warn=FALSE); list(status=if(isTRUE(z)) "match" else if(identical(z,FALSE)) "mismatch" else "unverified",detail=paste(z,collapse=" "))},error=function(e) list(status="unverified",detail=conditionMessage(e)))
}
utils::write.csv(as.data.frame(abi),file.path(out,paste0("abi-",order,".csv")),row.names=FALSE)
writeLines(c(capture.output(sessionInfo()),"A loadable namespace and matching TMB version do not certify Matrix ABI, Stan compilation, S3 semantics or numerical validity."),file.path(out,paste0("session-",order,".txt")))
print(s3); print(rows[,c("package","status","version")]); print(abi)
if(identical(abi$status,"mismatch")) stop("Confirmed glmmTMB/TMB mismatch. Repair and rerun in a clean R session.")
if(any(s3$status!="loadable")) stop("S3 investigation blocked by missing or unusable dependencies.")
if(any(!s3$after %in% c("sandwich","clubSandwich"))) stop("Unexpected S3 owner; review evidence before proceeding.")
cat("Preflight evidence written. Compare both orders and run numerical CR2 tests before approval.\n")
