# A loadable namespace is not proof of binary or numerical compatibility.
.mf_dependency_packages <- c("lme4", "reformulas", "nlme", "glmmTMB", "robustlmm",
  "confintROB", "clubSandwich", "lmerTest", "car", "pbkrtest",
  "RLRsim", "emmeans", "multcomp", "multcompView", "gamlss",
  "gamlss.dist", "brms", "posterior", "bayesplot", "loo",
  "DHARMa", "performance", "influence.ME", "SpATS", "sommer",
  "enhancer", "boot", "MASS", "testthat", "knitr",
  "rmarkdown", "roxygen2", "rcmdcheck", "pkgload", "pkgdown",
  "flextable", "officer", "openxlsx", "withr", "vdiffr",
  "svglite")
.mf_dependency_minimum <- c(lme4="2.0-1", testthat="3.2.0", roxygen2="8.1.0", withr="2.5.0")

.mf_minimum <- function(pkg) {
  if (pkg %in% names(.mf_dependency_minimum)) unname(.mf_dependency_minimum[[pkg]]) else NULL
}

# Capture the actual namespace error rather than misclassifying all failures as missing.
.mf_dependency_probe <- function(pkg, minimum=.mf_minimum(pkg),
                                 loader=loadNamespace, quiet=TRUE) {
  path <- tryCatch(find.package(pkg,quiet=TRUE),error=function(e) character())
  present <- length(path)>0L || pkg %in% loadedNamespaces()
  disk_version <- if (length(path)) tryCatch(as.character(utils::packageVersion(pkg)),error=function(e) NA_character_) else NA_character_
  notes <- character()
  err <- NULL
  ns <- tryCatch(withCallingHandlers(loader(pkg),
    warning=function(w) {notes <<- c(notes,conditionMessage(w)); if(quiet) invokeRestart("muffleWarning")},
    message=function(m) {notes <<- c(notes,conditionMessage(m)); if(quiet) invokeRestart("muffleMessage")}),
    error=function(e) {err <<- conditionMessage(e); NULL})
  version <- if(is.null(ns)) NA_character_ else tryCatch(as.character(getNamespaceVersion(ns)),error=function(e) NA_character_)
  status <- if(is.null(ns)) {if(present) "load_error" else "missing"} else if(is.na(version)) "version_unverified" else if(!is.null(minimum) && utils::compareVersion(version,minimum)<0L) "version_too_old" else "loadable"
  list(package=pkg,present=present,installed=!is.null(ns),version=version,
       disk_version=disk_version,minimum=if(is.null(minimum)) NA_character_ else minimum,
       status=status,usable=identical(status,"loadable"),
       detail=paste(c(err,notes),collapse=" | "))
}

.mf_dependency_stop <- function(x, feature=NULL) {
  what <- if(is.null(feature)) "this feature" else feature
  instruction <- switch(x$status, missing="Install it and retry.",
    load_error="Repair the installation and its dependencies, then restart R.",
    version_too_old=paste0("Required version >= ",x$minimum,"; loaded version ",x$version,". Update and restart R."),
    "Verify the installed and loaded namespace versions in a fresh R session.")
  msg <- paste0("Package '",x$package,"' is required for ",what,". Status: ",x$status,". ",instruction,
    if(nzchar(x$detail)) paste0(" Original diagnostic: ",x$detail) else "", " No alternative model was fitted.")
  stop(structure(list(message=msg,call=NULL,package=x$package,feature=what,status=x$status,
    diagnostic=x$detail),class=c("mixedflow_dependency_error","error","condition")))
}
