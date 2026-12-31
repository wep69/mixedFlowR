args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[[1]] else ".", mustWork = TRUE)
if (!requireNamespace("roxygen2", quietly = TRUE)) stop("Install roxygen2 >= 8.1.0 first.")
if (utils::packageVersion("roxygen2") < "8.1.0") stop("roxygen2 >= 8.1.0 is required for the documented release workflow.")
# Work on a disposable local copy. Manually supplied Rd snapshots are not roxygen output.
# Preserve them in a temporary backup and remove only these known snapshot files so
# roxygen2 can recreate them rather than refuse to overwrite a non-generated file.
expected <- sort(sub("^export\\(([^)]+)\\)$", "\\1", grep("^export\\(", readLines(file.path(pkg,"NAMESPACE"),warn=FALSE),value=TRUE)))
rd <- list.files(file.path(pkg,"man"),pattern="[.]Rd$",full.names=TRUE)
snapshots <- rd[vapply(rd, function(f) any(grepl("^% Rd snapshot pending roxygen2 regeneration on local PC",readLines(f,n=1,warn=FALSE))), logical(1))]
backup <- tempfile("mixedflow-docs-backup-"); dir.create(backup)
if (length(snapshots)) {
  if (!all(file.copy(snapshots,backup))) stop("Could not back up the Rd snapshots.")
  if (any(unlink(snapshots) != 0L) || any(file.exists(snapshots))) stop("Could not remove the backed-up snapshots.")
}
tryCatch({
  roxygen2::roxygenise(pkg, roclets = c("rd", "namespace"))
  ns <- readLines(file.path(pkg,"NAMESPACE"),warn=FALSE)
  found <- sort(sub("^export\\(([^)]+)\\)$", "\\1",grep("^export\\(",ns,value=TRUE)))
  if (!identical(found,expected)) stop("Regenerated NAMESPACE changes public exports; review the diff.")
  missing <- expected[!file.exists(file.path(pkg,"man",paste0(expected,".Rd")))]
  if (length(missing)) stop("Missing regenerated Rd topics: ",paste(missing,collapse=", "))
  cat("Regenerated man/ and NAMESPACE; public exports preserved.\n")
},error=function(e) {
  if(length(snapshots)) file.copy(file.path(backup,basename(snapshots)),dirname(snapshots)[1L],overwrite=TRUE)
  stop("Regeneration failed; snapshot backups restored where possible. Discard or review the work copy. ",conditionMessage(e),call.=FALSE)
})
