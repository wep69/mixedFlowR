# Run only on a disposable working copy. This is not a release gate on its own.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[[1]] else ".", mustWork = TRUE)
need <- c("roxygen2","rmarkdown","knitr","pkgdown")
missing <- need[!vapply(need,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) stop("Install documentation dependencies: ",paste(missing,collapse=", "))
if(!rmarkdown::pandoc_available()) stop("Pandoc is required to compile the vignettes.")
setwd(pkg)
cat("Documentation tools and session\n")
print(vapply(need,function(n) as.character(utils::packageVersion(n)),character(1)))
print(sessionInfo())
# Call the shared script in this R process; commandArgs has the same package path.
source(file.path(pkg,"tools","regenerate_docs.R"),local=new.env())
for(f in list.files(file.path(pkg,"man"),pattern="[.]Rd$",full.names=TRUE)) tools::parse_Rd(f)
cat("Rd parse completed. Full source build is a separate local step.\n")
# pkgdown builds documentation only; it neither publishes nor promotes the version.
pkgdown::build_site(pkg = pkg, devel = FALSE)
expected <- sub("[.]Rmd$",".html",list.files(file.path(pkg,"vignettes"),pattern="[.]Rmd$"))
missing_articles <- expected[!file.exists(file.path(pkg,"docs","articles",expected))]
if(length(missing_articles)) stop("Missing site articles: ",paste(missing_articles,collapse=", "))
cat("All expected article paths exist. Review warnings, examples, citations and visual outputs manually.\n")
