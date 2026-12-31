# Run in a fresh process after installation, not via pkgload.
library(mixedFlowR)
stopifnot(requireNamespace("lme4",quietly=TRUE),requireNamespace("withr",quietly=TRUE))
m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
set.seed(781); old <- .Random.seed; kind <- RNGkind()
a <- suppressWarnings(mixed_boot(m,B=24,seed=12))
b <- suppressWarnings(mixed_boot(m,B=24,seed=12,parallel="snow",ncpus=2))
stopifnot(identical(old,.Random.seed),identical(kind,RNGkind()),isTRUE(all.equal(a$t,b$t,tolerance=1e-10)),identical(a$ledger$status,b$ledger$status),any(is.finite(a$t)),identical(a$valid,b$valid))
print(list(serial=a$execution,parallel=b$execution,valid=a$valid,rates=b$rates))
