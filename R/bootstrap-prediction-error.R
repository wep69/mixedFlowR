# Gaussian iid intercepts only: simulate the latent truth and response jointly.
.mf_boot_blup_values <- function(m) {
  r <- lme4::ranef(m,condVar=FALSE)
  d <- do.call(rbind,lapply(names(r),function(g) {
    x <- r[[g]]
    data.frame(grpvar=g,grp=rep(rownames(x),ncol(x)),term=rep(names(x),each=nrow(x)),condval=as.numeric(as.matrix(x)),stringsAsFactors=FALSE)
  }))
  .mf_boot_vector(d$condval,.mf_boot_keys(d,c("grpvar","grp","term")))
}

.mf_boot_blup_simulate <- function(m) {
  if(!.mf_iid_intercepts(m)) stop("BLUP error bootstrap requires iid Gaussian random intercepts.",call.=FALSE)
  groups <- lme4::getME(m,"flist"); v <- lme4::VarCorr(m)
  if(!setequal(names(groups),names(v))) stop("Grouping covariance keys differ.",call.=FALSE)
  sample <- .mf_sample(m)
  if(!isTRUE(sample$verified)||!is.numeric(sample$response)||!is.null(dim(sample$response))||any(!is.finite(sample$offset))) stop("Verified numeric response and analysis rows required.",call.=FALSE)
  mu <- as.numeric(lme4::getME(m,"X") %*% lme4::fixef(m))+sample$offset; truth <- list()
  for(g in names(groups)) {
    f <- groups[[g]]; lev <- levels(f); a <- stats::rnorm(length(lev),sd=sqrt(as.numeric(v[[g]][1L,1L])))
    mu <- mu+a[as.integer(f)]
    d <- data.frame(grpvar=g,grp=lev,term="(Intercept)",stringsAsFactors=FALSE)
    truth[[g]] <- .mf_boot_vector(a,.mf_boot_keys(d,c("grpvar","grp","term")))
  }
  truth <- do.call(c,unname(truth)); keys <- names(.mf_boot_blup_values(m))
  if(!setequal(names(truth),keys)) stop("Latent truth does not match fitted levels.",call.=FALSE)
  list(y=mu+stats::rnorm(length(mu),sd=stats::sigma(m)),truth=truth[keys])
}

.mf_boot_rewrap <- function(object,m) {
  if(!inherits(object,"mixedflow_fit")) stop("A wrapped fit with declared design is required.",call.=FALSE)
  object$model <- m
  object$audit$sample <- .mf_sample(m)
  # Refit checks verify the same rows, grouping and design matrices before use.
  object
}

.mf_boot_pair_decisions <- function(z,alpha) {
  a <- attr(z,"contrasts"); fam <- attr(z,"families")
  if(!nrow(a)||!nrow(fam)) stop("No factorial comparisons available.",call.=FALSE)
  # Family IDs are tied to explicit factor and conditioning levels; pair order may reverse.
  u <- as.character(a$level1); v <- as.character(a$level2)
  key <- data.frame(factor=a$factor,condition=fam$condition[match(a$family,fam$family)],
                    level1=pmin(u,v),level2=pmax(u,v),stringsAsFactors=FALSE)
  # Use family ID as well to disambiguate human-readable condition labels.
  key$family <- a$family
  value <- as.numeric(a$p.value<alpha)
  value[!is.finite(a$p.value)|fam$status[match(a$family,fam$family)]!="letters_returned"] <- NA_real_
  names <- .mf_boot_keys(key,c("factor","family","condition","level1","level2"))
  out <- .mf_boot_vector(value,names); out[order(names(out),method="radix")]
}

.mf_boot_stability_fn <- function(object,factors,adjust,alpha,ddf,test_scale,emm_args,level) {
  force(object); force(factors); force(adjust); force(alpha); force(ddf); force(test_scale); force(emm_args); force(level)
  function(m) {
    z <- mixed_cld(.mf_boot_rewrap(object,m),factors=factors,adjust=adjust,alpha=alpha,ddf=ddf,
                   test_scale=test_scale,scale="link",level=level,emm_args=emm_args,design_check="error")
    .mf_boot_pair_decisions(z,alpha)
  }
}

.mf_boot_stability_summary <- function(b) {
  v <- b$valid; f <- colMeans(b$t,na.rm=TRUE); f[v<b$min_required|!is.finite(b$t0)] <- NA_real_
  data.frame(parameter=names(b$t0),original.rejected=as.logical(b$t0),rejection.frequency=unname(f),
             agreement.frequency=unname(ifelse(b$t0==1,f,1-f)),
             monte.carlo.se=unname(sqrt(f*(1-f)/v)),valid.replicates=unname(v),failed.replicates=unname(b$failed),row.names=NULL)
}

# Compare exact reports from the same fit, not arbitrary precomputed tables.
.mf_forest_boot <- function(object,report,extract,B,level,seed,min_valid,design_check) {
  ctx <- .mf_boot_context(object,design_check)
  fn <- function(m) {x<-extract(report(m)); x[order(names(x),method="radix")]}
  c(list(B=B,level=level,seed=seed,scope="pointwise percentile; identical fitted report and estimand"),.mf_boot_run(ctx,fn,B,level,seed,min_valid))
}

.mf_forest_add_boot <- function(d,keys,b,method,keep=TRUE,subset=FALSE) {
  if(anyNA(keys)||anyDuplicated(keys)||!all(keys %in% names(b$t0))||(!subset&&!setequal(keys,names(b$t0)))) stop("Analytic and bootstrap keys differ.",call.=FALSE)
  idx<-match(keys,names(b$t0)); v<-unname(b$t0[idx])
  if(!all(is.finite(v))||!isTRUE(all.equal(v,unname(d$estimate),tolerance=1e-8))) stop("Analytic and bootstrap estimands differ.",call.=FALSE)
  q<-d; q$lower<-b$confint[idx,1L]; q$upper<-b$confint[idx,2L]; q$method<-method
  q$valid.replicates<-unname(b$valid[idx]); q$failed.replicates<-unname(b$failed[idx]); d$valid.replicates<-d$failed.replicates<-NA_integer_
  if(keep) rbind(d,q) else q
}
