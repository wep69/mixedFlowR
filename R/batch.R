# Batch helpers isolate errors at each stage and preserve the declared hypothesis grid.
.mf_batch_args <- function(x,allowed=NULL,label="arguments") {
  if(!is.list(x) || (length(x) && (is.null(names(x)) || anyNA(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x)) || (!is.null(allowed) && !all(names(x)%in%allowed)))))
    stop("Invalid named ",label,".",call.=FALSE)
  x
}

.mf_batch_stage <- function(fun) {
  w<-character()
  value<-tryCatch(withCallingHandlers(fun(),warning=function(cnd) {w<<-c(w,conditionMessage(cnd)); invokeRestart("muffleWarning")}),error=function(cnd) cnd)
  list(value=if(inherits(value,"error")) NULL else value,error=if(inherits(value,"error")) conditionMessage(value) else NA_character_,warnings=unique(w))
}

.mf_batch_p <- function(a,terms) {
  if(!is.data.frame(a)||anyDuplicated(rownames(a))) stop("Ambiguous omnibus term keys.",call.=FALSE)
  pcol<-intersect(c("Pr(>F)","Pr(>Chisq)","Pr(>Chi)","p-value","p.value"),names(a))
  if(length(pcol)!=1L||!is.numeric(a[[pcol]])) stop("Unique raw omnibus P column unavailable.",call.=FALSE)
  p<-a[[pcol]][match(terms,rownames(a))]
  p[!is.finite(p)|p<0|p>1]<-NA_real_
  p
}

.mf_batch_pool <- function(z,adjust,scope,alpha) {
  z$family<-if(scope=="global") rep("all_declared_response_terms",nrow(z)) else paste0("term:",z$term)
  z$p_across<-NA_real_; z$family_n<-integer(nrow(z)); z$family_valid<-integer(nrow(z)); z$decision<-rep("withheld",nrow(z))
  for(f in unique(z$family)) {
    i<-which(z$family==f); p<-z$p_raw[i]; valid<-is.finite(p)&p>=0&p<=1
    z$family_n[i]<-length(i); z$family_valid[i]<-sum(valid)
    if(all(valid)) {
      z$p_across[i]<-.mf_pool_p(p,adjust)
      z$decision[i]<-ifelse(z$p_across[i]<=alpha,"reject","not_reject")
    }
  }
  z$adjust_across<-adjust; z$alpha_across<-alpha
  z
}

.mf_batch_one <- function(task,data,design,terms,factors,allow_unknown,allow_singular) {
  withr::with_seed(1L,{
    assign(".Random.seed",task$stream,envir=.GlobalEnv)
    f<-task$formula
    fit<-.mf_batch_stage(function() do.call(mixed_fit,c(list(formula=f,data=data,design=design,design_action="error"),task$fit)))
    model<-fit$value; diag<-anova<-cld<-fixed<-NULL
    err<-c(fit=fit$error,diagnostics=NA_character_,inference=NA_character_,anova=NA_character_,factorial=NA_character_,fixed=NA_character_)
    warns<-list(fit=fit$warnings)
    conv<-singular<-NA; status<-"fit_failed"; n<-NA_integer_; eng<-NA_character_; design_status<-"unverified"; ids<-NULL
    if(!is.null(model)) {
      eng<-model$engine; n<-model$audit$n_used; ids<-model$audit$observation_rows
      d<-.mf_batch_stage(function() mixed_diagnose(model)); diag<-d$value; err["diagnostics"]<-d$error; warns$diagnostics<-d$warnings
      if(!is.null(diag)) {conv<-diag$converged; singular<-diag$singular}
      guard<-.mf_batch_stage(function() {
        if(is.null(diag)) stop("Diagnostics unavailable.")
        if(identical(conv,FALSE)||(!isTRUE(conv)&&!allow_unknown)) stop("Convergence failed or unverified.")
        if(isTRUE(singular)&&!allow_singular) stop("Singular fit; inference withheld.")
        .mf_inference_design(model,"error")
      })
      err["inference"]<-guard$error; warns$inference<-guard$warnings
      status<-"inference_withheld"
      if(is.na(guard$error)) {
        design_status<-guard$value
        a<-.mf_batch_stage(function() do.call(mixed_anova,c(list(object=model,design_check="error"),task$anova)))
        anova<-a$value; err["anova"]<-a$error; warns$anova<-a$warnings
        if(!is.null(factors)) {
          l<-.mf_batch_stage(function() do.call(mixed_cld,c(list(object=model,factors=factors,design_check="error"),task$cld)))
          cld<-l$value; err["factorial"]<-l$error; warns$factorial<-l$warnings
        }
        q<-.mf_batch_stage(function() .mf_fixed_report(model,ddf=if(task$fixed_ddf=="auto") {if(inherits(.mf_model(model),"lmerMod")) "Satterthwaite" else "backend"} else task$fixed_ddf,ci="wald",scale="link",level=task$level,design_check="error"))
        fixed<-q$value; err["fixed"]<-q$error; warns$fixed<-q$warnings
        if(!is.null(cld) && any(attr(cld,"families")$status!="letters_returned")) err["factorial"]<-"At least one family withheld; inspect family ledger."
        status<-if(any(!is.na(err))) "partial" else "completed"
      }
    }
    raw<-rep(NA_real_,length(terms)); method<-hypothesis<-NA_character_
    if(!is.null(anova)) {
      p<-.mf_batch_stage(function() .mf_batch_p(anova,terms)); if(is.na(p$error)) raw<-p$value else {err["anova"]<-p$error; status<-"partial"}
      info<-attr(anova,"inference"); method<-info$method; hypothesis<-info$hypothesis
    }
    if(anyNA(raw)&&status=="completed") {status<-"partial"; err["anova"]<-"At least one declared term has no valid P value."}
    ledger<-data.frame(response=task$response,status=status,engine=eng,n_input=nrow(data),n_used=n,converged=conv,singular=singular,design_status=design_status,errors=paste(paste(names(err)[!is.na(err)],err[!is.na(err)],sep="="),collapse="; "),warnings=paste(unique(unlist(warns,use.names=FALSE)),collapse="; "),stringsAsFactors=FALSE)
    ledger$n_omitted<-if(is.na(n)) NA_integer_ else nrow(data)-n
    tests<-data.frame(response=task$response,term=terms,p_raw=raw,method=method,hypothesis=hypothesis,stringsAsFactors=FALSE)
    list(model=model,diagnostics=diag,anova=anova,factorial=cld,fixed=fixed,ledger=ledger,tests=tests,ids=ids,stage_errors=err,stage_warnings=warns)
  },.rng_kind="L'Ecuyer-CMRG",.rng_normal_kind="Inversion",.rng_sample_kind="Rejection")
}

# Preserve the full hypothesis grid even if an unexpected per-response error escapes a stage.
.mf_batch_safe_one <- function(task,data,design,terms,factors,allow_unknown,allow_singular) {
  tryCatch(.mf_batch_one(task,data,design,terms,factors,allow_unknown,allow_singular),error=function(e) {
    msg<-conditionMessage(e)
    list(model=NULL,diagnostics=NULL,anova=NULL,factorial=NULL,fixed=NULL,
      ledger=data.frame(response=task$response,status="unexpected_failure",engine=NA_character_,n_input=nrow(data),n_used=NA_integer_,converged=NA,singular=NA,design_status="unverified",errors=msg,warnings="",n_omitted=NA_integer_,stringsAsFactors=FALSE),
      tests=data.frame(response=task$response,term=terms,p_raw=NA_real_,method=NA_character_,hypothesis=NA_character_,stringsAsFactors=FALSE),ids=NULL,stage_errors=c(unexpected=msg),stage_warnings=list())
  })
}

#' Fit an audited batch of mixed-model responses
#' @param data Common data frame with unique observation row names.
#' @param responses Distinct response column names, in declared order.
#' @param formula Two-sided template formula with a single-symbol response. Only the left side is replaced.
#' @param design Common explicit design declaration accepted by [mixed_fit()].
#' @param terms Prespecified exact omnibus term labels, excluding the intercept.
#' @param factors Optional ordered factors for within-response letters (one to three).
#' @param fit_args Named common arguments to [mixed_fit()].
#' @param anova_args Named common explicit omnibus arguments to [mixed_anova()]; backend-native method is excluded.
#' @param cld_args Named common arguments to [mixed_cld()] in factorial mode.
#' @param response_args Named response-specific lists containing optional fit, anova, cld and fixed_ddf overrides. The formula and design cannot be overridden.
#' @param fixed_ddf Fixed coefficient inference method, or auto (Satterthwaite for lmer; backend otherwise).
#' @param adjust_across Across-response adjustment (BY, BH, Holm or Bonferroni).
#' @param family_scope Global response-by-term pool or a separate response pool per term.
#' @param alpha Across-response significance threshold.
#' @param level Pointwise fixed coefficient confidence level.
#' @param allow_unknown,allow_singular Explicit opt-ins for inference with unknown convergence or singular fits. Failed convergence is always blocked.
#' @param parallel Serial or installed-package PSOCK mode (explicit lme4 engine only).
#' @param ncpus Worker count.
#' @param seed Random seed, with distinct streams per response.
#' @return A mixedflow_batch list with all attempted responses, native objects, stage diagnostics, and a complete hypothesis ledger. Incomplete families have no adjusted decisions.
#' @export
#' @examples
#' # Example 1: global BY family with within-response letters (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE) &&
#'     requireNamespace("multcompView", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(91)
#'   d1 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d1$wp <- interaction(d1$block, d1$A)
#'   d1$plot <- interaction(d1$wp, d1$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d1$wp), 0, 0.8)
#'   d1$y <- 10 + as.integer(d1$A) + 0.4 * as.integer(d1$B) +
#'     be[d1$block] + we[d1$wp] + rnorm(nrow(d1), 0, 0.3)
#'   d1$z <- 20 - 0.5 * as.integer(d1$A) + 0.8 * as.integer(d1$B) +
#'     1.5 * be[d1$block] + 1.2 * we[d1$wp] + rnorm(nrow(d1), 0, 0.4)
#'   des1 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b1 <- mixed_batch(d1, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des1,
#'     terms = c("A", "B", "A:B"), factors = c("A", "B"),
#'     fit_args = list(engine = "lme4"), seed = 91)
#'   b1$ledger; b1$tests
#' }
#' # Example 2: BH adjustment in separate families by term (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(92)
#'   d2 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d2$wp <- interaction(d2$block, d2$A)
#'   d2$plot <- interaction(d2$wp, d2$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d2$wp), 0, 0.8)
#'   d2$y <- 10 + as.integer(d2$A) + 0.4 * as.integer(d2$B) +
#'     be[d2$block] + we[d2$wp] + rnorm(nrow(d2), 0, 0.3)
#'   d2$z <- 20 - 0.5 * as.integer(d2$A) + 0.8 * as.integer(d2$B) +
#'     1.5 * be[d2$block] + 1.2 * we[d2$wp] + rnorm(nrow(d2), 0, 0.4)
#'   des2 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b2 <- mixed_batch(d2, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des2,
#'     terms = c("A", "B"), adjust_across = "BH", family_scope = "term",
#'     fit_args = list(engine = "lme4"), seed = 92)
#'   b2$tests
#' }
#' # Example 3: global Holm control at alpha = 0.01 (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(93)
#'   d3 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d3$wp <- interaction(d3$block, d3$A)
#'   d3$plot <- interaction(d3$wp, d3$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d3$wp), 0, 0.8)
#'   d3$y <- 10 + as.integer(d3$A) + 0.4 * as.integer(d3$B) +
#'     be[d3$block] + we[d3$wp] + rnorm(nrow(d3), 0, 0.3)
#'   d3$z <- 20 - 0.5 * as.integer(d3$A) + 0.8 * as.integer(d3$B) +
#'     1.5 * be[d3$block] + 1.2 * we[d3$wp] + rnorm(nrow(d3), 0, 0.4)
#'   des3 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b3 <- mixed_batch(d3, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des3,
#'     terms = c("A", "B", "A:B"), adjust_across = "holm", alpha = 0.01,
#'     fit_args = list(engine = "lme4"), seed = 93)
#'   b3$tests
#' }
#' @references
#' Benjamini, Y. and Hochberg, Y. (1995). Controlling the false
#' discovery rate: a practical and powerful approach to multiple
#' testing. *Journal of the Royal Statistical Society, Series B*,
#' 57(1), 289--300. \doi{10.1111/j.2517-6161.1995.tb02031.x}
#'
#' Benjamini, Y. and Yekutieli, D. (2001). The control of the false
#' discovery rate in multiple testing under dependency. *Annals of
#' Statistics*, 29(4), 1165--1188. \doi{10.1214/aos/1013699998}
#'
#' Holm, S. (1979). A simple sequentially rejective multiple test
#' procedure. *Scandinavian Journal of Statistics*, 6(2), 65--70.
#' \doi{10.2307/4615733}
mixed_batch <- function(data,responses,formula,design,terms,factors=NULL,fit_args=list(),anova_args=list(ddf="Satterthwaite",type=3),cld_args=list(),response_args=list(),fixed_ddf="auto",adjust_across=c("BY","BH","holm","bonferroni"),family_scope=c("global","term"),alpha=.05,level=.95,allow_unknown=FALSE,allow_singular=FALSE,parallel=c("no","snow"),ncpus=1L,seed=123L) {
  adjust_across<-match.arg(adjust_across); family_scope<-match.arg(family_scope); parallel<-match.arg(parallel)
  .mf_probability_level(alpha); .mf_probability_level(level); .mf_need("withr","reproducible response streams")
  if(!is.data.frame(data)||!nrow(data)||anyDuplicated(names(data))||anyDuplicated(rownames(data))) stop("Unique data columns and observation IDs required.",call.=FALSE)
  valid_names<-function(x) is.character(x)&&length(x)>0L&&!anyNA(x)&&all(nzchar(x))&&!anyDuplicated(x)
  if(!valid_names(responses)||!all(responses%in%names(data))) stop("Declare distinct existing response columns.",call.=FALSE)
  if(!valid_names(terms)||any(terms%in%c("(Intercept)","Intercept"))) stop("Declare exact non-intercept omnibus terms.",call.=FALSE)
  if(!inherits(formula,"formula")||length(formula)!=3L||!is.symbol(formula[[2L]])||"."%in%all.vars(formula[[3L]])||length(intersect(responses,all.vars(formula[[3L]])))) stop("Use an explicit two-sided formula with no response columns on the right and no dot expansion.",call.=FALSE)
  if(!is.null(factors)&&(!valid_names(factors)||length(factors)>3L||!all(factors%in%names(data)))) stop("Declare one to three existing factors.",call.=FALSE)
  if(!is.list(design)||is.null(design$randomization)||!length(design$randomization)) stop("Explicit randomization units are required for batch inference.",call.=FALSE)
  for(flag in list(allow_unknown,allow_singular)) if(!is.logical(flag)||length(flag)!=1L||is.na(flag)) stop("Invalid inference opt-in.",call.=FALSE)
  fit_allowed<-setdiff(names(formals(mixed_fit)),c("formula","data","design","design_action","..."))
  anova_allowed<-c("ddf","type"); cld_allowed<-c("adjust","alpha","ddf","scale","test_scale","level","emm_args")
  .mf_batch_args(fit_args,fit_allowed,"fit arguments"); .mf_batch_args(anova_args,anova_allowed,"ANOVA arguments"); .mf_batch_args(cld_args,cld_allowed,"CLD arguments"); .mf_batch_args(response_args,responses,"response overrides")
  streams<-.mf_boot_streams(length(responses),.mf_boot_integer(seed,"seed",0L)); ncpus<-.mf_boot_integer(ncpus,"ncpus",1L)
  tasks<-lapply(seq_along(responses),function(i) {
    r<-responses[i]; over<-response_args[[r]]; if(is.null(over)) over<-list()
    .mf_batch_args(over,c("fit","anova","cld","fixed_ddf"),"response override")
    merge<-function(base,extra,allowed) {if(is.null(extra)) return(base); .mf_batch_args(extra,allowed); utils::modifyList(base,extra,keep.null=TRUE)}
    if(length(intersect(names(over$fit),c("random","correlation","weights","ziformula","dispformula")))) stop("Response overrides cannot change random/covariance/weight or submodel specifications.",call.=FALSE)
    fit<-merge(fit_args,over$fit,fit_allowed); a<-merge(anova_args,over$anova,anova_allowed); cld<-merge(cld_args,over$cld,cld_allowed)
    if(length(a$ddf)!=1L||is.na(a$ddf)||a$ddf=="backend") stop("An explicit standardized omnibus method is required for every response.",call.=FALSE)
    # Native nlme has no generic Type II/III argument.
    if(a$ddf%in%c("nlme-marginal","nlme-sequential")&&!is.null(a$type)) stop("Set type=NULL for native nlme tests.",call.=FALSE)
    a<-a[!vapply(a,is.null,logical(1))]
    f<-formula; f[[2L]]<-as.name(r)
    fd<-if(is.null(over$fixed_ddf)) fixed_ddf else over$fixed_ddf
    if(!is.character(fd)||length(fd)!=1L||is.na(fd)) stop("Invalid fixed_ddf.",call.=FALSE)
    list(response=r,formula=f,fit=fit,anova=a,cld=cld,fixed_ddf=fd,level=level,stream=streams[[i]])
  })
  # Same scientific specification, different distribution/engine only by explicit overrides.
  if(parallel=="snow") {
    if(ncpus>length(tasks)||!all(vapply(tasks,function(t) identical(t$fit$engine,"lme4"),logical(1)))) stop("PSOCK requires explicit lme4 for every response and at most one worker per response.",call.=FALSE)
    path<-getNamespaceInfo(asNamespace("mixedFlowR"),"path")
    if(!file.exists(file.path(path,"Meta","package.rds"))) stop("Install mixedFlowR before PSOCK execution.",call.=FALSE)
    cl<-parallel::makePSOCKcluster(ncpus); on.exit(parallel::stopCluster(cl),add=TRUE)
    candidates<-c("Matrix","Rcpp","reformulas","emmeans","lmerTest","pbkrtest","multcompView","car","mvtnorm","estimability")
    pkgs<-unique(c("mixedFlowR","lme4","withr",candidates[vapply(candidates,function(k) length(find.package(k,quiet=TRUE))>0L,logical(1))]))
    expected<-vapply(pkgs,function(k) as.character(utils::packageVersion(k)),character(1))
    versions<-parallel::clusterCall(cl,function(libs,pkgs){.libPaths(libs); vapply(pkgs,function(k) as.character(utils::packageVersion(k)),character(1))},.libPaths(),pkgs)
    if(!all(vapply(versions,identical,logical(1),expected))) stop("PSOCK worker package versions differ.",call.=FALSE)
    results<-parallel::parLapply(cl,tasks,.mf_batch_safe_one,data=data,design=design,terms=terms,factors=factors,allow_unknown=allow_unknown,allow_singular=allow_singular)
  } else results<-lapply(tasks,.mf_batch_safe_one,data=data,design=design,terms=terms,factors=factors,allow_unknown=allow_unknown,allow_singular=allow_singular)
  names(results)<-responses
  ledger<-do.call(rbind,lapply(results,`[[`,"ledger")); rownames(ledger)<-NULL
  tests<-.mf_batch_pool(do.call(rbind,lapply(results,`[[`,"tests")),adjust_across,family_scope,alpha); rownames(tests)<-NULL
  structure(list(results=results,ledger=ledger,tests=tests,responses=responses,terms=terms,factors=factors,design=design,formula=formula,adjust_across=adjust_across,family_scope=family_scope,alpha=alpha,level=level,seed=seed,execution=parallel,allow_unknown=allow_unknown,allow_singular=allow_singular),class="mixedflow_batch")
}

#' Consolidate audited batch results
#' @param object A [mixed_batch()] result.
#' @param component Across-response hypotheses, response ledger, factorial means/letters, or fixed coefficients.
#' @param layout Long or wide factorial table; other components use long layout.
#' @param format Return a data frame or export an Excel workbook.
#' @param file Output .xlsx path for Excel.
#' @param overwrite Explicit permission to replace an existing file.
#' @param language Portuguese or English notes.
#' @return A data frame or workbook path. Failed response IDs remain in the ledger and workbook index.
#' @export
#' @examples
#' # Example 1: across-response hypothesis table (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(94)
#'   d1 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d1$wp <- interaction(d1$block, d1$A)
#'   d1$plot <- interaction(d1$wp, d1$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d1$wp), 0, 0.8)
#'   d1$y <- 10 + as.integer(d1$A) + 0.4 * as.integer(d1$B) +
#'     be[d1$block] + we[d1$wp] + rnorm(nrow(d1), 0, 0.3)
#'   d1$z <- 20 - 0.5 * as.integer(d1$A) + 0.8 * as.integer(d1$B) +
#'     1.5 * be[d1$block] + 1.2 * we[d1$wp] + rnorm(nrow(d1), 0, 0.4)
#'   des1 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b1 <- mixed_batch(d1, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des1,
#'     terms = c("A", "B", "A:B"),
#'     fit_args = list(engine = "lme4"), seed = 94)
#'   mixed_batch_table(b1, "tests")
#' }
#' # Example 2: wide factorial means and letters (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("emmeans", quietly = TRUE) &&
#'     requireNamespace("multcompView", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(95)
#'   d2 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d2$wp <- interaction(d2$block, d2$A)
#'   d2$plot <- interaction(d2$wp, d2$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d2$wp), 0, 0.8)
#'   d2$y <- 10 + as.integer(d2$A) + 0.4 * as.integer(d2$B) +
#'     be[d2$block] + we[d2$wp] + rnorm(nrow(d2), 0, 0.3)
#'   d2$z <- 20 - 0.5 * as.integer(d2$A) + 0.8 * as.integer(d2$B) +
#'     1.5 * be[d2$block] + 1.2 * we[d2$wp] + rnorm(nrow(d2), 0, 0.4)
#'   des2 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b2 <- mixed_batch(d2, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des2,
#'     terms = c("A", "B"), factors = c("A", "B"),
#'     fit_args = list(engine = "lme4"), seed = 95)
#'   mixed_batch_table(b2, "factorial", layout = "wide")
#' }
#' # Example 3: fixed coefficients with English notes (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(96)
#'   d3 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d3$wp <- interaction(d3$block, d3$A)
#'   d3$plot <- interaction(d3$wp, d3$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d3$wp), 0, 0.8)
#'   d3$y <- 10 + as.integer(d3$A) + 0.4 * as.integer(d3$B) +
#'     be[d3$block] + we[d3$wp] + rnorm(nrow(d3), 0, 0.3)
#'   d3$z <- 20 - 0.5 * as.integer(d3$A) + 0.8 * as.integer(d3$B) +
#'     1.5 * be[d3$block] + 1.2 * we[d3$wp] + rnorm(nrow(d3), 0, 0.4)
#'   des3 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b3 <- mixed_batch(d3, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des3,
#'     terms = c("A", "B"), adjust_across = "BH",
#'     fit_args = list(engine = "lme4"), seed = 96)
#'   mixed_batch_table(b3, "fixed", language = "en")
#' }
#' @references
#' Benjamini, Y. and Hochberg, Y. (1995). Controlling the false
#' discovery rate: a practical and powerful approach to multiple
#' testing. *Journal of the Royal Statistical Society, Series B*,
#' 57(1), 289--300. \doi{10.1111/j.2517-6161.1995.tb02031.x}
#'
#' Benjamini, Y. and Yekutieli, D. (2001). The control of the false
#' discovery rate in multiple testing under dependency. *Annals of
#' Statistics*, 29(4), 1165--1188. \doi{10.1214/aos/1013699998}
mixed_batch_table <- function(object,component=c("tests","ledger","factorial","fixed"),layout=c("long","wide"),format=c("data.frame","excel"),file=NULL,overwrite=FALSE,language=c("pt","en")) {
  if(!inherits(object,"mixedflow_batch")) stop("A mixedflow_batch object is required.",call.=FALSE)
  component<-match.arg(component); layout<-match.arg(layout); format<-match.arg(format); language<-match.arg(language)
  if(layout=="wide"&&component!="factorial") stop("Wide layout requires factorial means.",call.=FALSE)
  pt<-language=="pt"
  src<-lapply(object$results,function(r) {
    if(component=="factorial") r$factorial else if(component=="fixed") r$fixed else if(component=="tests") r$tests else r$ledger
  })
  ok<-!vapply(src,is.null,logical(1))
  if(component=="tests") z<-object$tests else if(component=="ledger") z<-object$ledger else if(!any(ok)) {
    z<-data.frame(response=object$responses,status="component_unavailable",stringsAsFactors=FALSE)
  } else if(component=="factorial") {
    z<-.mf_publication_combine(src[ok],layout,language)
  } else {
    z<-do.call(rbind,lapply(names(src)[ok],function(nm) {a<-src[[nm]]; a$response<-nm; a[,c("response",setdiff(names(a),"response")),drop=FALSE]}))
  }
  rownames(z)<-NULL
  attr(z,"batch_ledger")<-object$ledger
  attr(z,"missing_responses")<-names(src)[!ok]
  attr(z,"hypothesis_ledger")<-object$tests
  note<-c(if(pt) "Fam\u00edlias de testes entre respostas s\u00e3o distintas das compara\u00e7\u00f5es e letras dentro de cada resposta. Fam\u00edlias incompletas n\u00e3o recebem decis\u00e3o ajustada." else "Across-response test families are separate from within-response comparisons and letters. Incomplete families have no adjusted decisions.",paste("Across-response:",object$adjust_across,object$family_scope,"alpha =",object$alpha),if(pt) "Respostas com falha permanecem no registro; IC pontuais e escalas podem diferir entre respostas." else "Failed responses remain in the ledger; pointwise CIs and scales may differ across responses.")
  if(component%in%c("factorial","fixed")&&any(!ok)) note<-c(note,paste(if(pt) "Componente indispon\u00edvel" else "Component unavailable",paste(names(src)[!ok],collapse=", ")))
  attr(z,"interpretation")<-note
  if(format=="data.frame") return(z)
  # Use existing workbook writer, with indexed sheets for every attempted response.
  for(nm in names(src)) {
    if(is.null(src[[nm]])) src[[nm]]<-object$results[[nm]]$ledger
    if(component=="tests") src[[nm]]<-object$tests[object$tests$response==nm,,drop=FALSE]
  }
  attr(z,"source_tables")<-src; attr(z,"full_table")<-object$ledger
  .mf_table_file(z,"excel",file,overwrite,3,"mixedFlowR batch",note)
}

#' Plot batch inference without recomputing tests
#' @param object A [mixed_batch()] result.
#' @param type Adjusted omnibus significance map or fixed-coefficient forest plot.
#' @param language Portuguese or English labels.
#' @param file Optional output path (PDF, SVG, PNG or TIFF).
#' @param width,height Output dimensions.
#' @param units Size units, as in [mixed_plot()].
#' @param dpi Raster resolution.
#' @return A ggplot object. Forest panels have independent horizontal scales because response units can differ.
#' @export
#' @examples
#' # Example 1: adjusted significance map (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(97)
#'   d1 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d1$wp <- interaction(d1$block, d1$A)
#'   d1$plot <- interaction(d1$wp, d1$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d1$wp), 0, 0.8)
#'   d1$y <- 10 + as.integer(d1$A) + 0.4 * as.integer(d1$B) +
#'     be[d1$block] + we[d1$wp] + rnorm(nrow(d1), 0, 0.3)
#'   d1$z <- 20 - 0.5 * as.integer(d1$A) + 0.8 * as.integer(d1$B) +
#'     1.5 * be[d1$block] + 1.2 * we[d1$wp] + rnorm(nrow(d1), 0, 0.4)
#'   des1 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b1 <- mixed_batch(d1, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des1,
#'     terms = c("A", "B", "A:B"),
#'     fit_args = list(engine = "lme4"), seed = 97)
#'   mixed_batch_plot(b1, "significance")
#' }
#' # Example 2: fixed-coefficient forest panels in English (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(98)
#'   d2 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d2$wp <- interaction(d2$block, d2$A)
#'   d2$plot <- interaction(d2$wp, d2$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d2$wp), 0, 0.8)
#'   d2$y <- 10 + as.integer(d2$A) + 0.4 * as.integer(d2$B) +
#'     be[d2$block] + we[d2$wp] + rnorm(nrow(d2), 0, 0.3)
#'   d2$z <- 20 - 0.5 * as.integer(d2$A) + 0.8 * as.integer(d2$B) +
#'     1.5 * be[d2$block] + 1.2 * we[d2$wp] + rnorm(nrow(d2), 0, 0.4)
#'   des2 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b2 <- mixed_batch(d2, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des2,
#'     terms = c("A", "B"), adjust_across = "BH",
#'     fit_args = list(engine = "lme4"), seed = 98)
#'   mixed_batch_plot(b2, "forest", language = "en")
#' }
#' # Example 3: significance map exported to PDF (own data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("lmerTest", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(99)
#'   d3 <- expand.grid(block = factor(1:8), A = factor(c("a", "b")),
#'                     B = factor(1:2))
#'   d3$wp <- interaction(d3$block, d3$A)
#'   d3$plot <- interaction(d3$wp, d3$B)
#'   be <- rnorm(8, 0, 1); we <- rnorm(nlevels(d3$wp), 0, 0.8)
#'   d3$y <- 10 + as.integer(d3$A) + 0.4 * as.integer(d3$B) +
#'     be[d3$block] + we[d3$wp] + rnorm(nrow(d3), 0, 0.3)
#'   d3$z <- 20 - 0.5 * as.integer(d3$A) + 0.8 * as.integer(d3$B) +
#'     1.5 * be[d3$block] + 1.2 * we[d3$wp] + rnorm(nrow(d3), 0, 0.4)
#'   des3 <- list(block = "block", whole = "A", sub = "B",
#'     randomization = list(A = "wp", B = "plot"),
#'     unit_strata = list(block = "block", whole = "wp"))
#'   b3 <- mixed_batch(d3, c("y", "z"),
#'     y ~ A * B + (1 | block) + (1 | wp), des3,
#'     terms = c("A", "B"), adjust_across = "holm",
#'     fit_args = list(engine = "lme4"), seed = 99)
#'   f3 <- tempfile(fileext = ".pdf")
#'   mixed_batch_plot(b3, "significance", file = f3)
#'   file.exists(f3)
#' }
#' @references
#' Benjamini, Y. and Yekutieli, D. (2001). The control of the false
#' discovery rate in multiple testing under dependency. *Annals of
#' Statistics*, 29(4), 1165--1188. \doi{10.1214/aos/1013699998}
#'
#' Okabe, M. and Ito, K. (2008). Color Universal Design (CUD): How to
#' make figures and presentations that are friendly to colorblind
#' people. JFLY Data Depository.
mixed_batch_plot <- function(object,type=c("significance","forest"),language=c("pt","en"),file=NULL,width=18,height=16,units="cm",dpi=600) {
  if(!inherits(object,"mixedflow_batch")) stop("A mixedflow_batch object is required.",call.=FALSE)
  type<-match.arg(type); language<-match.arg(language); tr<-function(pt,en) if(language=="pt") pt else en
  if(type=="significance") {
    z<-object$tests; z$response<-factor(z$response,levels=rev(object$responses)); z$term<-factor(z$term,levels=object$terms)
    z$decision<-factor(z$decision,levels=c("reject","not_reject","withheld"))
    p<-ggplot2::ggplot(z,ggplot2::aes(x=.data$term,y=.data$response,fill=.data$decision))+ggplot2::geom_tile(colour="white",linewidth=.5)+ggplot2::scale_fill_manual(values=c(reject="#0072B2",not_reject="#E6E6E6",withheld="#E69F00"),drop=FALSE,labels=tr(c("Rejeitada","N\u00e3o rejeitada","Sem decis\u00e3o"),c("Rejected","Not rejected","Withheld")))+ggplot2::labs(x=tr("Termo","Term"),y=tr("Resposta","Response"),fill=tr("Decis\u00e3o","Decision"),caption=paste(object$adjust_across,object$family_scope,"alpha =",object$alpha,tr("Testes globais por termo; n\u00e3o s\u00e3o letras.","Omnibus term tests; not compact letters.")))
  } else {
    z<-mixed_batch_table(object,"fixed",language=language)
    required<-c("term","estimate","wald.lower","wald.upper","link","ddf.method")
    if(!all(required%in%names(z))) stop("No audited fixed coefficient intervals available.",call.=FALSE)
    if(any(!is.finite(z$estimate)|!is.finite(z$wald.lower)|!is.finite(z$wald.upper)|z$wald.lower>z$wald.upper)) stop("Invalid coefficient intervals; inspect batch results.",call.=FALSE)
    z$response<-factor(z$response,levels=object$responses); z$term<-factor(z$term,levels=rev(unique(z$term)))
    p<-ggplot2::ggplot(z,ggplot2::aes(x=.data$estimate,y=.data$term))+ggplot2::geom_vline(xintercept=0,linetype=2,colour="grey50")+ggplot2::geom_errorbar(ggplot2::aes(xmin=.data$wald.lower,xmax=.data$wald.upper),orientation="y",width=.2,colour="#0072B2")+ggplot2::geom_point(colour="#0072B2")+ggplot2::facet_wrap(ggplot2::vars(response),scales="free_x",drop=FALSE)+ggplot2::labs(x=tr("Coeficiente na escala do link","Link-scale coefficient"),y=tr("Termo","Term"),caption=paste(tr("IC pontuais; escalas horizontais independentes.","Pointwise CIs; independent horizontal scales."),paste(unique(paste(z$link,z$ddf.method,sep=" / ")),collapse="; "),tr("Respostas sem IC", "Responses without CIs"),paste(attr(z,"missing_responses"),collapse=", ")))
  }
  p<-p+ggplot2::theme_bw(base_size=11)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=30,hjust=1),plot.caption=ggplot2::element_text(hjust=0))
  if(!is.null(file)) .mf_save_plot(p,file,width,height,dpi,units,NULL)
  p
}
