# Candidate simulation battery for SIM13-SIM28. Explicit execution only.
# Every row is an attempted replicate/method, never a fabricated fit.
.mf_sim_ar <- function(x,rho) outer(x,x,function(a,b) rho^abs(a-b))
.mf_sim_draw <- function(R) as.numeric(t(chol(R)) %*% stats::rnorm(nrow(R)))
.mf_sim_fit <- function(fun,extract,truth=NA_real_) {
  warnings <- character(); err <- NULL
  ans <- tryCatch(withCallingHandlers({
    m <- fun(); z <- extract(m)
    z
  },warning=function(w) {warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")}),
  error=function(e) {err <<- conditionMessage(e); NULL})
  if(is.null(ans)) ans <- list(status="fit_or_extraction_error")
  warnings <- unique(c(warnings,ans$fit_warnings))
  get <- function(n,default=NA) if(is.null(ans[[n]])) default else ans[[n]]
  est <- get("estimate",NA_real_); se <- get("se",NA_real_); df <- get("df",NA_real_); pv <- get("p",NA_real_)
  crit <- if(is.finite(df)&&df>0) stats::qt(.975,df) else if(identical(df,Inf)) stats::qnorm(.975) else NA_real_
  lo <- est-crit*se; hi <- est+crit*se
  data.frame(status=get("status","extracted"),truth=truth,estimate=est,se=se,df=df,p=pv,
    lower=lo,upper=hi,covered=if(is.finite(lo)&&is.finite(hi)&&is.finite(truth)) lo<=truth&&hi>=truth else NA,
    reject=if(is.finite(pv)) pv<.05 else NA,converged=get("converged"),singular=get("singular"),
    boundary=get("boundary"),cov_metric=get("cov_metric",NA_real_),
    inner_B=get("inner_B",NA_integer_),inner_valid=get("inner_valid",NA_integer_),inner_nonconvergence=get("inner_nonconvergence",NA_real_),inner_singularity=get("inner_singularity",NA_real_),
    warning_count=length(warnings),warnings=paste(unique(warnings),collapse=" | "),error=if(is.null(err)) "" else err,
    stringsAsFactors=FALSE)
}
.mf_sim_nlme_extract <- function(m,term="A1") {
  if(inherits(m,"mixedflow_fit")) m <- m$model
  a <- summary(m)$tTable
  if(!term %in% rownames(a)) stop("Requested fixed contrast absent.")
  # nlme optimizer convergence is not positively certified by return alone.
  list(estimate=unname(a[term,"Value"]),se=unname(a[term,"Std.Error"]),df=unname(a[term,"DF"]),p=unname(a[term,"p-value"]),converged=NA,
       cov_metric=if(length(m$modelStruct$corStruct)) unname(stats::coef(m$modelStruct$corStruct,unconstrained=FALSE)[1L]) else NA_real_)
}
.mf_sim_lmer_extract <- function(m,term="A1") {
  if(inherits(m,"mixedflow_fit")) m <- m$model
  if(!requireNamespace("lmerTest",quietly=TRUE)) stop("lmerTest required for the prespecified Satterthwaite test.")
  a <- summary(lmerTest::as_lmerModLmerTest(m))$coefficients
  if(!term %in% rownames(a)) stop("Requested fixed contrast absent.")
  oi <- m@optinfo; msg <- as.character(oi$conv$lme4$messages)
  list(estimate=unname(a[term,"Estimate"]),se=unname(a[term,"Std. Error"]),df=unname(a[term,"df"]),p=unname(a[term,"Pr(>|t|)"]),
    singular=lme4::isSingular(m),converged=if(is.null(oi$conv$opt)) NA else isTRUE(oi$conv$opt==0)&&!length(msg[!grepl("boundary (singular)",msg,fixed=TRUE)]))
}
.mf_sim_lm_extract <- function(m,term="A1") {
  a <- summary(m)$coefficients
  list(estimate=unname(a[term,1]),se=unname(a[term,2]),df=as.numeric(stats::df.residual(m)),p=unname(a[term,4]),converged=TRUE)
}
.mf_sim_pair <- function(method,x) data.frame(method=method,x,stringsAsFactors=FALSE)
.mf_sim_long <- function(times=0:4,hetero=FALSE,missing=FALSE,nblock=8L,beta=0,toep=FALSE) {
  d <- expand.grid(time=times,A=factor(0:1),block=factor(seq_len(nblock)))
  d$plot <- interaction(d$block,d$A,drop=TRUE)
  d$visit <- factor(d$time)
  R <- if(toep) stats::toeplitz(c(1,.55,.25,.1,.04)[seq_along(times)]) else .mf_sim_ar(times,.55)
  b <- stats::rnorm(nblock,sd=.6); u <- stats::rnorm(nlevels(d$plot),sd=.8)
  d$y <- 10+beta*(d$A=="1")+.2*d$time+b[d$block]+u[d$plot]
  for(i in split(seq_len(nrow(d)),d$plot)) {
    e <- .mf_sim_draw(R); if(hetero&&d$A[i[1L]]=="1") e <- 1.7*e
    d$y[i] <- d$y[i]+e
  }
  if(missing) d <- d[stats::runif(nrow(d))>.12,,drop=FALSE]
  d
}
.mf_sim_long_design <- function(d) list(block="block",whole="A",subject="plot",repeat_axes="time",axis_types=c(time="time"),randomization=list(A="plot"),unit_strata=list(block="block",plot="plot"))
.mf_sim_separable_data <- function(n_axis=2L,nonseparable=FALSE,nblock=8L,beta=0) {
  grid <- if(n_axis==2L) expand.grid(time=0:2,depth=1:3) else expand.grid(time=0:2,depth=1:3,position=1:2)
  axes <- names(grid); K <- Reduce(kronecker,rev(lapply(grid,function(v) .mf_sim_ar(sort(unique(v)),.5))))
  if(nonseparable) {
    K2 <- Reduce(kronecker,rev(lapply(seq_along(axes),function(i) .mf_sim_ar(sort(unique(grid[[i]])),if(i==1L) .85 else .15))))
    K <- .6*K+.4*K2
  }
  d <- do.call(rbind,lapply(seq_len(nblock),function(b) do.call(rbind,lapply(0:1,function(a) cbind(grid,A=a,block=b)))))
  d$A <- factor(d$A); d$block <- factor(d$block); d$plot <- interaction(d$block,d$A,drop=TRUE)
  if(n_axis==3L) {
    d <- rbind(transform(d,B=factor(0,levels=0:1)),transform(d,B=factor(1,levels=0:1)))
    d$whole <- d$plot; d$plot <- interaction(d$whole,d$B,drop=TRUE)
  }
  d$y <- 10+beta*(d$A=="1")+.3*d$time+.2*d$depth+stats::rnorm(nblock,sd=.5)[d$block]
  if(n_axis==3L) d$y <- d$y+.5*(d$B=="1")+stats::rnorm(nlevels(d$whole),sd=.7)[d$whole]
  for(i in split(seq_len(nrow(d)),d$plot)) d$y[i] <- d$y[i]+.mf_sim_draw(K)
  design <- list(block="block",whole="A",subject="plot",repeat_axes=axes,axis_types=stats::setNames(c("time",rep("space",n_axis-1L)),axes),randomization=list(A="plot"),unit_strata=list(block="block"))
  if(n_axis==3L) {design$sub <- "B"; design$randomization <- list(A="whole",B="plot"); design$unit_strata$whole <- "whole"}
  list(d=d,axes=axes,K=K,design=design,random_groups=if(n_axis==3L) c("block","whole") else "block",fixed=if(n_axis==3L) "A*B+time+depth+position" else "A+time+depth")
}
.mf_sim_sep_extract <- function(m,K) {
  z <- mixedFlowR::mixed_diagnose(m,covariance=TRUE)$covariance
  if(!identical(z$status,"native_coordinate_matrix")) stop("Native covariance matrix unavailable: ",z$reason)
  if(nrow(z$matrix)!=nrow(K)) stop("Coordinate covariance dimension differs from DGP.")
  # Eigenvalue RMSE is permutation invariant; not an elementwise pairing certificate.
  err <- sqrt(mean((sort(eigen(z$matrix,symmetric=TRUE,only.values=TRUE)$values)-sort(eigen(K,symmetric=TRUE,only.values=TRUE)$values))^2))
  list(status="covariance_only",cov_metric=err,converged=z$convergence,boundary=z$screen$near_boundary)
}
.mf_sim_case <- function(id,beta=0) {
  if(id %in% c("SIM13","SIM14","SIM15","SIM16")) {
    irregular <- id=="SIM14"; hetero <- id=="SIM15"; toep <- id=="SIM16"
    d <- .mf_sim_long(times=if(irregular) c(0,1,2.5,4,7) else 0:4,hetero=hetero,missing=irregular,nblock=if(toep) 4L else 8L,beta=beta,toep=toep)
    des <- .mf_sim_long_design(d)
    if(toep) {
      # Native Toeplitz and US on the same grid; latent covariance plus explicitly fixed zero residual dispersion approximates DGP.
      # The latent plot covariance includes the plot-intercept contribution in the DGP. Do not duplicate a plot intercept with an unstructured plot covariance.
      d$visit <- factor(d$time,levels=0:4); d$plot <- droplevels(d$plot)
      f <- function(st) mixedFlowR::mixed_fit(stats::as.formula(paste("y~A+time+(1|block)+",st,"(0+visit|plot)")),d,engine="glmmTMB",REML=TRUE,dispformula=~0,design=des)
      ex <- function(m) {a <- summary(m$model)$coefficients$cond; dg <- mixedFlowR::mixed_diagnose(m); list(estimate=unname(a["A1",1]),se=unname(a["A1",2]),df=Inf,p=unname(a["A1",4]),converged=dg$converged,singular=dg$singular)}
      return(rbind(.mf_sim_pair("Toeplitz",.mf_sim_fit(function() f("toep"),ex,beta)),.mf_sim_pair("US",.mf_sim_fit(function() f("us"),ex,beta))))
    }
    fun <- function() mixedFlowR::mixed_fit(y~A+time,d,engine="nlme",random=~1|block/plot,
      correlation=if(irregular) nlme::corCAR1(form=~time|block/plot) else nlme::corAR1(form=~time|block/plot),
      weights=if(hetero) nlme::varIdent(form=~1|A) else NULL,design=des)
    null <- function() mixedFlowR::mixed_fit(y~A+time,d,engine="nlme",random=~1|block/plot,design=des)
    return(rbind(.mf_sim_pair("structured",.mf_sim_fit(fun,.mf_sim_nlme_extract,beta)),.mf_sim_pair("iid_residual",.mf_sim_fit(null,.mf_sim_nlme_extract,beta))))
  }
  if(id %in% c("SIM17","SIM18")) {
    d <- expand.grid(x=1:4,ypos=1:4,field=factor(1:8)); d$A <- factor(unlist(lapply(1:8,function(i) sample(rep(0:1,8)))))
    d$plot <- interaction(d$field,d$x,d$ypos,drop=TRUE)
    des <- list(block="field",whole="A",randomization=list(A="plot"),unit_strata=list(field="field"))
    coords <- as.matrix(d[d$field==1,c("x","ypos")]); xy <- coords
    if(id=="SIM18") {theta<-pi/6; xy<-cbind((cos(theta)*coords[,1]+sin(theta)*coords[,2])/2,-sin(theta)*coords[,1]+cos(theta)*coords[,2])}
    distm <- as.matrix(stats::dist(xy)); R <- if(id=="SIM17") exp(-distm/1.2) else (1+sqrt(3)*distm)*exp(-sqrt(3)*distm)
    d$z <- 10+beta*(d$A=="1")+stats::rnorm(8,sd=.5)[d$field]
    for(i in split(seq_len(nrow(d)),d$field)) d$z[i] <- d$z[i]+.mf_sim_draw(R)+stats::rnorm(length(i),sd=.2)
    if(id=="SIM17") {
      f <- function() mixedFlowR::mixed_spatial_covariance(d,"z","A","x","ypos",engine="nlme",group="field",random=~1|field,structure="exp",nugget=TRUE,design=des)
      return(.mf_sim_pair("exponential",.mf_sim_fit(f,.mf_sim_nlme_extract,beta)))
    }
    f <- function() mixedFlowR::mixed_spatial_covariance(d,"z","A+(1|field)","x","ypos",structure="mat",group="field",coordinate_scale=c(2,1),angle=30,design=des,REML=TRUE)
    ex <- function(m) {a<-summary(m$model)$coefficients$cond;dg<-mixedFlowR::mixed_diagnose(m);list(estimate=unname(a["A1",1]),se=unname(a["A1",2]),df=Inf,p=unname(a["A1",4]),converged=dg$converged)}
    return(.mf_sim_pair("Matern_fixed_anisotropy",.mf_sim_fit(f,ex,beta)))
  }
  if(id %in% c("SIM19","SIM20","SIM23")) {
    k <- if(id=="SIM20") 3L else 2L; z <- .mf_sim_separable_data(k,id=="SIM23",beta=beta)
    f <- function() mixedFlowR::mixed_spatiotemporal(z$d,"y",z$fixed,z$axes[1L],"plot",second_axis=z$axes[2L],third_axis=if(k==3L) z$axes[3L] else NULL,axis_structures=rep("ar1",k),random_groups=z$random_groups,design=z$design)
    return(.mf_sim_pair("separable",.mf_sim_fit(f,function(m) .mf_sim_sep_extract(m,z$K))))
  }
  if(id=="SIM21") {
    d <- expand.grid(time=0:2,A=factor(0:1),block=factor(1:8),reader=factor(1:3))
    d$plot <- interaction(d$block,d$A,drop=TRUE)
    d$y <- 10+beta*(d$A=="1")+.3*d$time+stats::rnorm(8)[d$block]+stats::rnorm(16)[d$plot]+stats::rnorm(3)[d$reader]+stats::rnorm(nrow(d))
    return(rbind(.mf_sim_pair("crossed",.mf_sim_fit(function() lme4::lmer(y~A+time+(1|block)+(1|plot)+(1|reader),d),.mf_sim_lmer_extract,beta)),
      .mf_sim_pair("naive_lm",.mf_sim_fit(function() stats::lm(y~A+time,d),.mf_sim_lm_extract,beta))))
  }
  if(id=="SIM22") {
    # Additive latent temporal and spatial processes, not a separable residual GLMM.
    d <- expand.grid(time=0:2,x=1:3,ypos=1:3,field=factor(1:6)); d$site <- interaction(d$field,d$x,d$ypos,drop=TRUE)
    site_table <- unique(d[c("field","site")]); site_table$A <- NA_integer_
    for(i in split(seq_len(nrow(site_table)),site_table$field)) site_table$A[i] <- sample(c(rep(0,4),rep(1,5)))
    d$A <- factor(site_table$A[match(d$site,site_table$site)])
    d$field_time <- interaction(d$field,d$time,drop=TRUE); d$tvisit<-factor(d$time,levels=0:2)
    eta <- .7+beta*(d$A=="1")+.15*d$time+stats::rnorm(6,sd=.3)[d$field]
    for(i in split(seq_len(nrow(d)),d$site)) eta[i] <- eta[i]+.4*.mf_sim_draw(.mf_sim_ar(0:2,.6))
    for(i in split(seq_len(nrow(d)),d$field_time)) eta[i] <- eta[i]+.35*.mf_sim_draw(exp(-as.matrix(stats::dist(d[i,c("x","ypos")]))))
    d$count <- stats::rnbinom(nrow(d),mu=exp(eta),size=4)
    f <- function() {d$pos<-glmmTMB::numFactor(d$x,d$ypos); mixedFlowR::mixed_fit(count~A+time+(1|field)+ar1(0+tvisit|site)+exp(0+pos|field_time),d,engine="glmmTMB",family=glmmTMB::nbinom2(),REML=FALSE)}
    ex <- function(m) {a<-summary(m$model)$coefficients$cond;dg<-mixedFlowR::mixed_diagnose(m);list(estimate=unname(a["A1",1]),se=unname(a["A1",2]),df=Inf,p=unname(a["A1",4]),converged=dg$converged)}
    return(.mf_sim_pair("additive_latent_NB2",.mf_sim_fit(f,ex,beta)))
  }
  if(id=="SIM26") {
    d <- expand.grid(time=0:2,depth=1:2,B=factor(0:1),A=factor(0:1),block=factor(1:6)); d$whole <- interaction(d$block,d$A,drop=TRUE); d$sub <- interaction(d$whole,d$B,drop=TRUE)
    d$y <- 10+beta*(d$A=="1")+.3*d$time+.2*d$depth+stats::rnorm(6)[d$block]+stats::rnorm(12)[d$whole]+stats::rnorm(24)[d$sub]+stats::rnorm(nrow(d))
    return(rbind(.mf_sim_pair("splitplot",.mf_sim_fit(function() lme4::lmer(y~A*B+time+depth+(1|block)+(1|whole)+(1|sub),d),.mf_sim_lmer_extract,beta)),.mf_sim_pair("naive_lm",.mf_sim_fit(function() stats::lm(y~A*B+time+depth,d),.mf_sim_lm_extract,beta))))
  }
  stop("Unknown stochastic scenario.")
}

.mf_sim_negative <- function(id) {
  if(id=="SIM25") {
    d <- expand.grid(subsample=1:20,A=factor(0:1)); d$plot <- d$A; d$y <- seq_len(nrow(d))
    a <- mixedFlowR::mixed_pseudorep(d,"y","plot","A",quiet=TRUE)
    return(isTRUE(a$unreplicated)&&all(a$replication$n_units==1L))
  }
  if(id=="SIM27") {
    d <- expand.grid(block=factor(1:4),A=factor(0:1),time=0:2,technical=1:2); d$plot <- interaction(d$block,d$A,drop=TRUE); d$y <- seq_len(nrow(d))
    # Destructive measurement is nested by time; technical readings are not plot replication.
    a <- mixedFlowR::mixed_design_audit(d,"y",block="block",whole="A",subject="plot",repeat_axes="time",measurement_id="technical",randomization=list(A="plot"))
    return(length(a$measurement_keys$duplicate_rows)==nrow(d)&&all(a$replication_by_treatment$A$replication$n_units==4L))
  }
  if(id=="SIM28") {
    d <- expand.grid(x=1:6,ypos=1:6,field=factor(0:1)); d$A<-d$field;d$z<-seq_len(nrow(d))
    a <- mixedFlowR::mixed_pseudorep(d,"z","field","A",quiet=TRUE)
    return(isTRUE(a$unreplicated)&&all(a$replication$n_units==1L))
  }
  stop("Unknown deterministic scenario.")
}

run_repeated_scenario <- function(id,n_rep=5000L,seed=NULL) {
  ids <- sprintf("SIM%02d",13:28)
  if(!id %in% ids||id=="SIM24") stop("Scenario unavailable; SIM24 needs the future CLD/bootstrap/FDR implementation.")
  if(length(n_rep)!=1L||!is.finite(n_rep)||n_rep<1||n_rep!=floor(n_rep)) stop("n_rep must be a positive integer.")
  if(is.null(seed)) seed <- 26081800L+as.integer(sub("SIM","",id))
  if(!requireNamespace("mixedFlowR",quietly=TRUE)) stop("Install the candidate package before simulations.")
  required <- if(id %in% c("SIM13","SIM14","SIM15","SIM17")) "nlme" else if(id %in% c("SIM16","SIM18","SIM22")) "glmmTMB" else if(id %in% c("SIM19","SIM20","SIM23")) c("sommer","enhancer") else if(id %in% c("SIM21","SIM26")) c("lme4","lmerTest") else character()
  if(any(!vapply(required,requireNamespace,logical(1),quietly=TRUE))) stop("Missing required simulation dependencies: ",paste(required,collapse=", "))
  set.seed(seed)
  if(id %in% c("SIM25","SIM27","SIM28")) return(data.frame(scenario=id,replicate=1L,method="design_guard",status=if(.mf_sim_negative(id)) "guard_pass" else "guard_fail",seed=seed))
  # Both null and alternative, with independent RNG draws; n_rep is per configuration.
  configs <- if(id %in% c("SIM19","SIM20","SIM23")) 0 else c(0,if(id=="SIM22") .35 else .8)
  do.call(rbind,lapply(configs,function(beta) do.call(rbind,lapply(seq_len(n_rep),function(i) {
    methods <- switch(id,SIM13=c("structured","iid_residual"),SIM14=c("structured","iid_residual"),SIM15=c("structured","iid_residual"),SIM16=c("Toeplitz","US"),SIM17="exponential",SIM18="Matern_fixed_anisotropy",SIM19="separable",SIM20="separable",SIM21=c("crossed","naive_lm"),SIM22="additive_latent_NB2",SIM23="separable",SIM26=c("splitplot","naive_lm"))
    x <- tryCatch(.mf_sim_case(id,beta),error=function(e) do.call(rbind,lapply(methods,function(method) .mf_sim_pair(method,.mf_sim_fit(function() stop(conditionMessage(e)),identity,beta)))))
    if(!identical(as.character(x$method),methods)) stop("Simulation method ledger mismatch.")
    cbind(scenario=id,replicate=i,configuration=if(beta==0) "null" else "alternative",seed=seed,x)
  }))))
}

summarise_repeated_scenario <- function(x) {
  if(!"configuration" %in% names(x)) return(x)
  one <- function(z) {
    n <- nrow(z); valid <- is.finite(z$estimate); cov <- !is.na(z$covered); pvalid <- !is.na(z$reject)
    ok <- z$status %in% c("extracted","covariance_only") & (z$converged %in% TRUE)
    # Explicitly separate extraction, reported convergence, and unknown convergence.
    lo <- function(k) if(k==0) 0 else stats::qbeta(.05,k,n-k+1)
    hi <- function(k) if(k==n) 1 else stats::qbeta(.95,k+1,n-k)
    nc <- sum(z$covered %in% TRUE); nr <- sum(z$reject %in% TRUE)
    data.frame(scenario=z$scenario[1L],configuration=z$configuration[1L],method=z$method[1L],planned=n,
      extracted=sum(z$status %in% c("extracted","covariance_only")),errors=sum(z$status=="fit_or_extraction_error"),
      reported_converged=sum(z$converged %in% TRUE),reported_nonconverged=sum(z$converged %in% FALSE),unknown_convergence=sum(is.na(z$converged)),
      singular=sum(z$singular %in% TRUE),unknown_singularity=sum(is.na(z$singular)),boundary=sum(z$boundary %in% TRUE),warned=sum(z$warning_count>0),
      bias=if(any(valid)) mean(z$estimate[valid]-z$truth[valid]) else NA_real_,rmse=if(any(valid)) sqrt(mean((z$estimate[valid]-z$truth[valid])^2)) else NA_real_,
      coverage_all=if(any(cov)) nc/n else NA_real_,coverage_lower=if(any(cov)) lo(nc) else NA_real_,coverage_lower_verified=if(any(cov)) lo(sum((z$covered %in% TRUE)&ok)) else NA_real_,intervals_available=sum(cov),
      rejection_all=if(any(pvalid)) nr/n else NA_real_,rejection_upper_worst=if(any(pvalid)) hi(sum((z$reject %in% TRUE)|!pvalid|!ok)) else NA_real_,tests_available=sum(pvalid),
      mean_cov_metric=if(any(is.finite(z$cov_metric))) mean(z$cov_metric[is.finite(z$cov_metric)]) else NA_real_)
  }
  do.call(rbind,lapply(split(x,interaction(x$configuration,x$method,drop=TRUE)),one))
}
