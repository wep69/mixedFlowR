# Candidate validation battery. Source from the package root after installation.
source('data-raw/simulations/run_repeated_simulations.R', local=TRUE)
.mf_sim_metric <- function(method, fun, truth=NA_real_, metric='estimate') {
  z <- .mf_sim_fit(fun,identity,truth); z$method <- method; z$metric <- metric; z
}
.mf_sim_native <- function(m,term='A1') {
  dg <- mixedFlowR::mixed_diagnose(m)
  if(inherits(m,'mixedflow_fit')) m <- m$model
  z <- .mf_sim_lmer_extract(m,term); z$converged <- dg$converged; z$fit_warnings <- dg$fit_warnings; z
}
.mf_sim_boot_metric <- function(m,term,truth,B) {
  b <- mixedFlowR::mixed_boot(m,statistic='fixed',B=B,seed=sample.int(100000000L,1L),design_check='error')
  if(!term %in% rownames(b$confint)||!all(is.finite(b$confint[term,]))) stop('Bootstrap interval unavailable.')
  list(estimate=unname(b$t0[term]),se=NA_real_,df=NA_real_,converged=mixedFlowR::mixed_diagnose(m)$converged,
       cov_metric=as.numeric(b$confint[term,1]<=truth && b$confint[term,2]>=truth),inner_B=B,inner_valid=unname(b$valid[term]),inner_nonconvergence=unname(b$rates["nonconvergence"]),inner_singularity=unname(b$rates["singular"]))
}
.mf_sim_nb <- function(m,component='cond',term='A1') {
  a <- summary(m$model)$coefficients[[component]]; dg<-mixedFlowR::mixed_diagnose(m)
  if(!term %in% rownames(a)) stop('Required coefficient absent.')
  list(estimate=unname(a[term,1]),se=unname(a[term,2]),df=Inf,p=unname(a[term,4]),converged=dg$converged,singular=dg$singular)
}
.mf_sim_core_case <- function(id,beta,B) {
  measure <- .mf_sim_metric
  if(id=='SIM01') {
    d<-expand.grid(block=factor(1:12),A=factor(0:1),S=factor(1:3)); d$wp<-interaction(d$block,d$A)
    d$y<-10+beta*(d$A=='1')+.3*as.integer(d$S)+rnorm(12,sd=1.5)[d$block]+rnorm(24,sd=1.4)[d$wp]+rnorm(nrow(d),sd=.5)
    return(measure('legacy_vs_lmer_marginal_A',function(){
      a<-mixedFlowR::compare_legacy_mixed(d,'y','block','A','S'); p<-a$legacy_anova; i<-which(trimws(p$term)=='A'); if(length(i)!=1L||!'Pr(>F)'%in%names(p)||!is.finite(p[i,'Pr(>F)'])) stop('Legacy A term or P ambiguous.')
      m<-a$mixed$model; em<-as.data.frame(emmeans::contrast(emmeans::emmeans(m,~A,lmer.df='satterthwaite'),method=list(A_diff=c(-1,1))))
      legacy_diff<-with(d,mean(y[A=='1'])-mean(y[A=='0'])); list(estimate=em$estimate-legacy_diff,converged=mixedFlowR::mixed_diagnose(m)$converged,singular=lme4::isSingular(m),cov_metric=abs(em$p.value-p[i,'Pr(>F)']))},0,'equivalence'))
  }
  if(id %in% c('SIM02','SIM03','SIM04','SIM05')) {
    n<-if(id=='SIM05') 8L else 40L; d<-expand.grid(x=0:4,id=factor(seq_len(n)))
    u<-rnorm(n,sd=1.5); v<-.4*u+rnorm(n,sd=.5); d$y<-10+beta*d$x+u[d$id]+rnorm(nrow(d))
    if(id=='SIM03') d$y<-d$y+v[d$id]*d$x
    if(id=='SIM04') {ii<-sample(levels(d$id),ceiling(n*.05)); d$y[d$id %in% ii]<-d$y[d$id %in% ii]+8*d$x[d$id %in% ii]}
    f<-function() mixedFlowR::mixed_fit(y~x+(1|id),d,engine='lme4')
    if(id=='SIM03') return(measure('random_slope_covariance',function(){m<-mixedFlowR::mixed_fit(y~x+(x|id),d); a<-as.matrix(lme4::VarCorr(m$model)$id); dg<-mixedFlowR::mixed_diagnose(m); list(estimate=a[1,2],converged=dg$converged,singular=dg$singular)},.9,'estimate'))
    if(id=='SIM04') return(rbind(measure('classical',function() .mf_sim_native(f(),'x'),beta),measure('robust',function(){m<-mixedFlowR::mixed_robust(y~x+(1|id),d); list(estimate=unname(lme4::fixef(m$model)['x']))},beta)))
    if(id=='SIM05') {
      d<-expand.grid(block=factor(1:8),A=factor(0:1),time=0:3);d$plot<-interaction(d$block,d$A);d$y<-10+beta*(d$A=='1')+.2*d$time+rnorm(8,sd=.8)[d$block]+rnorm(16,sd=1.2)[d$plot]+rnorm(nrow(d))
      des<-list(block='block',whole='A',subject='plot',repeat_axes='time',axis_types=c(time='time'),randomization=list(A='plot'),unit_strata=list(block='block',plot='plot'))
      fit<-function()mixedFlowR::mixed_fit(y~A+time+(1|block)+(1|plot),d,design=des,design_action='error')
      return(rbind(measure('Satterthwaite',function() .mf_sim_native(fit()),beta),measure('parametric_fixed_CI',function() .mf_sim_boot_metric(fit(),'A1',beta,B),beta,'bootstrap_coverage')))
    }
    return(rbind(measure('Satterthwaite',function() .mf_sim_native(f(),'x'),beta),measure('random_intercept_variance',function(){m<-f(); dg<-mixedFlowR::mixed_diagnose(m); list(estimate=as.numeric(lme4::VarCorr(m$model)$id[1,1]),converged=dg$converged,singular=dg$singular)},2.25)))
  }
  if(id %in% c('SIM06','SIM07')) {
    d<-expand.grid(A=factor(0:1),rep=1:5,id=factor(1:30)); eta<-1.2+beta*(d$A=='1')+rnorm(30,sd=.4)[d$id]
    d$y<-rnbinom(nrow(d),mu=exp(eta),size=4); zi<-if(id=='SIM07') .25 else 0
    if(zi>0) d$y[runif(nrow(d))<zi]<-0
    f<-function() mixedFlowR::mixed_fit(y~A+(1|id),d,engine='glmmTMB',family=glmmTMB::nbinom2(),REML=FALSE,ziformula=if(zi>0) ~1 else ~0)
    z<-measure('NB2_conditional',function() .mf_sim_nb(f()),beta)
    if(zi>0) return(rbind(z,measure('zero_inflation_intercept',function() .mf_sim_nb(f(),'zi','(Intercept)'),qlogis(zi))))
    rbind(z,measure('NB2_dispersion',function(){m<-f();list(estimate=stats::sigma(m$model),converged=mixedFlowR::mixed_diagnose(m)$converged)},4))
  } else if(id=='SIM08') {
    d<-.mf_sim_long(times=c(0,1,2.5,4,7),beta=beta)
    measure('CAR1_parameter',function(){m<-nlme::lme(y~A+time,random=~1|block/plot,correlation=nlme::corCAR1(form=~time|block/plot),data=d);list(estimate=unname(coef(m$modelStruct$corStruct,unconstrained=FALSE)[1]))},.55)
  } else if(id=='SIM09') {
    d<-expand.grid(A=factor(0:1),id=factor(1:40),rep=1:5); d$y<-10+beta*(d$A=='1')+rnorm(40,sd=.7)[d$id]+rnorm(nrow(d),sd=exp(.4*(d$A=='1')))
    f<-function() mixedFlowR::mixed_gamlss(y~A,d,family='NO',sigma.formula=~A,random='id',trace=FALSE)
    ext<-function(what) {m<-f()$model; a<-stats::coef(m,what=what);if(!'A1'%in%names(a))stop('Distributional coefficient absent.');list(estimate=unname(a['A1']),converged=if(is.logical(m$converged)&&length(m$converged)==1L)m$converged else NA)}
    rbind(measure('GAMLSS_mu',function()ext('mu'),beta),measure('GAMLSS_log_sigma',function()ext('sigma'),.4))
  } else if(id=='SIM10') {
    d<-expand.grid(col=1:12,row=1:12); d$gen<-factor(sample(rep(1:4,each=36))); d$y<-10+beta*(d$gen=='2')+sin(d$col/3)+cos(d$row/3)+rnorm(nrow(d),sd=.5)
    measure('SpATS_genotype_contrast',function(){m<-mixedFlowR::mixed_spatial_field(d,'y','gen','col','row',nseg=c(5,5)); p<-stats::predict(m$model,which='gen'); if(!all(c('gen','predicted.values')%in%names(p)))stop('Native genotype prediction keys unavailable.'); i<-match(c('1','2'),as.character(p$gen));if(anyNA(i))stop('Genotype absent.');list(estimate=diff(p$predicted.values[i]))},beta)
  } else if(id=='SIM11') {
    d<-expand.grid(gen=factor(1:40),env=factor(1:3),rep=1:3); L<-matrix(c(1,.8,.5),ncol=1); G<-tcrossprod(L); u<-rnorm(40); d$y<-10+as.integer(d$env)+u[d$gen]*L[as.integer(d$env),1]+rnorm(nrow(d),sd=.5)
    measure('GxE_rank1_spectrum',function(){m<-mixedFlowR::mixed_gxe(d,'y','gen','env',model='fa',nPC=1);a<-sommer::covmatrix_mmes(m$model,term=1,se=FALSE,max.dim=200L)$covariance;if(!identical(dim(a),dim(G)))stop('Native covariance is not in the environment coordinates; no spectrum comparison.');list(cov_metric=sqrt(mean((sort(eigen(a,symmetric=TRUE,only.values=TRUE)$values)-sort(eigen(G,symmetric=TRUE,only.values=TRUE)$values))^2)),converged=mixedFlowR::mixed_diagnose(m)$converged,status='covariance_only')},NA_real_,'covariance_spectrum')
  } else if(id=='SIM12') {
    d<-expand.grid(block=factor(1:12),A=factor(0:1),dose=c(0,50,100,150)); opt<-90+20*(d$A=='1'); d$y<-35-.0015*(d$dose-opt)^2+rnorm(12)[d$block]+rnorm(nrow(d),sd=.8)
    measure('quadratic_optimum_A0',function(){m<-mixedFlowR::mixed_fit(y~A*poly(dose,2,raw=TRUE)+(1|block),d);g<-data.frame(A=factor('0',levels=levels(d$A)),dose=seq(0,150,by=.5),block=d$block[1]);p<-predict(m$model,newdata=g,re.form=NA);list(estimate=g$dose[which.max(p)],converged=mixedFlowR::mixed_diagnose(m)$converged,singular=lme4::isSingular(m$model))},90)
  } else stop('Unknown core scenario.')
}
.mf_sim_24 <- function(beta,B) {
  d<-expand.grid(block=factor(1:12),A=factor(0:2)); d$plot<-interaction(d$block,d$A)
  dsg<-list(block='block',whole='A',randomization=list(A='plot'),unit_strata=list(block='block'))
  shared<-rnorm(nrow(d)); block<-rnorm(12,sd=1)[d$block]
  d$y<-10+block+shared+rnorm(nrow(d),sd=.5); d$z<-10+block+shared+beta*(d$A=='1')+rnorm(nrow(d),sd=.5);d$w<-10+block+shared+rnorm(nrow(d),sd=.5)
  f<-function()mixedFlowR::mixed_fit(y~A+(1|block),d,design=dsg,design_action='error')
  cld<-.mf_sim_metric('Tukey_CLD_FWER',function(){m<-f();a<-mixedFlowR::mixed_cld(m,factors='A',adjust='tukey',ddf='satterthwaite',design_check='error');p<-attr(a,'contrasts'); l<-attr(a,'families');if(nrow(p)!=3L||!all(l$status=='letters_returned')||any(!is.finite(p$p.value)))stop('CLD family incomplete.');list(cov_metric=as.numeric(any(p$p.value<.05)),converged=mixedFlowR::mixed_diagnose(m)$converged)},0,'FWER')
  pool<-function(method) .mf_sim_metric(method,function(){b<-mixedFlowR::mixed_batch(d,c('y','z','w'),y~A+(1|block),dsg,'A',fit_args=list(engine='lme4'),adjust_across=method,allow_singular=TRUE);if(nrow(b$tests)!=3L||anyNA(b$tests$p_across))stop('Across-response family withheld.');truth<-b$tests$response=='z' & beta!=0; r<-b$tests$decision=='reject';list(cov_metric=sum(r & !truth)/max(1,sum(r)),converged=all(b$ledger$converged %in% TRUE))},0,'FDR')
  rbind(cld,pool('BH'),pool('BY'),.mf_sim_metric('bootstrap_fixed_CI',function().mf_sim_boot_metric(f(),'A1',0,B),0,'bootstrap_coverage'))
}
.mf_sim_expected <- list(SIM01='legacy_vs_lmer_marginal_A',SIM02=c('Satterthwaite','random_intercept_variance'),SIM03='random_slope_covariance',SIM04=c('classical','robust'),SIM05=c('Satterthwaite','parametric_fixed_CI'),SIM06=c('NB2_conditional','NB2_dispersion'),SIM07=c('NB2_conditional','zero_inflation_intercept'),SIM08='CAR1_parameter',SIM09=c('GAMLSS_mu','GAMLSS_log_sigma'),SIM10='SpATS_genotype_contrast',SIM11='GxE_rank1_spectrum',SIM12='quadratic_optimum_A0',SIM24=c('Tukey_CLD_FWER','BH','BY','bootstrap_fixed_CI'))
.mf_sim_dependencies <- list(SIM01=c('lme4','lmerTest','emmeans'),SIM02=c('lme4','lmerTest'),SIM03='lme4',SIM04=c('lme4','lmerTest','robustlmm'),SIM05=c('lme4','lmerTest','withr'),SIM06='glmmTMB',SIM07='glmmTMB',SIM08='nlme',SIM09=c('gamlss','gamlss.dist'),SIM10='SpATS',SIM11=c('sommer','enhancer'),SIM12='lme4',SIM24=c('lme4','lmerTest','emmeans','multcompView','withr'))
run_consolidated_scenario <- function(id,n_rep=5000L,B=999L) {
  if(!id %in% sprintf('SIM%02d',1:28))stop('Unknown scenario.')
  if(length(n_rep)!=1L||!is.finite(n_rep)||n_rep<1L||n_rep!=floor(n_rep)||length(B)!=1L||!is.finite(B)||B<20L||B!=floor(B))stop('Invalid replicate count.')
  if(!id %in% names(.mf_sim_expected)) return(run_repeated_scenario(id,n_rep=n_rep))
  required<-c('mixedFlowR',.mf_sim_dependencies[[id]]);missing<-required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)];if(length(missing))stop('Required dependencies missing: ',paste(missing,collapse=', '))
  seed<-26081800L+as.integer(sub('SIM','',id));set.seed(seed)
  configs<-if(id %in% c('SIM03','SIM08','SIM11','SIM12')) .8 else c(0,.8)
  do.call(rbind,lapply(configs,function(beta) do.call(rbind,lapply(seq_len(n_rep),function(i){
    x<-tryCatch(if(id=='SIM24').mf_sim_24(beta,B) else .mf_sim_core_case(id,beta,B),error=function(e)do.call(rbind,lapply(.mf_sim_expected[[id]],function(m).mf_sim_metric(m,function()stop(conditionMessage(e))))))
    if(!identical(as.character(x$method),.mf_sim_expected[[id]]))stop('Simulation method ledger mismatch.')
    cbind(scenario=id,replicate=i,configuration=if(beta==0)'null' else 'alternative',seed=seed,bootstrap_B=if(id %in% c('SIM05','SIM24'))B else NA_integer_,x)
  }))))
}
# A conservative one-sided MC bound. A missing/nonconverged attempt is adverse.
.mf_mc_lower <- function(k,n) if(k==0)0 else stats::qbeta(.05,k,n-k+1)
.mf_mc_upper <- function(k,n) if(k==n)1 else stats::qbeta(.95,k+1,n-k)
summarise_consolidated_scenario <- function(x) {
  if(!'configuration'%in%names(x))return(x)
  if(!'metric'%in%names(x)) {
    a<-summarise_repeated_scenario(x);a$fit_success_lower<-mapply(.mf_mc_lower,a$reported_converged,a$planned);return(a)
  }
  do.call(rbind,lapply(split(x,interaction(x$configuration,x$method,drop=TRUE)),function(z){
    n<-nrow(z); ok<-z$converged %in% TRUE & z$status %in% c('extracted','covariance_only'); v<-is.finite(z$estimate); metric<-unique(z$metric[z$status!='fit_or_extraction_error']);if(length(metric)!=1L)metric<-'unavailable'
    pvalid<-is.finite(z$p); covvalid<-!is.na(z$covered); q<-z$cov_metric; qvalid<-is.finite(q)&q>=0&q<=1
    cov<-if(metric=='bootstrap_coverage') q==1 else z$covered; cov_available<-if(metric=='bootstrap_coverage')any(qvalid) else any(covvalid)
    fdp<-ifelse(ok&qvalid,q,1); fdr_upper<-if(metric=='FDR')min(1,mean(fdp)+sqrt(log(20)/(2*n))) else NA_real_
    fwer_upper<-if(metric=='FWER').mf_mc_upper(sum(!ok|!qvalid|q==1,na.rm=TRUE),n) else NA_real_
    # Null tests for nonzero fixed truths (e.g. dispersion) are not type-I tests.
    typeI<-metric=='estimate'&&z$configuration[1]=='null'&&all(z$truth==0,na.rm=FALSE)&&any(pvalid)
    if(is.na(typeI))typeI<-FALSE
    data.frame(scenario=z$scenario[1],configuration=z$configuration[1],method=z$method[1],metric=metric,planned=n,reported_converged=sum(ok),unknown_convergence=sum(is.na(z$converged)),nonconverged=sum(z$converged%in%FALSE),errors=sum(z$status=='fit_or_extraction_error'),singular=sum(z$singular%in%TRUE),warned=sum(z$warning_count>0),fit_success_lower=.mf_mc_lower(sum(ok),n),estimate_n=sum(v),bias=if(any(v))mean(z$estimate[v]-z$truth[v])else NA_real_,rmse=if(any(v))sqrt(mean((z$estimate[v]-z$truth[v])^2))else NA_real_,coverage_lower=if(cov_available).mf_mc_lower(sum(ok & cov %in% TRUE),n)else NA_real_,typeI_upper=if(typeI).mf_mc_upper(sum(!ok|!pvalid|z$reject%in%TRUE),n)else NA_real_,FDR_upper=fdr_upper,FWER_upper=fwer_upper,metric_mean=if(any(is.finite(q)))mean(q[is.finite(q)])else NA_real_,stringsAsFactors=FALSE)
  }))
}
