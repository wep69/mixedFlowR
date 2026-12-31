# Deterministic synthetic fixtures, not simulation results. Run from source root.
source('data-raw/simulations/run_consolidated_simulations.R')
stopifnot(.mf_mc_lower(0,100)==0,.mf_mc_upper(100,100)==1)
make <- function(metric,q,conv) {
  n<-length(q)
  data.frame(scenario='SIM24',replicate=seq_len(n),configuration='null',seed=1,method='fixture',metric=metric,status='extracted',truth=0,estimate=NA_real_,se=NA_real_,df=NA_real_,p=NA_real_,covered=NA,reject=NA,converged=conv,singular=FALSE,warning_count=0,cov_metric=q)
}
z<-summarise_consolidated_scenario(make('FDR',c(0,.5,NA,0),c(TRUE,TRUE,TRUE,FALSE)))
stopifnot(isTRUE(all.equal(z$FDR_upper,min(1,(0+.5+1+1)/4+sqrt(log(20)/8)))),z$reported_converged==3L)
z<-summarise_consolidated_scenario(make('bootstrap_coverage',c(1,1,NA,1),c(TRUE,FALSE,TRUE,TRUE)))
stopifnot(isTRUE(all.equal(z$coverage_lower,.mf_mc_lower(2,4))))
z<-summarise_consolidated_scenario(make('FWER',c(0,0,NA,0),c(TRUE,TRUE,TRUE,FALSE)))
stopifnot(isTRUE(all.equal(z$FWER_upper,.mf_mc_upper(2,4))))
print('Deterministic Monte Carlo summarization fixtures passed.')
