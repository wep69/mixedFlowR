# Examples for local validation. No simulated output is asserted.
if(requireNamespace("lme4",quietly=TRUE)) {
  d <- lme4::sleepstudy
  m <- mixed_fit(Reaction ~ Days + (1|Subject),d)
  mixed_table(m,"random",ci="none",proportions=TRUE,shared_groups="Subject")
  mixed_blup(m,format="table")
  if(requireNamespace("withr",quietly=TRUE))
    mixed_table(m,"random",ci="bootstrap",B=999,seed=123,proportions=TRUE)
  if(requireNamespace("RLRsim",quietly=TRUE) && requireNamespace("withr",quietly=TRUE))
    mixed_compare(m,method="exact-RLRT",nsim=9999,seed=123)
  # Split-plot: explicit shared strata, not the count of rows.
  s <- mixed_data("splitplot")
  a <- mixed_fit(yield~variety*nitrogen+(1|block)+(1|block:variety),s)
  mixed_table(a,"random",proportions=TRUE,shared_groups="block")
  mixed_table(a,"random",proportions=TRUE,shared_groups=c("block","block:variety"))
  mixed_blup(a,format="table")
}
