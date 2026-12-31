# Local examples; no outputs asserted. Use B=999 or larger for substantive work.
if(requireNamespace("lme4",quietly=TRUE)&&requireNamespace("withr",quietly=TRUE)) {
  d <- lme4::sleepstudy; d$visit <- factor(d$Days)
  m <- mixed_fit(Reaction~visit+(1|Subject),d)
  b <- mixed_boot(m,"fixed",B=999,seed=42)
  mixed_table(b,"bootstrap",language="pt")
  b$ledger; b$rates
  mixed_boot(m,"covariance",B=999)
  mixed_boot(m,"vpc",B=999)
  mixed_boot(m,"icc",B=999,shared_groups="Subject")
  if(requireNamespace("emmeans",quietly=TRUE)) {
    mixed_boot(m,"emmeans",specs=~visit,B=999,emm_args=list(lmer.df="asymptotic"))
    mixed_boot(m,"contrast",specs=~visit,contrast_method="pairwise",B=999)
    g <- lme4::cbpp
    p <- mixed_fit(cbind(incidence,size-incidence)~period+(1|herd),g,family=stats::binomial())
    mixed_boot(p,"probability",specs=~period,B=999)
  }
  mixed_boot_predict(m,data.frame(visit=factor(c(0,4),levels=levels(d$visit))),B=999)
}
if(requireNamespace("glmmTMB",quietly=TRUE)&&requireNamespace("lme4",quietly=TRUE)&&requireNamespace("withr",quietly=TRUE)) {
  d <- glmmTMB::Salamanders
  m <- glmmTMB::glmmTMB(count~mined+(1|site),data=d,family=stats::poisson())
  mixed_boot(m,"fixed",B=999,seed=42)
  mixed_boot(m,"covariance",B=999)
  if(requireNamespace("emmeans",quietly=TRUE))
    mixed_boot(m,"emmeans",specs=~mined,scale="response",B=999)
}
