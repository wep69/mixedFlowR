test_that("variance, SD, covariance and correlations match native lmer", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (Days|Subject),lme4::sleepstudy)
  z <- mixed_table(m,"random",ci="none")
  v <- as.matrix(lme4::VarCorr(m)$Subject)
  expect_equal(z$estimate[z$parameter=="variance" & z$group=="Subject"],unname(diag(v)))
  expect_equal(z$estimate[z$parameter=="correlation"],unname(stats::cov2cor(v)[1,2]))
  expect_equal(z$estimate[z$parameter=="covariance"],unname(v[1,2]))
  expect_equal(z$estimate[z$parameter=="variance" & z$group=="Residual"],stats::sigma(m)^2)
  expect_error(mixed_table(m,"random",proportions=TRUE),"Constant VPC/ICC")
  expect_error(mixed_table(m,"random",ci="none",design_check="error"),"not_declared")
})

test_that("VPCs sum to one and ICC depends on shared groups", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1|Subject),lme4::sleepstudy)
  v <- as.numeric(lme4::VarCorr(m)$Subject[1,1]); r <- stats::sigma(m)^2
  z <- mixed_table(m,"random",proportions=TRUE,shared_groups="Subject")
  expect_equal(sum(z$estimate[z$parameter=="VPC"]),1)
  expect_equal(z$estimate[z$parameter=="ICC"],v/(v+r))
  z0 <- mixed_table(m,"random",shared_groups=character())
  expect_equal(z0$estimate[z0$parameter=="ICC"],0)
  expect_error(mixed_table(m,"random",shared_groups="not-a-group"),"shared_groups")
  expect_error(mixed_table(m,"random",level=1),"level")
})

test_that("nested or crossed strata are separate variance proportions", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(diameter ~ (1|plate)+(1|sample),lme4::Penicillin)
  z <- mixed_table(m,"random",proportions=TRUE,shared_groups=c("plate","sample"))
  v <- z[z$parameter=="VPC",]
  expect_equal(sum(v$estimate),1)
  expect_setequal(v$group,c("plate","sample","Residual"))
  expect_equal(z$estimate[z$parameter=="ICC"],sum(v$estimate[v$group!="Residual"]))
})

test_that("weighted models do not receive constant VPCs", {
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy; d$w <- 1+d$Days/10
  m <- lme4::lmer(Reaction ~ Days + (1|Subject),d,weights=w)
  z <- mixed_table(m,"random",ci="none")
  expect_true("residual_base_weighted" %in% z$component)
  expect_error(mixed_table(m,"random",proportions=TRUE),"Constant VPC/ICC")
})

test_that("covariance bootstrap records parameter counts and seed", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction ~ Days + (1|Subject),lme4::sleepstudy)
  z <- mixed_table(m,"random",ci="bootstrap",B=20,seed=19,proportions=TRUE)
  expect_true(all(z$valid.replicates+z$failed.replicates==20))
  expect_equal(attr(z,"bootstrap")$seed,19)
  expect_true(all(is.na(z$conf.low[z$valid.replicates<20])))
  expect_error(mixed_table(m,"random",ci="bootstrap",B=10),"B must")
})

test_that("nlme random covariance retains residual base and blocks", {
  skip_if_not_installed("nlme"); skip_if_not_installed("lme4")
  m <- nlme::lme(Reaction~Days,random=~1|Subject,data=lme4::sleepstudy)
  z <- mixed_table(m,"random",ci="none")
  expect_equal(z$estimate[z$parameter=="variance" & z$group=="Subject"],as.numeric(nlme::getVarCov(m)[1,1]))
  expect_equal(z$estimate[z$parameter=="variance" & z$group=="Residual"],stats::sigma(m)^2)
  expect_error(mixed_table(m,"random",ci="bootstrap",B=20),"lme4 or eligible glmmTMB")
})

test_that("BLUP table retains all terms and native conditional uncertainty", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (Days|Subject),lme4::sleepstudy)
  a <- mixed_blup(m,format="table",level=.90)
  b <- as.data.frame(lme4::ranef(m,condVar=TRUE))
  expect_equal(a$estimate,b$condval)
  expect_equal(a$conditional.sd,b$condsd)
  expect_equal(a$conf.high,a$estimate+stats::qnorm(.95)*a$conditional.sd)
  expect_setequal(a$term,c("(Intercept)","Days"))
  expect_equal(mixed_blup(m),lme4::ranef(m,condVar=TRUE))
  expect_error(mixed_blup(m,"other",format="table"),"Unknown grouping")
  expect_error(mixed_blup(m,format="table",design_check="error"),"not_declared")
})

test_that("crossed BLUP tables do not discard the second group", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(diameter ~ (1|plate)+(1|sample),lme4::Penicillin)
  z <- mixed_blup(m,format="table")
  expect_setequal(z$group,c("plate","sample"))
  expect_true(all(mixed_blup(m,"sample",format="table")$group=="sample"))
})

test_that("glmmTMB covariance and conditional modes preserve native scale", {
  skip_if_not_installed("glmmTMB"); skip_if_not_installed("lme4")
  m <- glmmTMB::glmmTMB(Reaction~Days+(1|Subject),data=lme4::sleepstudy)
  z <- mixed_table(m,"random",ci="none")
  expect_equal(z$estimate[z$parameter=="variance" & z$group=="Subject"],as.numeric(glmmTMB::VarCorr(m)$cond$Subject[1,1]))
  a <- mixed_blup(m,format="table"); b <- as.data.frame(glmmTMB::ranef(m,condVar=TRUE))
  expect_equal(a$estimate,b$condval)
  expect_equal(a$conditional.sd,b$condsd)
  expect_error(mixed_table(m,"random",proportions=TRUE),"Constant VPC/ICC")
})

test_that("exact RLRT delegates only for a single eligible REML random intercept", {
  skip_if_not_installed("lme4"); skip_if_not_installed("RLRsim"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy,REML=TRUE)
  a <- mixed_compare(m,method="exact-RLRT",nsim=200,seed=37)
  b <- withr::with_seed(37,RLRsim::exactRLRT(m,nsim=200,seed=37))
  expect_equal(a$p.value,b$p.value)
  expect_equal(a$statistic,b$statistic)
  expect_identical(attr(a,"mixedflow")$group,"Subject")
  expect_error(mixed_compare(m,m,method="exact-RLRT"),"exactly one")
  expect_error(mixed_compare(m,method="exact-RLRT",design_check="error"),"not_declared")
  expect_error(mixed_compare(update(m,REML=FALSE),method="exact-RLRT"),"requires a REML")
  expect_error(mixed_compare(lme4::lmer(Reaction~Days+(Days|Subject),lme4::sleepstudy),method="exact-RLRT"),"exactly one random-intercept")
})

test_that("new random inference paths block detected pseudoreplication in strict mode", {
  a <- list(replication_by_treatment=list(A=list(unreplicated=TRUE,assignment_conflict=FALSE)),
            randomization=list(A="plot"),undeclared_treatments=character(),repeat_axes="time")
  m <- structure(list(audit=list(analysis_design=a)),class="mixedflow_fit")
  expect_error(mixed_table(m,"random",ci="none",design_check="error"),"replication_risk")
  expect_error(mixed_blup(m,format="table",design_check="error"),"replication_risk")
  expect_error(mixed_compare(m,method="exact-RLRT",design_check="error"),"replication_risk")
})

test_that("binomial model does not invent Gaussian residual variance or ICC", {
  skip_if_not_installed("lme4")
  m <- lme4::glmer(cbind(incidence,size-incidence)~period+(1|herd),lme4::cbpp,family=stats::binomial())
  z <- mixed_table(m,"random",ci="none")
  expect_false(any(z$group=="Residual"))
  expect_error(mixed_table(m,"random",proportions=TRUE),"Constant VPC/ICC")
  a <- mixed_blup(m,format="table")
  expect_true(all(grepl("conditional mode.*not a strict BLUP",a$prediction)))
  expect_true(all(grepl("latent",a$scale)))
})
