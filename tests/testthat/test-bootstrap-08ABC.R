test_that("parametric ledger is reproducible and restores RNG", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
  set.seed(42); old <- .Random.seed
  b <- suppressWarnings(mixed_boot(m,B=4,seed=71))
  expect_identical(.Random.seed,old)
  c <- suppressWarnings(mixed_boot(m,B=4,seed=71))
  expect_equal(b$t,c$t)
  expect_equal(unname(b$valid+b$failed),rep(4L,length(b$t0)))
  expect_true(any(b$ledger$status %in% c("ok","singular","partial_estimands")))
  expect_equal(nrow(b$ledger),4L)
  expect_true(all(is.na(b$confint)))
  expect_equal(unname(b$t0),unname(lme4::fixef(m)))
  expect_error(mixed_boot(m,B=0),"B must")
  expect_error(mixed_boot(m,B=2,design_check="error"),"not_declared")
  expect_error(mixed_boot(m,B=2,cluster="Subject"),"cluster resampling")
  expect_error(mixed_boot(m,B=2,parallel="snow"),"ncpus>=2")
})

test_that("covariance and VPC use native estimands with distinct keys", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
  b <- suppressWarnings(mixed_boot(m,"covariance",B=2))
  expect_equal(length(b$t0),4L)
  expect_true(any(grepl("parameter=8:variance",names(b$t0),fixed=TRUE)))
  v <- suppressWarnings(mixed_boot(m,"vpc",B=2))
  expect_equal(sum(v$t0),1)
  i <- suppressWarnings(mixed_boot(m,"icc",B=2,shared_groups="Subject"))
  expect_equal(length(i$t0),1L)
  expect_equal(unname(i$t0),unname(v$t0[grepl("Subject",names(v$t0))]))
  expect_error(mixed_boot(m,"icc",B=2),"explicit shared_groups")
})

test_that("EMMs and contrasts match native link estimates and retain keys", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr"); skip_if_not_installed("emmeans")
  d <- lme4::sleepstudy; d$visit <- factor(d$Days)
  m <- lme4::lmer(Reaction~visit+(1|Subject),d)
  a <- list(lmer.df="asymptotic")
  b <- suppressWarnings(mixed_boot(m,"emmeans",B=2,specs=~visit,emm_args=a))
  ref <- as.data.frame(emmeans::emmeans(m,~visit,lmer.df="asymptotic"))
  expect_equal(unname(b$t0),ref$emmean)
  expect_equal(anyDuplicated(names(b$t0)),0L)
  q <- suppressWarnings(mixed_boot(m,"contrast",B=2,specs=~visit,contrast_method="pairwise",emm_args=a))
  expect_equal(length(q$t0),choose(nlevels(d$visit),2))
  expect_error(suppressWarnings(mixed_boot(m,"emmeans",B=2)),"Declare specs")
})

test_that("bootstrap probability is a conditional binomial mean", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr"); skip_if_not_installed("emmeans")
  d <- lme4::cbpp
  m <- lme4::glmer(cbind(incidence,size-incidence)~period+(1|herd),d,family=stats::binomial())
  b <- suppressWarnings(mixed_boot(m,"probability",B=2,specs=~period))
  expect_true(all(b$t0>=0 & b$t0<=1))
  expect_equal(b$scale,"response")
  ref <- as.data.frame(summary(emmeans::emmeans(m,~period),type="response"))
  expect_equal(unname(b$t0),ref$prob)
})

test_that("predictions retain keys and do not claim future-observation coverage", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr")
  m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
  g <- data.frame(Days=c(0,4))
  z <- suppressWarnings(mixed_boot_predict(m,g,B=2))
  expect_equal(z$estimate,unname(stats::predict(m,g,re.form=NA)))
  expect_equal(z$valid.replicates+z$failed.replicates,c(2,2))
  expect_match(attr(z,"bootstrap")$scope,"not marginal")
})

test_that("glmmTMB restricted native refit preserves count estimands", {
  skip_if_not_installed("lme4"); skip_if_not_installed("withr"); skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  m <- glmmTMB::glmmTMB(count~mined+(1|site),data=d,family=stats::poisson())
  b <- suppressWarnings(mixed_boot(m,B=3,seed=8))
  expect_equal(unname(b$t0),unname(glmmTMB::fixef(m)$cond))
  expect_true(any(b$ledger$status %in% c("ok","partial_estimands")))
  expect_equal(nrow(b$ledger),3L)
})

test_that("unsupported residual engines are not simplified for bootstrap", {
  skip_if_not_installed("nlme")
  m <- nlme::lme(distance~age,random=~1|Subject,data=nlme::Orthodont,
                 correlation=nlme::corCAR1(form=~age|Subject))
  expect_error(suppressWarnings(mixed_boot(m,B=2)),"no covariance fallback")
})

test_that("known pseudoreplication risk blocks even warn mode before simulation", {
  skip_if_not_installed("lme4")
  d <- data.frame(plot=rep(1:2,each=10),A=rep(c("a","b"),each=10),y=seq_len(20))
  m <- suppressWarnings(mixed_fit(y~A+(1|plot),d,design=list(randomization=list(A="plot")),design_action="warn"))
  expect_error(suppressWarnings(mixed_boot(m,B=2)),"unresolved experimental-unit or stratum risk")
})
