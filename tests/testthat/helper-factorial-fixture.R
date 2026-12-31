.mf_test_factorial <- function(empty=FALSE, count=FALSE) {
  set.seed(431)
  d <- expand.grid(block=factor(seq_len(10)), A=factor(c("a-1","a-2")), B=factor(1:3), C=factor(1:2))
  d$wp <- interaction(d$block,d$A); d$sp <- interaction(d$wp,d$B)
  eta <- 3 + .15*(d$A=="a-2") + .1*as.integer(d$B) + .2*(d$C=="2") + rnorm(10,0,.3)[d$block] + rnorm(nlevels(d$wp),0,.25)[d$wp] + rnorm(nlevels(d$sp),0,.2)[d$sp]
  d$y <- if(count) rpois(nrow(d),exp(eta)) else eta+rnorm(nrow(d),0,.2)
  d$plot <- interaction(d$sp,d$C)
  if(empty) d <- d[!(d$A=="a-2" & d$B=="3" & d$C=="2"),]
  des <- list(block="block",whole="A",sub="B",randomization=list(A="wp",B="sp",C="plot"),unit_strata=list(block="block",whole="wp",sub="sp"))
  # The Poisson fixture needs more optimizer evaluations than the glmer
  # default: with defaults lme4 stops with a max|grad| convergence
  # warning (gradient 0.0047 vs tol 0.002) at the same log likelihood,
  # and the package correctly withholds factorial inference then.
  # bobyqa with a larger evaluation budget converges cleanly.
  if(count) mixed_fit(y~A*B*C+(1|block)+(1|wp)+(1|sp),d, family=stats::poisson(),design=des,
                      control=lme4::glmerControl(optimizer="bobyqa",optCtrl=list(maxfun=2e5)))
  else mixed_fit(y~A*B*C+(1|block)+(1|wp)+(1|sp),d, family=stats::gaussian(),design=des)
}

