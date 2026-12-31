test_that("planned vectors are aligned by names and distinguish orthogonality", {
  a <- .mf_contrast_plan(list(x=c(c=0,a=1,b=-1),y=c(a=1,b=1,c=-2)),c("a","b","c"))
  expect_true(a$orthogonal); expect_equal(a$rank,2L); expect_equal(unname(a$W[1,]),c(1,-1,0))
  b <- .mf_contrast_plan(list(x=c(a=1,b=-1,c=0),y=c(a=1,b=0,c=-1)),c("a","b","c"))
  expect_false(b$orthogonal)
  expect_error(.mf_contrast_plan(list(x=c(1,-1,0)),c("a","b","c")),"name every")
  expect_error(.mf_contrast_plan(list(x=c(a=1,b=1,c=0)),c("a","b","c")),"sum to zero")
  expect_error(.mf_contrast_adjust("planned","tukey"),"complete pairwise")
  expect_error(.mf_contrast_adjust("pairwise","dunnettx"),"single-control")
})

test_that("shared subject support uses global IDs, not local level codes", {
  d <- data.frame(plot=c("p1","p2","p3","p4"),visit=factor(c("v1","v1","v2","v2")))
  m <- data.frame(visit=factor(c("v1","v2")))
  a <- list(roles=c(subject="plot"),repeat_axes="visit",randomization=list())
  s <- .mf_factorial_support(d,m,"visit","visit",a)
  expect_equal(s$units,c(2L,2L)); expect_equal(.mf_min_shared_subjects(s$ids,matrix(c(1,-1),1)),0L)
  d$plot <- c("p1","p2","p1","p2")
  s <- .mf_factorial_support(d,m,"visit","visit",a)
  expect_equal(.mf_min_shared_subjects(s$ids,matrix(c(1,-1),1)),2L)
})

test_that("audited Tukey contrasts match native emmeans per slice", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("lmerTest")
  m <- .mf_test_factorial()
  z <- mixed_contrasts(m,factor="B",by=c("A","C"),ddf="satterthwaite")
  p <- as.data.frame(summary(emmeans::contrast(emmeans::emmeans(m$model,~B|A*C,lmer.df="satterthwaite"),"pairwise",adjust="tukey")))
  expect_equal(nrow(z),12L); expect_equal(sort(z$p.value),sort(p$p.value),tolerance=1e-8)
  expect_equal(sort(z$df),sort(p$df),tolerance=1e-6)
  expect_true(all(z$adjust=="tukey")); expect_equal(nrow(attr(z,"families")),4L)
})

test_that("planned nonorthogonal families use Holm or explicit Bonferroni", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans")
  m <- .mf_test_factorial()
  w <- list(c1=setNames(c(1,-1,0),1:3),c2=setNames(c(1,0,-1),1:3))
  for(adj in c("holm","bonferroni")) {
    z <- mixed_contrasts(m,factor="B",by=c("A","C"),method=w,adjust=adj,ddf="asymptotic")
    expect_false(any(attr(z,"families")$coefficient_orthogonal))
    for(f in unique(z$family)) { i <- z$family==f; expect_equal(z$p.value[i],p.adjust(z$p_raw[i],adj),tolerance=1e-8) }
    expect_equal(length(attr(z,"contrast_covariance")),4L)
    expect_true(all(z$interval_scope==if(adj=="holm") "pointwise" else "backend_simultaneous"))
  }
  expect_error(mixed_contrasts(m,factor="B",method=w,adjust="tukey",ddf="asymptotic"),"complete pairwise")
})

test_that("control contrasts use explicit control and deterministic seed", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("withr")
  m <- .mf_test_factorial()
  z <- mixed_contrasts(m,factor="B",by=c("A","C"),method="dunnett",control="2",ddf="asymptotic",seed=42)
  q <- mixed_contrasts(m,factor="B",by=c("A","C"),method="dunnett",control="2",ddf="asymptotic",seed=42)
  expect_equal(z$p.value,q$p.value); expect_true(all(z$adjust=="mvt")); expect_equal(nrow(z),8L)
  expect_true(all(vapply(attr(z,"coefficients"),function(W) all(W[,"2"]==-1),logical(1))))
  expect_error(mixed_contrasts(m,factor="B",method="dunnett",ddf="asymptotic"),"control")
})

test_that("repeated letters and contrasts count subjects, not visits", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  set.seed(23)
  d <- expand.grid(plot=factor(1:16),visit=factor(1:3)); d$A <- factor(ifelse(as.integer(d$plot)<=8,"a","b"))
  d$y <- 2+.2*as.integer(d$visit)+rnorm(16)[d$plot]+rnorm(nrow(d),sd=.2)
  m <- mixed_fit(y~A*visit+(1|plot),d,design=list(subject="plot",repeat_axes="visit",axis_types=c(visit="categorical"),randomization=list(A="plot")))
  a <- mixed_cld(m,factors=c("A","visit"),ddf="asymptotic")
  f <- attr(a,"families"); expect_true(all(f$min_shared_subjects[f$factor=="visit"]==8L))
  z <- mixed_contrasts(m,factor="visit",by="A",ddf="asymptotic")
  expect_true(all(z$min_units==8L & z$min_shared_subjects==8L))
})

test_that("audited route blocks absent experimental units and empty cells", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans")
  m <- .mf_test_factorial(empty=TRUE)
  expect_error(mixed_contrasts(m,factor="B",by=c("A","C"),ddf="asymptotic"),"nonestimable|replicated")
  d <- mixed_data("splitplot"); m <- mixed_fit(yield~variety*nitrogen+(1|block),d)
  expect_error(mixed_contrasts(m,factor="variety",ddf="asymptotic"),"Experimental-unit audit")
})
