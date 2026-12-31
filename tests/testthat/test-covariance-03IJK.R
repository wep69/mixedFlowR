# Candidate tests, executed only in the final local R validation.
.mf_dual_fixture <- function() {
  set.seed(712)
  d <- expand.grid(block=factor(1:5),A=factor(1:2),time=0:2,depth=1:3)
  d$plot <- interaction(d$block,d$A,drop=TRUE)
  d$y <- 12 + as.integer(d$A) + .2*d$time + rnorm(5)[d$block] + rnorm(nrow(d))
  design <- list(block="block",whole="A",subject="plot",repeat_axes=c("time","depth"),
                 axis_types=c(time="time",depth="space"),randomization=list(A="plot"),unit_strata=list(block="block"))
  list(d=d,design=design)
}

test_that("variance and dispersion specifications cannot be silently combined", {
  d <- mixed_data("longitudinal")
  expect_error(mixed_heterogeneity(height~time,d,~1|subject),"exactly one")
  expect_error(mixed_heterogeneity(height~time,d,~1|subject,"treatment",engine="glmmTMB",dispformula=~time),"not interchangeable")
  expect_error(mixed_heterogeneity(height~time,d,~1|subject,"missing"),"Invalid or unknown")
})

test_that("joint variance strata and native nlme variance functions retain their level", {
  skip_if_not_installed("nlme")
  d <- mixed_data("longitudinal"); d$visit <- factor(d$time%%2)
  a <- mixed_heterogeneity(height~treatment*time,d,~1|subject,c("treatment","visit"))
  b <- nlme::lme(height~treatment*time,d,random=~1|subject,weights=nlme::varIdent(form=~1|treatment*visit))
  expect_equal(as.numeric(logLik(a$model)),as.numeric(logLik(b)),tolerance=1e-5)
  expect_equal(a$specification$variance_level,"residual")
  c <- mixed_heterogeneity(height~treatment*time,d,~1|subject,variance_function=nlme::varIdent(form=~1|treatment))
  expect_s3_class(c$model,"lme")
})

test_that("spatial preprocessing uses explicit fields and fixed anisotropy", {
  d <- expand.grid(field=factor(1:2),x=1:3,y=1:3)
  a <- mixedFlowR:::.mf_spatial_prepare(d,"x","y","field",c(2,1),0)
  expect_equal(a$data$.mf_x,d$x/2)
  expect_equal(a$data$.mf_y,as.numeric(d$y))
  expect_error(mixedFlowR:::.mf_spatial_prepare(d[c(1,1,2:18),],"x","y","field",c(1,1),0),"Duplicate")
  expect_error(mixedFlowR:::.mf_spatial_prepare(d,"x","y","field",c(0,1),0),"positive")
})

test_that("spatial nlme uses explicit residual grouping and correlation", {
  skip_if_not_installed("nlme")
  set.seed(421)
  d <- expand.grid(field=factor(1:6),x=1:4,y=1:4)
  d$z <- rnorm(nrow(d)) + rnorm(6)[d$field]
  a <- mixed_spatial_covariance(d,"z","x+y","x","y",engine="nlme",group="field",random=~1|field,structure="exp")
  b <- nlme::lme(z~x+y,d,random=~1|field,correlation=nlme::corExp(form=~x+y|field))
  expect_equal(as.numeric(logLik(a$model)),as.numeric(logLik(b)),tolerance=1e-5)
  expect_equal(a$specification$spatial$level,"residual")
})

test_that("separable specification uses two factors and an explicit pairing key", {
  z <- .mf_dual_fixture(); d <- z$d
  a <- mixedFlowR:::.mf_prepare_separable2(d,"y","A*time+depth",c("time","depth"),"plot",c("ar1","us"),"block",z$design)
  expect_equal(as.character(a$data$.mf_pair),as.character(d$plot))
  expect_match(paste(deparse(a$rcov),collapse=" "),"ar1m\\(.mf_axis1\\).*usm\\(.mf_axis2\\).*ism\\(.mf_pair\\)")
  expect_equal(nrow(a$data),nrow(d))
  expect_error(mixedFlowR:::.mf_prepare_separable2(d,"y","A*time+depth",c("time","depth"),"plot",c("ar1","us"),character(0),z$design),"Required randomization or explicit random stratum")
})

test_that("separable guards reject duplicate keys, compressed calendars and absent replication", {
  z <- .mf_dual_fixture(); d <- z$d
  prepare <- function(x) mixedFlowR:::.mf_prepare_separable2(x,"y","A*time+depth",c("time","depth"),"plot",c("ar1","us"),"block",z$design)
  expect_error(prepare(rbind(d,d[1,])),"Duplicate")
  expect_error(prepare(d[d$time!=1,]),"consecutive integer")
  expect_error(prepare(d[d$block==1,]),"replication")
  expect_error(mixed_spatiotemporal(d,"y","A*time+depth","time","plot",family=poisson(),second_axis="depth",axis_structures=c("ar1","us"),random_groups="block",design=z$design),"Gaussian identity")
})

test_that("separable native sommer fit remains an unverified inference candidate", {
  skip_if_not_installed("sommer",minimum_version="4.5.32")
  z <- .mf_dual_fixture(); d <- z$d
  a <- mixed_spatiotemporal(d,"y","A*time+depth","time","plot",second_axis="depth",axis_structures=c("ar1","ar1"),random_groups="block",design=z$design)
  expect_s3_class(a$model,"mmes")
  expect_equal(a$specification$covariance,"separable_Kronecker")
  expect_error(mixedFlowR:::.mf_inference_design(a,"error"),"analysis_units_unverified")
})
