# Candidate checks to be executed in the final local R validation.
.mf_triple_fixture <- function() {
  set.seed(913)
  d <- expand.grid(time=0:2,depth=1:2,position=1:2,B=factor(0:1),A=factor(0:1),block=factor(1:6))
  d$whole <- interaction(d$block,d$A,drop=TRUE)
  d$plot <- interaction(d$whole,d$B,drop=TRUE)
  d$y <- 8 + as.integer(d$A)+.2*d$time+rnorm(6)[d$block]+rnorm(12)[d$whole]+rnorm(nrow(d))
  des <- list(block="block",whole="A",sub="B",subject="plot",repeat_axes=c("time","depth","position"),axis_types=c(time="time",depth="space",position="space"),randomization=list(A="whole",B="plot"),unit_strata=list(block="block",whole="whole"))
  list(d=d,design=des)
}

test_that("three-axis key preserves whole plot and subplot randomization", {
  z <- .mf_triple_fixture(); d<-z$d
  a <- mixedFlowR:::.mf_prepare_separable(d,"y","A*B+time+depth+position",z$design$repeat_axes,"plot",c("ar1","ar1","ar1"),c("block","whole"),z$design)
  expect_equal(as.character(a$data$.mf_pair),as.character(d$plot))
  expect_equal(a$coordinate_dimension,12)
  expect_equal(a$covariance_parameters,6)
  expect_equal(a$support$axis,z$design$repeat_axes)
  expect_match(paste(deparse(a$rcov),collapse=" "),"ar1m\\(.mf_axis1\\).*ar1m\\(.mf_axis2\\).*ar1m\\(.mf_axis3\\).*ism\\(.mf_pair\\)")
  expect_equal(as.numeric(a$audit$replication_by_treatment$A$replication$n_units),c(6,6))
  expect_equal(as.numeric(a$audit$replication_by_treatment$B$replication$n_units),c(12,12))
  set.seed(14); j<-sample(seq_len(nrow(d)))
  b <- mixedFlowR:::.mf_prepare_separable(d[j,],"y","A*B+time+depth+position",z$design$repeat_axes,"plot",rep("ar1",3),c("block","whole"),z$design)
  expect_equal(as.character(b$data$.mf_pair),as.character(a$data$.mf_pair[j]))
  expect_equal(b$support,a$support)
})

test_that("three-axis preflight rejects missing strata, duplicated keys and ambiguous specifications", {
  z <- .mf_triple_fixture(); d<-z$d
  prep <- function(x,groups=c("block","whole"),st=rep("ar1",3)) mixedFlowR:::.mf_prepare_separable(x,"y","A*B+time+depth+position",z$design$repeat_axes,"plot",st,groups,z$design)
  expect_error(prep(rbind(d,d[1,])),"Duplicate")
  expect_error(prep(d,groups="block"),"Required randomization or explicit random stratum")
  expect_error(prep(d,st=c("ar1","ar1")),"per axis")
  expect_error(prep(d[d$time!=1,]),"consecutive integer")
  expect_error(prep(d[d$block==1,]),"replication")
  expect_error(mixed_spatiotemporal(d,"y","A*B","time","plot",third_axis="position"),"requires second_axis")
  expect_error(mixed_spatiotemporal(d,"y","A*B","time","plot",family=poisson(),second_axis="depth",third_axis="position",axis_structures=rep("ar1",3),random_groups=c("block","whole"),design=z$design),"Gaussian identity")
})

test_that("matrix diagnostics separate positive definiteness and near-boundary warnings", {
  a <- mixedFlowR:::.mf_cov_matrix_screen(diag(2))
  expect_true(a$positive_definite); expect_false(a$near_boundary)
  expect_equal(a$condition_number,1)
  b <- mixedFlowR:::.mf_cov_matrix_screen(diag(c(1,1e-12)))
  expect_true(b$positive_definite); expect_true(b$near_boundary)
  expect_false(mixedFlowR:::.mf_cov_matrix_screen(matrix(1,2,2))$positive_definite)
  expect_error(mixedFlowR:::.mf_cov_matrix_screen(matrix(c(1,0,2,1),2)),"symmetric")
})

test_that("nlme native conditional matrices agree with getVarCov and comparison is descriptive", {
  skip_if_not_installed("nlme")
  set.seed(555); d<-expand.grid(time=0:4,A=factor(0:1),block=factor(1:8)); d$id<-interaction(d$block,d$A,drop=TRUE)
  d$y<-5+.5*(d$A=="1")+.2*d$time+rnorm(nlevels(d$id),sd=1.4)[d$id]+rnorm(nrow(d),sd=.4)
  des<-list(whole="A",subject="id",repeat_axes="time",randomization=list(A="id"),unit_strata=list(id="id"))
  a<-mixed_fit(y~A+time,d,engine="nlme",random=~1|id,design=des)
  b<-mixed_fit(y~A+time,d,engine="nlme",random=~1|id,correlation=nlme::corAR1(form=~time|id),design=des)
  dg<-mixed_diagnose(b,covariance=TRUE)$covariance
  expect_equal(dg$status,"native_conditional_blocks")
  g<-names(dg$matrices)[1]; ref<-nlme::getVarCov(b$model,individuals=g,type="conditional")
  if(is.list(ref)) ref<-ref[[1L]]
  expect_equal(dg$matrices[[g]],as.matrix(ref))
  expect_true(all(dg$screen$positive_definite))
  cc<-mixed_compare(iid=a,AR=b,method="covariance-information")
  expect_equal(cc$AIC,c(AIC(a$model),AIC(b$model)))
  expect_equal(min(cc$delta_AIC),0); expect_false("p.value" %in% names(cc))
  expect_equal(mixed_diagnose(b,covariance=TRUE,max_dim=2)$covariance$status,"unavailable")
  c<-mixed_fit(y~A,d,engine="nlme",random=~1|id,design=des)
  expect_error(mixed_compare(a,c,method="covariance-information"),"fixed effects|fixed design")
})

test_that("native triple sommer covariance remains an explicitly uncertified inference route", {
  skip_if_not_installed("sommer",minimum_version="4.5.32")
  skip_if_not_installed("enhancer")
  z <- .mf_triple_fixture(); d<-z$d
  fit <- function(dat) mixed_spatiotemporal(dat,"y","A*B+time+depth+position","time","plot",second_axis="depth",third_axis="position",axis_structures=rep("ar1",3),random_groups=c("block","whole"),design=z$design)
  a<-fit(d)
  expect_s3_class(a$model,"mmes")
  expect_error(mixedFlowR:::.mf_inference_design(a,"error"),"analysis_units_unverified")
  ad<-mixed_diagnose(a,covariance=TRUE)$covariance
  expect_equal(ad$status,"native_coordinate_matrix")
  expect_equal(dim(ad$matrix),c(12L,12L))
  ref<-sommer::covmatrix_mmes(a$model,term=length(a$model$covStruct),se=FALSE)
  expect_equal(ad$matrix,ref$covariance)
  set.seed(144); b<-fit(d[sample(seq_len(nrow(d))),])
  bd<-mixed_diagnose(b,covariance=TRUE)$covariance
  expect_equal(ad$matrix,bd$matrix,tolerance=1e-4)
})
