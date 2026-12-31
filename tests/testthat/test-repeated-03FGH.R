test_that("bilingual notes preserve numeric table and do not invent degrees of freedom", {
  skip_if_not_installed("lme4")
  d <- mixed_data("longitudinal")
  m <- mixed_fit(height~time+(1|subject),d)
  a <- mixed_table(m,"fixed"); b <- mixed_table(m,"fixed",language="pt")
  expect_equal(a$estimate,b$estimate)
  expect_true(any(grepl("não identificado",attr(b,"interpretation"),fixed=TRUE)))
  expect_true(any(grepl("reference levels",attr(mixed_table(m,"fixed",language="en"),"interpretation"))))
  expect_null(attr(mixed_table(m,"fixed",language="pt",notes=FALSE),"interpretation"))
})

test_that("three measurement axes are not independent units", {
  d <- expand.grid(plot=1:4,time=1:3,depth=c(10,30),position=1:2)
  d$A <- factor(ifelse(d$plot<3,"a","b")); d$y <- seq_len(nrow(d))
  a <- mixed_design_audit(d,"y",subject="plot",repeat_axes=c("time","depth","position"),
    axis_types=c(time="time",depth="space",position="space"),randomization=list(A="plot"))
  expect_equal(a$replication_by_treatment$A$replication$n_units,c(2,2))
  expect_equal(a$multidimensional$support$n_cells,rep(12L,4))
  expect_equal(a$multidimensional$axes$min_gap,c(1,20,1))
  d$time[d$time==3] <- 5
  a <- mixed_design_audit(d,"y",subject="plot",repeat_axes=c("time","depth","position"),
    axis_types=c(time="time",depth="space",position="space"))
  expect_false(a$multidimensional$axes$regular[1])
})

test_that("technical replicate IDs do not legitimize duplicate biological visits", {
  d <- expand.grid(plot=1:4,time=1:2,tech=1:2); d$y<-seq_len(nrow(d)); d$A<-factor(d$plot%%2)
  a <- mixed_design_audit(d,"y",subject="plot",time="time",measurement_id="tech",randomization=list(A="plot"))
  expect_length(a$measurement_keys$duplicate_rows,nrow(d))
  expect_length(a$multidimensional$technical_duplicate_rows,0)
  expect_error(mixed_design_audit(d,"y",subject="plot",time="time",measurement_id="tech",randomization=list(A=c("plot","tech"))),"Measurement axes")
})

test_that("observed nesting and crossing are distinguished", {
  d <- expand.grid(block=1:3,A=1:2,B=1:2,time=1:2); d$wp<-interaction(d$block,d$A); d$sp<-interaction(d$wp,d$B); d$y<-1:nrow(d)
  a<-mixed_design_audit(d,"y",subject="sp",time="time",unit_strata=list(block="block",whole="wp",sub="sp",strip="B"))
  r<-a$multidimensional$stratum_relations
  expect_equal(r$relation[r$first=="whole"&r$second=="sub"],"second_nested_in_first")
  expect_equal(r$relation[r$first=="whole"&r$second=="strip"],"crossed_or_partial")
})

test_that("strict design check does not let a block replace a repeated subject", {
  skip_if_not_installed("lme4")
  d<-mixed_data("longitudinal"); d$block<-factor(rep(1:3,length.out=nrow(d)))
  design<-list(subject="subject",time="time",randomization=list(treatment="subject"))
  expect_error(mixed_fit(height~treatment*time+(1|block),d,design=design,design_action="error"),"Required grouping partition")
  a<-mixed_fit(height~treatment*time+(1|subject),d,design=design,design_action="error")
  expect_true(all(a$audit$stratum_check$status=="group_partition_present"))
})

test_that("temporal guard rejects duplicate visits and compressed calendar", {
  d <- data.frame(y=1:6,subject=rep(1:2,each=3),time=rep(c(0,1,3),2))
  expect_error(mixed_ar1(d,"y","time","time","subject",engine="glmmTMB"),"compress")
  d$time[1]<-0.5
  expect_error(mixed_ar1(d,"y","time","time","subject"),"integer")
  d$time[1]<-1
  expect_error(mixedFlowR:::.mf_temporal_guard(d,"time","subject",FALSE),"Duplicate group-time")
})

test_that("CAR1 preserves actual irregular time and matches native likelihood", {
  skip_if_not_installed("nlme")
  d<-mixed_data("longitudinal"); d$time<-d$time^2/3
  a<-mixed_car1(d,"height","treatment*time","time","subject",REML=FALSE)
  b<-nlme::lme(height~treatment*time,data=d,random=~1|subject,correlation=nlme::corCAR1(form=~time|subject),method="ML")
  expect_equal(as.numeric(logLik(a$model)),as.numeric(logLik(b)),tolerance=1e-7)
  expect_equal(a$specification$level,"residual")
})

test_that("nested nlme correlation grouping preserves globally unique subjects", {
  d<-expand.grid(block=1:3,subject=1:2,time=1:3)
  expect_error(mixedFlowR:::.mf_temporal_formula(d,"time","subject",c("block","subject")),"globally unique")
  d$subject<-interaction(d$block,d$subject)
  f<-mixedFlowR:::.mf_temporal_formula(d,"time","subject",c("block","subject"))
  expect_equal(all.vars(f),c("time","block","subject"))
})
