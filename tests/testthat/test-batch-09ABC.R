test_that("declared pools use raw P values and preserve complete families", {
  z<-data.frame(response=rep(c("Y","Z"),each=2),term=rep(c("A","B"),2),p_raw=c(.01,.04,.03,.5))
  for(m in c("BH","BY","holm","bonferroni")) {
    a<-.mf_batch_pool(z,m,"global",.05)
    expect_equal(a$p_across,stats::p.adjust(z$p_raw,m)); expect_equal(a$family_n,rep(4L,4))
  }
  b<-.mf_batch_pool(z,"BY","term",.05)
  expect_equal(b$p_across[c(1,3)],stats::p.adjust(z$p_raw[c(1,3)],"BY"))
})

test_that("incomplete families never shrink or generate adjusted decisions", {
  z<-data.frame(response=rep(c("Y","Z"),each=2),term=rep(c("A","B"),2),p_raw=c(.001,.01,NA,.03))
  a<-.mf_batch_pool(z,"BH","global",.05); expect_true(all(is.na(a$p_across))); expect_true(all(a$decision=="withheld"))
  b<-.mf_batch_pool(z,"BH","term",.05); expect_true(all(is.na(b$p_across[c(1,3)]))); expect_equal(b$family_valid[c(1,3)],c(1L,1L))
  expect_equal(b$p_across[c(2,4)],stats::p.adjust(z$p_raw[c(2,4)],"BH"))
})

test_that("omnibus extraction respects exact term names and rejects ambiguous columns", {
  a<-data.frame(F=c(2,3),check.names=FALSE,row.names=c("B","A")); a[["Pr(>F)"]]<-c(.1,.02)
  expect_equal(.mf_batch_p(a,c("A","B","C")),c(.02,.1,NA))
  a$p.value<-c(.1,.02); expect_error(.mf_batch_p(a,"A"),"Unique raw")
})

.mf_batch_fixture <- function() {
  set.seed(91); d<-expand.grid(block=factor(1:12),A=factor(c("a","b")),B=factor(1:3))
  d$wp<-interaction(d$block,d$A); d$plot<-interaction(d$wp,d$B)
  d$y<-10+as.integer(d$A)+.4*as.integer(d$B)+rnorm(12,0,1)[d$block]+rnorm(nlevels(d$wp),0,.8)[d$wp]+rnorm(nrow(d),0,.3)
  d$z<-2*d$y+rnorm(nrow(d),0,.1); d$bad<-NA_real_
  list(data=d,design=list(block="block",whole="A",sub="B",randomization=list(A="wp",B="plot"),unit_strata=list(block="block",whole="wp")))
}

test_that("batch continues after response failure and preserves the model and audit", {
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest"); skip_if_not_installed("withr")
  x<-.mf_batch_fixture(); b<-mixed_batch(x$data,c("y","bad","z"),y~A*B+(1|block)+(1|wp),x$design,c("A","B"),allow_singular=TRUE)
  expect_identical(b$ledger$response,c("y","bad","z")); expect_equal(nrow(b$tests),6L)
  expect_true(inherits(b$results$y$model,"mixedflow_fit")); expect_true(inherits(b$results$z$model,"mixedflow_fit")); expect_null(b$results$bad$model)
  expect_true(all(is.na(b$tests$p_across))); expect_true(all(b$tests$decision=="withheld")); expect_true(all(b$tests$family_n==6L))
  expect_equal(b$ledger$n_used[c(1,3)],rep(nrow(x$data),2)); expect_identical(b$results$y$ids,b$results$z$ids)
  expect_true(inherits(mixed_batch_plot(b,"significance"),"ggplot"))
})

test_that("missing experimental units block response inference, not the whole batch", {
  skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest"); skip_if_not_installed("withr")
  x<-.mf_batch_fixture(); x$data$z[x$data$A=="b" & x$data$block!="1"]<-NA_real_
  b<-mixed_batch(x$data,c("y","z"),y~A*B+(1|block)+(1|wp),x$design,"A",allow_singular=TRUE)
  expect_true(inherits(b$results$y$model,"mixedflow_fit")); expect_true(b$ledger$status[2]%in%c("fit_failed","inference_withheld")); expect_true(all(is.na(b$tests$p_across)))
})

test_that("within-response letters are not modified by across-response adjustment", {
  for(p in c("lme4","lmerTest","emmeans","multcompView","withr")) skip_if_not_installed(p)
  x<-.mf_batch_fixture(); args<-list(data=x$data,responses=c("y","z"),formula=y~A*B+(1|block)+(1|wp),design=x$design,terms=c("A","B"),factors=c("A","B"),allow_singular=TRUE)
  b<-do.call(mixed_batch,c(args,list(adjust_across="BY"))); a<-do.call(mixed_batch,c(args,list(adjust_across="holm")))
  expect_true(is.data.frame(b$results$y$factorial)); expect_equal(b$results$y$factorial,a$results$y$factorial)
  expect_equal(b$tests$p_across,stats::p.adjust(b$tests$p_raw,"BY"))
  w<-mixed_batch_table(b,"factorial",layout="wide"); expect_true(all(c("y__letter_1","z__letter_1")%in%names(w)))
  expect_true(inherits(mixed_batch_plot(b,"forest"),"ggplot"))
})

test_that("batch workbook indexes failed and successful responses", {
  for(p in c("openxlsx","lme4","lmerTest","withr")) skip_if_not_installed(p)
  x<-.mf_batch_fixture(); b<-mixed_batch(x$data,c("y","bad"),y~A*B+(1|block)+(1|wp),x$design,"A",allow_singular=TRUE)
  f<-tempfile(fileext=".xlsx"); on.exit(unlink(f))
  mixed_batch_table(b,"tests",format="excel",file=f)
  expect_true(all(c("Results","FullResults","ResponseIndex","Source_001","Source_002")%in%openxlsx::getSheetNames(f)))
  expect_equal(openxlsx::read.xlsx(f,sheet="ResponseIndex")$response,c("y","bad"))
})
