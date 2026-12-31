test_that("subsamples do not inflate declared whole-plot replication", {
  d <- expand.grid(block=1:4, A=c("a","b"), B=c("x","y"), time=1:3)
  d$y <- seq_len(nrow(d)); d$wp <- interaction(d$block,d$A)
  d$sp <- interaction(d$wp,d$B)
  a <- mixed_design_audit(d,"y",block="block",whole="A",sub="B",subject="sp",time="time",
    randomization=list(A="wp", B="sp"))
  expect_equal(unname(a$replication_by_treatment$A$replication$n_units), c(4,4))
  expect_equal(unname(a$replication_by_treatment$B$replication$n_units), c(8,8))
  expect_true(a$replication_by_treatment$A$repeated_within_cluster)
  expect_false(a$replication_by_treatment$A$unreplicated)
  expect_length(a$measurement_keys$duplicate_rows,0)
})

test_that("one unit per treatment is not rescued by many observations", {
  d <- data.frame(plot=rep(1:2,each=10), A=rep(c("a","b"),each=10), y=1:20)
  a <- mixed_design_audit(d,"y",randomization=list(A="plot"))
  expect_true(a$replication_by_treatment$A$unreplicated)
  expect_error(mixed_fit(y~A+(1|plot),d,design=list(randomization=list(A="plot")),
    design_action="error"),"Declared design requires review")
})

test_that("missing responses do not count as observed replication", {
  d <- data.frame(plot=1:4,A=rep(c("a","b"),each=2),y=c(1,NA,3,4))
  a <- mixed_pseudorep(d,"y","plot","A",quiet=TRUE)
  expect_equal(unname(a$replication$n_units),c(1,2))
  expect_true(a$unreplicated)
  d$plot[1] <- NA
  expect_error(mixed_pseudorep(d,"y","plot","A"),"Missing identifiers")
})

test_that("assignment conflict, three axes and duplicate keys are explicit", {
  d <- expand.grid(plot=1:4,time=1:2,depth=1:2,position=1:2)
  d$A <- ifelse(d$plot<3,"a","b"); d$y <- seq_len(nrow(d))
  args <- list(response="y",subject="plot",repeat_axes=c("time","depth","position"),randomization=list(A="plot"))
  a <- do.call(mixed_design_audit,c(list(data=d),args))
  expect_length(a$measurement_keys$duplicate_rows,0)
  a2 <- do.call(mixed_design_audit,c(list(data=rbind(d,d[1,])),args))
  expect_length(a2$measurement_keys$duplicate_rows,2)
  d$A[1] <- "b"
  a3 <- do.call(mixed_design_audit,c(list(data=d),args))
  expect_true(a3$replication_by_treatment$A$assignment_conflict)
  expect_error(mixed_design_audit(d,"y",repeat_axes="time",randomization=list(A=c("plot","time"))),"Measurement axes")
})

test_that("composite keys distinguish local plot labels", {
  d <- expand.grid(block=1:4,plot=1:2,time=1:2)
  d$A <- ifelse(d$plot==1,"a","b"); d$y <- seq_len(nrow(d))
  z <- mixed_pseudorep(d,"y",c("block","plot"),"A",quiet=TRUE)
  expect_equal(unname(z$replication$n_units),c(4,4))
})
