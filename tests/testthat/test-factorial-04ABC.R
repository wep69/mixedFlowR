test_that("three alphabets preserve each individual family and its contrast decisions", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView"); skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest")
  m <- .mf_test_factorial()
  z <- mixed_cld(m,factors=c("A","B","C"),ddf="satterthwaite")
  f <- attr(z,"families"); p <- attr(z,"contrasts")
  expect_equal(nrow(z),12L); expect_equal(nrow(f),16L); expect_equal(nrow(p),24L)
  expect_true(all(f$status=="letters_returned")); expect_true(all(p$df>0 & is.finite(p$df)))
  expect_true(all(grepl("^[a-z0-9 ]+$",z$letter_1))); expect_true(all(grepl("^[A-Z0-9 ]+$",z$letter_2)))
  expect_true(all(grepl("^[\u03b1-\u03c90-9 ]+$",z$letter_3)))
  for(i in seq_len(nrow(p))) {
    j <- match(p$factor[i],c("A","B","C")); s <- z[z[[paste0("family_",j)]]==p$family[i],]
    l <- s[[paste0("letter_",j)]]; names(l)<-as.character(s[[p$factor[i]]])
    share <- length(intersect(strsplit(l[[p$level1[i]]]," ",fixed=TRUE)[[1]],strsplit(l[[p$level2[i]]]," ",fixed=TRUE)[[1]]))>0L
    expect_identical(share,p$p.value[i]>=.05)
  }
  expect_true(all(z$units_1==10 & z$units_2==10 & z$units_3==10))
})

test_that("simple effect p values and df agree with native emmeans", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView"); skip_if_not_installed("lme4"); skip_if_not_installed("lmerTest")
  m <- .mf_test_factorial(); z <- mixed_cld(m,factors=c("A","B","C"),ddf="satterthwaite")
  p <- attr(z,"contrasts"); q <- as.data.frame(summary(emmeans::contrast(emmeans::emmeans(m$model,~A|B*C,lmer.df="satterthwaite"),"pairwise",adjust="tukey")))
  expect_equal(sort(p$p.value[p$factor=="A"]),sort(q$p.value),tolerance=1e-8)
  expect_equal(sort(p$df[p$factor=="A"]),sort(q$df),tolerance=1e-6)
})

test_that("missing cells withhold affected families and preserve complete slices", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView"); skip_if_not_installed("lme4")
  m <- .mf_test_factorial(empty=TRUE)
  z <- suppressWarnings(mixed_cld(m,factors=c("A","B","C"),ddf="asymptotic"))
  f <- attr(z,"families"); expect_true(any(f$status!="letters_returned")); expect_true(any(f$status=="letters_returned"))
  expect_true(all(is.na(z$.group[z$A=="a-2" & z$B=="3" & z$C=="2"])))
})

test_that("count response display differs from the tested link scale", {
  skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView"); skip_if_not_installed("lme4")
  m <- .mf_test_factorial(count=TRUE)
  z <- mixed_cld(m,factors=c("A","B","C"),scale="response")
  expect_identical(attr(z,"inference")$test_scale,"link")
  expect_true(all(is.infinite(attr(z,"contrasts")$df)))
  expect_true(any(c("rate","response") %in% names(z)))
  response_col <- intersect(c("rate","response"),names(z))[1L]
  expect_equal(z[[response_col]],exp(attr(z,"means_link")$emmean),tolerance=1e-8)
  y <- mixed_cld(m,factors=c("A","B","C"),scale="response",test_scale="response")
  expect_identical(attr(y,"inference")$test_scale,"response")
})

test_that("undeclared experimental units and unsupported switches are blocked", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  d <- mixed_data("splitplot"); m <- mixed_fit(yield~variety*nitrogen+(1|block),d)
  expect_error(mixed_cld(m,factors="variety"),"Experimental-unit audit")
  m <- .mf_test_factorial()
  expect_error(mixed_cld(m,factors=c("A","B","C","block")),"one to three")
  expect_error(mixed_cld(m,factors="A",emm_args=list(df=999)),"emm_args")
  expect_error(mixed_cld(m,factors="A",adjust="invalid"),"arg")
})

test_that("alphabet tokens beyond one alphabet remain distinguishable", {
  skip_if_not_installed("multcompView")
  n <- 30L; x <- matrix(TRUE,n,n,dimnames=list(as.character(seq_len(n)),as.character(seq_len(n)))); diag(x)<-FALSE
  for(j in 1:3) expect_equal(length(unique(.mf_factorial_letters(x,j))),n)
})
