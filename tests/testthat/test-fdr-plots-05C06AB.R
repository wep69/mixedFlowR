test_that("pooled FDR uses all raw P values once", {
  p <- c(.001,.02,.5,.03,.9,.05)
  for(method in c("BH","BY","holm","bonferroni")) expect_equal(.mf_pool_p(p,method),stats::p.adjust(p,method))
  expect_error(.mf_pool_p(c(.01,NA),"BH"),"full pool")
  expect_error(.mf_pool_p(p,"tukey"),"Unsupported")
})

test_that("audited contrasts distinguish within and pooled FDR", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("lmerTest")
  m <- .mf_test_factorial()
  z <- mixed_contrasts(m,factor="B",by=c("A","C"),adjust="BY",family_scope="pooled")
  expect_equal(z$p.value,stats::p.adjust(z$p_raw,"BY"))
  expect_equal(z$p_within,unname(unsplit(lapply(split(z$p_raw,z$family),stats::p.adjust,method="BY"),z$family)))
  expect_true(all(z$adjust_n==nrow(z))); expect_true(all(z$interval_scope=="pointwise")); expect_true(all(z$error_control=="FDR"))
  expect_error(mixed_contrasts(m,factor="B",by="A",adjust="tukey",family_scope="pooled"),"Pooled")
})

test_that("FDR letters reproduce adjusted pairwise decisions", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("lmerTest"); skip_if_not_installed("multcompView")
  z <- mixed_cld(.mf_test_factorial(),factors=c("A","B","C"),adjust="BY")
  q <- attr(z,"contrasts")
  for(id in unique(q$family)) {
    t <- q[q$family==id,]; expect_equal(t$p.value,stats::p.adjust(t$p_raw,"BY"))
    k <- match(t$factor[1],c("A","B","C")); cell <- z[z[[paste0("family_",k)]]==id,]
    token <- setNames(strsplit(cell[[paste0("letter_",k)]]," ",fixed=TRUE),as.character(cell[[t$factor[1]]]))
    expect_equal(vapply(seq_len(nrow(t)),function(i) length(intersect(token[[t$level1[i]]],token[[t$level2[i]]]))>0,logical(1)),t$p.value>=.05)
  }
})

test_that("main and triple factorial figures preserve inference and analyzed records", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("lmerTest"); skip_if_not_installed("multcompView")
  m <- .mf_test_factorial()
  p <- mixed_plot(m,"main",x="A",language="en")
  expect_s3_class(p,"ggplot"); expect_equal(nrow(attr(p,"mixedflow_plot_audit")$means),2L)
  for(style in c("point","bar","boxplot","violin")) {
    p <- mixed_plot(m,"factorial",factors=c("A","B","C"),x="B",style=style)
    a <- attr(p,"mixedflow_plot_audit"); expect_equal(nrow(a$observed),nrow(.mf_factorial_data(m)))
    expect_equal(a$facets,c("A","C")); expect_equal(nrow(a$means),12L)
    expect_true(all(c("letter_1","letter_2","letter_3") %in% names(a$means)))
    expect_equal(nrow(ggplot2::ggplot_build(p)$layout$layout),4L)
  }
})

test_that("Poisson raw observations cannot be plotted on the log link", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView")
  g <- .mf_test_factorial(count=TRUE)
  expect_error(mixed_plot(g,"factorial",factors=c("A","B"),scale="link"),"different scales")
  p <- mixed_plot(g,"factorial",factors=c("A","B"),scale="response")
  expect_equal(attr(p,"mixedflow_plot_audit")$inference$test_scale,"link")
})
