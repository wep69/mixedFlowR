test_that('batch refuses hypothesis specification changes across responses', {
  skip_if_not_installed('withr')
  d<-data.frame(y=1:8,z=2:9,A=factor(rep(1:2,4)),id=factor(1:8))
  des<-list(randomization=list(A='id'))
  expect_error(mixed_batch(d,c('y','z'),y~A+(1|id),des,'A',response_args=list(z=list(fit=list(random=~1|id)))), 'cannot change')
  expect_error(mixed_batch(d,c('y','z'),y~A+z+(1|id),des,'A'), 'no response columns')
  expect_error(mixed_batch(d,c('y','z'),y~A+(1|id),des,'A',response_args=list(z=list(anova=list(ddf='backend')))), 'explicit standardized')
})
test_that('term-scoped families retain failed responses and all declared hypotheses', {
  z<-data.frame(response=rep(c('y','z','w'),each=2),term=rep(c('A','B'),3),p_raw=c(.01,.04,NA,.02,.03,.05))
  a<-.mf_batch_pool(z,'BY','term',.05);expect_equal(a$family_n,rep(3L,6));expect_true(all(is.na(a$p_across[a$term=='A'])))
  expect_equal(a$p_across[a$term=='B'],p.adjust(z$p_raw[z$term=='B'],'BY'));expect_true(all(a$decision[a$term=='A']=='withheld'))
})
