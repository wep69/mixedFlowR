# Synthetic fixture for presentation tests only; no statistical estimates are claimed.
.mf_test_publication_grid <- function() {
  z<-data.frame(A=factor(c("A/1","A:2")),emmean=c(1.123456789,2.5),SE=c(.2,.3),df=c(Inf,Inf),lower.CL=c(.7,1.9),upper.CL=c(1.6,3.1),letter_1=c("a","b"),family_1="F001",units_1=4L,observations_1=12L)
  attr(z,"display_estimate_name")<-"emmean"
  attr(z,"families")<-data.frame(family="F001",status="letters_returned",factor="A")
  attr(z,"inference")<-list(factors="A",display_scale="link",test_scale="link",df_method="asymptotic",adjust="holm",alpha=.05,level=.95,family_scope="within",design_status="declared_not_model_certified")
  z
}

test_that("wide tables align by keys, retain precision and do not pool letters", {
  a<-.mf_test_publication_grid(); b<-a[2:1,]; b$emmean<-c(10,20)
  w<-mixed_table(list(Y=a,Z=b),"publication",layout="wide",language="en")
  expect_equal(w$Y__estimate,a$emmean); expect_equal(w$Z__estimate,c(20,10))
  expect_identical(w$Y__letter_1,c("a","b")); expect_identical(w$Z__letter_1,c("a","b"))
  expect_identical(attr(w,"source_tables")$Y,a)
  expect_true(any(grepl("no across-response adjustment",attr(w,"interpretation"),fixed=TRUE)))
})

test_that("missing response cells remain absent and duplicate keys fail", {
  a<-.mf_test_publication_grid(); b<-a[1,]; b$letter_1<-NA_character_
  w<-mixed_table(list(Y=a,Z=b),"publication",layout="wide")
  expect_identical(w$Z__grid_present,c(TRUE,FALSE)); expect_true(is.na(w$Z__estimate[2]))
  expect_true(all(is.na(w$Z__letter_1)))
  b<-a; b$A[2]<-b$A[1]; expect_error(mixed_table(list(Y=a,Z=b),"publication"),"unique audited")
  b<-a; ledger<-attr(b,"families"); ledger$status<-"withheld"; attr(b,"families")<-ledger
  expect_error(mixed_table(list(Y=a,Z=b),"publication"),"inconsistent")
})

test_that("long tables and column projections preserve source and keys", {
  a<-.mf_test_publication_grid()
  w<-mixed_table(list(Y=a,Z=a),"publication",columns=c("response","A","estimate","letter_1"))
  expect_equal(nrow(w),4L); expect_identical(names(w),c("response","A","estimate","letter_1"))
  expect_equal(attr(w,"full_table")$SE,rep(a$SE,2)); expect_error(mixed_table(list(Y=a),"publication",columns="estimate"),"retain all publication keys")
  expect_error(mixed_table(list(Y=a),"publication",adjust="BH"),"no fitting")
})

test_that("display formatting never rounds a small P value to zero in numeric data", {
  d<-data.frame(p.value=c(1e-9,.03,NA_real_),estimate=c(1.123456789,2,3))
  z<-mixed_table(d,"comparison"); expect_identical(z$p.value,d$p.value)
  shown<-.mf_table_display(z,3); expect_match(shown$p.value[1],"<"); expect_identical(shown$estimate,d$estimate)
})

test_that("markup notes are visible and HTML is escaped", {
  skip_if_not_installed("knitr",minimum_version="1.52")
  a<-.mf_test_publication_grid()
  k<-mixed_table(list(Y=a),"publication",format="html",caption="A & B <C>",language="en")
  expect_true(any(grepl("A &amp; B &lt;C&gt;",as.character(k),fixed=TRUE)))
  expect_true(any(grepl("no across-response adjustment",as.character(k),fixed=TRUE)))
  q<-mixed_table(list(Y=a),"publication",format="latex",caption="A & B",language="en")
  expect_true(any(grepl("A \\& B",as.character(q),fixed=TRUE)))
})

test_that("Excel export retains numeric values and documents nonfinite cells", {
  skip_if_not_installed("openxlsx")
  a<-.mf_test_publication_grid(); f<-tempfile(fileext=".xlsx"); on.exit(unlink(f))
  p<-mixed_table(list(Y=a),"publication",format="excel",file=f,layout="wide")
  expect_true(file.exists(p)); expect_true(all(c("Results","Notes","ResponseIndex","Source_001","families_001","Inference","CellStates")%in%openxlsx::getSheetNames(f)))
  w<-openxlsx::read.xlsx(f,sheet="Results",check.names=FALSE); expect_equal(w$Y__estimate,a$emmean,tolerance=1e-12)
  states<-openxlsx::read.xlsx(f,sheet="CellStates"); expect_true(any(states$column=="Y__df" & states$value=="Inf"))
  expect_error(mixed_table(list(Y=a),"publication",format="excel",file=f),"Output exists")
})

test_that("Word output contains editable tables and rejects oversized views", {
  skip_if_not_installed("officer"); skip_if_not_installed("flextable")
  a<-.mf_test_publication_grid(); f<-tempfile(fileext=".docx"); on.exit(unlink(f))
  expect_error(mixed_table(list(Y=a),"publication",format="word",file=f),"12 columns")
  p<-mixed_table(list(Y=a),"publication",format="word",file=f,columns=c("response","A","estimate","lower","upper","letter_1"),language="en")
  expect_true(file.exists(p)); expect_true("word/document.xml"%in%utils::unzip(f,list=TRUE)$Name)
  doc<-officer::docx_summary(officer::read_docx(f)); expect_true(any(doc$content_type=="table cell"))
})

test_that("factorial tables preserve actual CLD audit and model metadata", {
  skip_if_not_installed("lme4"); skip_if_not_installed("emmeans"); skip_if_not_installed("multcompView"); skip_if_not_installed("lmerTest")
  m<-.mf_test_factorial(); a<-mixed_table(m,"factorial",factors=c("A","B","C"),ddf="satterthwaite")
  b<-mixed_cld(m,factors=c("A","B","C"),ddf="satterthwaite")
  expect_identical(a$letter_3,b$letter_3); expect_equal(attr(a,"families"),attr(b,"families"))
  expect_true(length(attr(a,"publication_provenance")$formula)>0)
  w<-mixed_table(list(Y=a),"publication",layout="wide"); expect_equal(w$Y__estimate,a[[attr(a,"display_estimate_name")]])
})
