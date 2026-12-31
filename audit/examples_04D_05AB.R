# Run locally after installing the candidate package.
source("audit/examples_04ABC.R")
# Simple pairwise comparisons of B within A x C.
p <- mixed_contrasts(m,factor="B",by=c("A","C"),ddf="satterthwaite")
print(p); print(attr(p,"families"))
# Explicit control, using native multivariate-t covariance adjustment.
q <- mixed_contrasts(m,factor="B",by=c("A","C"),method="dunnett",control="1",seed=123)
print(q)
# Nonorthogonal, planned comparisons. Coefficients named by factor levels.
w <- list(B1_vs_B2=c(`1`=1,`2`=-1,`3`=0),B1_vs_B3=c(`1`=1,`2`=0,`3`=-1))
r <- mixed_contrasts(m,factor="B",by=c("A","C"),method=w,adjust="bonferroni")
print(r); print(attr(r,"coefficients")); print(attr(r,"contrast_covariance"))
# Conditional link-scale contrasts for Poisson counts.
print(mixed_contrasts(g,factor="B",by=c("A","C"),method=w,adjust="holm"))
