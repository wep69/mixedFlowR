# Run locally; fit the three-factor experiment and count GLMM first.
source("audit/examples_04ABC.R")
p1 <- mixed_plot(m,"forest",component="fixed",ddf="Satterthwaite",ci="wald")
# This comparison stops if any fixed bootstrap refit fails convergence checks.
p2 <- mixed_plot(m,"forest",component="fixed",ddf="Satterthwaite",ci=c("wald","bootstrap"),B=999,seed=42,layout="panels")
p3 <- mixed_plot(m,"forest",component="variance",ci="bootstrap",B=999,seed=42)
p4 <- mixed_plot(m,"forest",component="blup",order="estimate")
p5 <- mixed_plot(m,"forest",component="contrast",factor="B",by=c("A","C"),contrast_args=list(adjust="holm"))
p6 <- mixed_plot(g,"forest",component="emmeans",factors=c("A","B","C"),scale="response")
print(p1); print(p2); print(p3); print(p4); print(p5); print(p6)
print(attr(p2,"mixedflow_plot_audit"))
# Save a three-factor figure with explicit units and resolution.
for(ext in c("pdf","svg","png","tiff")) {
  mixed_plot(m,"factorial",factors=c("A","B","C"),file=paste0("factorial.",ext),width=24,height=18,units="cm",dpi=600,background="white")
}
