# Run locally with dependencies installed.
source("audit/examples_04ABC.R")
# One focal factor, all by slices included in one FDR family.
fdr <- mixed_contrasts(m,factor="B",by=c("A","C"),adjust="BY",family_scope="pooled")
print(fdr); print(attr(fdr,"families"))
# Per-slice FDR letters, not pooled letters.
print(mixed_cld(m,factors=c("A","B","C"),adjust="BY"))
# Main effect explicitly marginalizes the other fitted factors.
p1 <- mixed_plot(m,"main",x="A",style="point",language="pt")
p2 <- mixed_plot(m,"factorial",factors=c("A","B"),style="boxplot",language="en")
p3 <- mixed_plot(m,"factorial",factors=c("A","B","C"),x="B",style="violin",file="factorial.pdf",width=10,height=8)
p4 <- mixed_plot(g,"factorial",factors=c("A","B","C"),scale="response",test_scale="link",style="point")
print(p1); print(p2); print(p3); print(p4)
print(attr(p3,"mixedflow_plot_audit")$families)
