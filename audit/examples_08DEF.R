# Candidate examples, run after installation in local R.
library(mixedFlowR)
m <- lme4::lmer(Reaction~Days+(1|Subject),lme4::sleepstudy)
b <- mixed_boot(m,"blup",B=999,seed=19)
mixed_table(b,"bootstrap",language="pt")
mixed_plot(m,"forest",component="blup",ci=c("conditional","bootstrap"),B=999,design_check="warn")
mixed_table(m,"intervals",interval_component="blup",ci=c("conditional","bootstrap"),B=999,design_check="warn")
# Run parallel only after installation; reproduce serial draws by replica.
p <- mixed_boot(m,B=999,seed=19,parallel="snow",ncpus=2)
# Factorial fixture with genuine randomization at separate plots in blocks.
set.seed(72)
d <- expand.grid(block=factor(1:10),A=factor(c("a","b")),B=factor(c("1","2","3")))
d$plot <- factor(seq_len(nrow(d)))
d$y <- 10+2*(d$A=="b")+stats::rnorm(10)[d$block]+stats::rnorm(nrow(d))
f <- mixed_fit(y~A*B+(1|block),d,design=list(block="block",randomization=list(A="plot",B="plot"),unit_strata=list(block="block")))
s <- mixed_boot(f,"letter_stability",factors=c("A","B"),adjust="holm",B=999,ddf="asymptotic",design_check="error")
mixed_table(s,"bootstrap",language="pt")
mixed_table(f,"intervals",interval_component="emmeans",factors=c("A","B"),ci=c("analytic","bootstrap"),B=999,ddf="asymptotic")
mixed_plot(f,"forest",component="contrast",factor="A",by="B",ci=c("analytic","bootstrap"),B=999,ddf="asymptotic")
