# Examples for local validation. Not executed in the development environment.
library(mixedFlowR)
d <- mixed_data("longitudinal"); d$visit <- factor(d$time %% 2)
if(requireNamespace("nlme",quietly=TRUE)) {
  m <- mixed_heterogeneity(height~treatment*time,d,~1|subject,c("treatment","visit"),
    correlation=nlme::corAR1(form=~time|subject))
  print(m$specification$variance_strata)
  m2 <- mixed_heterogeneity(height~treatment*time,d,~1|subject,
    variance_function=nlme::varComb(nlme::varIdent(form=~1|treatment),nlme::varIdent(form=~1|visit)))
  print(summary(m2$model))
}
if(requireNamespace("glmmTMB",quietly=TRUE)) {
  m <- mixed_heterogeneity(height~treatment*time+(1|subject),d,engine="glmmTMB",dispformula=~treatment+visit)
  print(summary(m$model))
}
# Spatial fields in a projected coordinate system with analyst-specified anisotropy.
set.seed(2026)
s <- expand.grid(field=factor(1:6),x=1:5,y=1:5)
s$z <- rnorm(nrow(s)) + rnorm(6)[s$field]
if(requireNamespace("nlme",quietly=TRUE)) {
  m <- mixed_spatial_covariance(s,"z","x+y","x","y",structure="spher",engine="nlme",group="field",random=~1|field,coordinate_scale=c(2,1),angle=30,nugget=TRUE)
  print(m$specification$spatial)
}
# Repeated time by depth in a randomized block experiment.
z <- expand.grid(block=factor(1:6),A=factor(1:2),time=0:3,depth=1:3)
z$plot <- interaction(z$block,z$A,drop=TRUE)
z$y <- 10+as.integer(z$A)+.3*z$time+rnorm(6)[z$block]+rnorm(nrow(z))
design <- list(block="block",whole="A",subject="plot",repeat_axes=c("time","depth"),axis_types=c(time="time",depth="space"),randomization=list(A="plot"),unit_strata=list(block="block"))
print(do.call(mixed_design_audit,c(list(data=z,response="y"),design)))
if(requireNamespace("sommer",quietly=TRUE) && utils::packageVersion("sommer") >= "4.5.32") {
  m <- mixed_spatiotemporal(z,"y","A*time+depth","time","plot",second_axis="depth",
    axis_structures=c("ar1","us"),random_groups="block",design=design)
  print(m$specification$rcov); print(summary(m$model)); print(m$audit$design_screen)
}
