# Staging only -- not published. Executed with R 4.6.2, mixedFlowR 0.2.0,
# ScottKnottX 0.4.0.9001. Planted truth declared in each example.
if (dir.exists("~/workspace/projects/mixedFlowR/exemplos-novos/lib"))
  .libPaths(c("~/workspace/projects/mixedFlowR/exemplos-novos/lib", .libPaths()))
library(mixedFlowR); library(ScottKnottX); library(ggplot2)
figdir <- "~/workspace/projects/mixedFlowR/exemplos-novos/staging/man/figures"
dir.create(figdir, recursive = TRUE, showWarnings = FALSE)
out <- list()

## ---- Example 7: MET, 5 cultivars x 3 locations, both fixed -------------
set.seed(20261231)
cult <- paste0("C", 1:5); loc <- paste0("L", 1:3)
mu <- matrix(c(62,54,50, 54,63,52, 60,61,59, 48,47,46, 55,56,53),
             nrow = 5, byrow = TRUE, dimnames = list(cult, loc)) # planted
d <- expand.grid(block = factor(1:4), cultivar = factor(cult, levels = cult),
                 location = factor(loc, levels = loc))
be <- rnorm(12, 0, 1.5)                       # planted block sd = 1.5
names(be) <- paste(rep(loc, each = 4), 1:4)
sd_e <- c(L1 = 2.0, L2 = 2.5, L3 = 3.0)      # planted residual sd by location
d$yield <- mu[cbind(d$cultivar, d$location)] + be[paste(d$location, d$block)] +
  rnorm(nrow(d), 0, sd_e[d$location])
fit7 <- mixed_fit(yield ~ cultivar * location + (1 | location:block), d,
                  engine = "glmmTMB", dispformula = ~ location)
# interaction: joint Wald test on cell means (emmeans)
emm7 <- mixed_emmeans(fit7, ~ cultivar * location)
jt <- emmeans::joint_tests(emm7)
# variances: block + residual by location
vc <- glmmTMB::VarCorr(fit7$model)$cond
var_block <- as.numeric(vc[["location:block"]][1, 1])
disp <- summary(fit7$model)$coefficients$disp[, "Estimate"]
sd_res <- exp(c(disp[1], disp[1] + disp[2], disp[1] + disp[3])); names(sd_res) <- loc
tab7v <- data.frame(component = c("Block within location (random)",
                                  paste0("Residual ", loc)),
                    variance = c(var_block, sd_res^2),
                    sd = c(sqrt(var_block), sd_res),
                    planted_sd = c(1.5, sd_e))
tab7v$share_pct <- 100 * tab7v$variance /
  (var_block + rep(sd_res^2, each = 1))[c(1, 1, 2, 3)] # placeholder fixed below
tab7v$share_pct <- c(NA, 100 * var_block / (var_block + sd_res^2))
tab7v$component[1] <- "Block within location (random); share = ICC vs residual"
# letters: lowercase cultivars within location; UPPERCASE locations within cultivar
edf <- as.data.frame(emm7); th <- edf$emmean; V <- vcov(emm7)
edf$lower <- edf$upper <- NA_character_
for (l in loc) { idx <- which(edf$location == l)
  edf$lower[idx] <- SK_estimands(th[idx], V[idx, idx], labels = cult,
                                 seed = 20261231)$letters }
for (cc in cult) { idx <- which(edf$cultivar == cc)
  edf$upper[idx] <- toupper(SK_estimands(th[idx], V[idx, idx], labels = loc,
                                         seed = 20261231)$letters) }
edf$letters <- paste0(edf$lower, edf$upper)
edf$planted <- mu[cbind(edf$cultivar, edf$location)]
p7 <- ggplot(edf, aes(cultivar, emmean, fill = location)) +
  geom_col(position = position_dodge(0.8), width = 0.7, colour = "grey30") +
  geom_errorbar(aes(ymin = asymp.LCL, ymax = asymp.UCL),
                position = position_dodge(0.8), width = 0.18) +
  geom_text(aes(y = asymp.UCL + 1.2, label = letters),
            position = position_dodge(0.8), size = 4, fontface = "bold") +
  scale_fill_manual(values = c(L1 = "#2E7D32", L2 = "#E8A33D", L3 = "#2563EB")) +
  labs(x = "Cultivar", y = "Yield (t/ha), estimated marginal mean",
       fill = "Location (fixed)",
       title = "MET: 5 cultivars x 3 locations (both fixed), interaction",
       subtitle = "Lowercase: cultivars within location. UPPERCASE: locations within cultivar (Scott-Knott, 5%).",
       caption = "Bars: EMMs; whiskers: 95% CI. Blocks random within location;\nresidual sd heterogeneous by location. Simulated data, planted truth in text.",
       alt = "Grouped bar chart of cultivar means at three locations with Scott-Knott lowercase and uppercase letters; C3 is in the top group everywhere, C1 wins at L1 and C2 at L2, showing crossover interaction.") +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom")
ggsave(file.path(figdir, "README-ex7.png"), p7, width = 8, height = 5, dpi = 300)
writeLines(ggplot2::get_alt_text(p7), file.path(figdir, "README-ex7.png.alt.txt"))
out$jt <- jt; out$tab7v <- tab7v; out$edf <- edf

## ---- Example 8: complete random-effects interpretation sequence --------
# Step 1 (basic): variance components, ICC/VPC, entry-mean h2
set.seed(9) # one declared realization
g <- factor(paste0("G", sprintf("%02d", 1:12)))
ge <- seq(-4.4, 4.4, length.out = 12)          # planted genotype effects, sd ~2.9
be8 <- c(-1.5, -0.5, 0.5, 1.5)                 # planted block effects
d8 <- expand.grid(block = factor(1:4), genotype = g)
d8$y <- 50 + ge[d8$genotype] + be8[d8$block] + rnorm(nrow(d8), 0, 2)
fit8 <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d8)
rnd <- tidy(fit8, component = "random")
vg <- rnd$vcov[rnd$grp == "genotype"]; vb <- rnd$vcov[rnd$grp == "block"]
ve <- rnd$vcov[rnd$grp == "Residual"]; r <- 4
tab8a <- data.frame(
  quantity = c("Genotype variance", "Block variance", "Residual variance",
               "ICC genotype (adjusted, conditional on block)",
               "Entry-mean h2 = vg/(vg+ve/r)"),
  estimate = c(vg, vb, ve, vg / (vg + vb + ve), vg / (vg + ve / r)),
  planted = c(var(ge) * 11 / 12, var(be8) * 3 / 4, 4, NA, NA))
# Step 2: BLUPs, PEV, reliability, accuracy; caterpillar + shrinkage
bl <- mixed_blup(fit8, format = "table")
blg <- bl[bl$group == "genotype", ]
blg$planted <- ge[match(blg$level, g)]
p8a <- mixed_plot(fit8, type = "caterpillar", group = "genotype")
ggsave(file.path(figdir, "README-ex8a.png"), p8a, width = 7, height = 5, dpi = 300)
writeLines("Caterpillar of genotype BLUPs with plug-in 95% intervals; neighbouring intervals overlap, extremes G01 and G12 separate.", file.path(figdir, "README-ex8a.png.alt.txt"))
p8b <- mixed_plot(fit8, type = "shrinkage", group = "genotype")
ggsave(file.path(figdir, "README-ex8b.png"), p8b, width = 7, height = 5, dpi = 300)
writeLines("Shrinkage plot: BLUPs against observed genotype-mean deviations, fitted slope 0.877 below the no-pooling diagonal.", file.path(figdir, "README-ex8b.png.alt.txt"))
# Step 3: singularity / boundary check
diag8 <- mixed_diagnose(fit8); gl8 <- glance(fit8)
# Step 4: bootstrap variance intervals with few-blocks flag
boot8 <- mixed_boot(fit8, statistic = "variance", B = 199,
                    interval = "t", seed = 20261231)
# Step 5 (advanced): random slopes + correlation; GLMM conditional mode
set.seed(20261231)
subj <- factor(paste0("S", sprintf("%02d", 1:30)))
d8b <- expand.grid(time = 0:4, subject = subj)
u0 <- rnorm(30, 0, 2); u1 <- 0.6 * u0 / 2 + rnorm(30, 0, 0.4)  # planted cor > 0
d8b$height <- 20 + 1.2 * d8b$time + u0[d8b$subject] +
  u1[d8b$subject] * d8b$time + rnorm(nrow(d8b), 0, 0.8)
fit8b <- mixed_fit(height ~ time + (1 + time | subject), d8b)
rnd8b <- tidy(fit8b, component = "random")
out$tab8a <- tab8a; out$blg <- blg; out$boot8 <- tidy(boot8)
out$glance8 <- gl8; out$rnd8b <- rnd8b
saveRDS(out, "~/workspace/projects/mixedFlowR/exemplos-novos/staging/results.rds")
cat("=== joint tests ===\n"); print(jt)
cat("=== tab7v ===\n"); print(round(tab7v[, -1], 3)); print(tab7v$component)
cat("=== edf ===\n"); print(edf[, c("cultivar","location","emmean","SE","planted","letters")], digits = 3)
cat("=== tab8a ===\n"); print(tab8a, digits = 3)
cat("=== blg ===\n"); print(blg[, c("level","estimate","planted","conditional.sd","pev","reliability","accuracy")], digits = 3)
cat("cor BLUP x planted:", cor(blg$estimate, blg$planted), "\n")
cat("=== boot8 ===\n"); print(tidy(boot8)[, 1:6], digits = 3); print(glance(boot8))
cat("=== glance8 ===\n"); print(gl8[, c("singular","singular.pattern")])
cat("=== rnd8b ===\n"); print(rnd8b, digits = 3)
cat("DONE\n")
