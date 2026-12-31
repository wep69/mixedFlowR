# Fase F: joint multi-environment trial (MET) audit attached to existing
# mixed_met()/mixed_gxe() fits. No new exported function: mixed_joint_*
# remains a separate approval gate (plan A-H). The audit never excludes an
# environment by a rule (no CV/replication cutoff deletes a trial); flags
# are descriptive and leave-one-environment-out (LOEO) sensitivity is
# reported instead.

.mf_met_audit <- function(data, response, genotype, environment, rep = NULL) {
  for (nm in c(response, genotype, environment, rep))
    if (!nm %in% names(data))
      stop("MET audit column not found in data: ", nm, call. = FALSE)
  y <- data[[response]]
  if (!is.numeric(y)) stop("MET response must be numeric.", call. = FALSE)
  g <- droplevels(factor(data[[genotype]]))
  e <- droplevels(factor(data[[environment]]))
  ok <- is.finite(y) & !is.na(g) & !is.na(e)
  n_na <- sum(!ok)
  y <- y[ok]; g <- droplevels(g[ok]); e <- droplevels(e[ok])
  G <- nlevels(g); E <- nlevels(e)
  if (G < 2L || E < 2L)
    stop("MET audit needs at least two genotypes and two environments.",
         call. = FALSE)
  counts <- table(g, e)
  cell_mean <- tapply(y, list(g, e), mean)
  cell_mean[counts == 0L] <- NA_real_
  complete <- !any(counts == 0L)
  balanced <- complete && length(unique(as.integer(counts))) == 1L

  # Bipartite genotype-environment connectivity (breadth-first search).
  adj_g <- lapply(seq_len(G), function(i) which(counts[i, ] > 0L))
  adj_e <- lapply(seq_len(E), function(j) which(counts[, j] > 0L))
  comp_g <- integer(G); comp_e <- integer(E); comp <- 0L
  for (start in seq_len(G)) if (!comp_g[start]) {
    comp <- comp + 1L
    queue_g <- start; comp_g[start] <- comp
    while (length(queue_g)) {
      i <- queue_g[1L]; queue_g <- queue_g[-1L]
      for (j in adj_g[[i]]) if (!comp_e[j]) {
        comp_e[j] <- comp
        for (i2 in adj_e[[j]]) if (!comp_g[i2]) {
          comp_g[i2] <- comp; queue_g <- c(queue_g, i2)
        }
      }
    }
  }

  # Within-cell (residual) variance per environment, pooled over genotypes.
  resid <- y - cell_mean[cbind(as.integer(g), as.integer(e))]
  env_rows <- lapply(seq_len(E), function(j) {
    idx <- as.integer(e) == j
    df <- sum(idx) - sum(counts[, j] > 0L)
    wv <- if (df > 0L) sum(resid[idx]^2) / df else NA_real_
    data.frame(environment = levels(e)[j], n = sum(idx),
               genotypes = sum(counts[, j] > 0L),
               min_cell_reps = min(counts[, j]),
               mean = mean(y[idx]), sd = stats::sd(y[idx]),
               cv_percent = 100 * stats::sd(y[idx]) / mean(y[idx]),
               within_cell_variance = wv,
               retained = TRUE,
               stringsAsFactors = FALSE)
  })
  env_table <- do.call(rbind, env_rows)
  med_wv <- stats::median(env_table$within_cell_variance, na.rm = TRUE)
  env_table$within_var_ratio_to_median <-
    env_table$within_cell_variance / med_wv
  env_table$flag <- ifelse(env_table$min_cell_reps < 2L,
                           "low replication in some cells (retained)",
                    ifelse(is.finite(env_table$cv_percent) &
                             abs(env_table$cv_percent) > 30,
                           "high descriptive CV (retained, not excluded)",
                           ""))
  wv <- env_table$within_cell_variance
  het_ratio <- if (sum(is.finite(wv) & wv > 0) >= 2L)
    max(wv[is.finite(wv)]) / min(wv[is.finite(wv) & wv > 0]) else NA_real_
  bartlett_p <- tryCatch(
    if (all(table(e) >= 2L)) stats::bartlett.test(resid, e)$p.value
    else NA_real_, error = function(...) NA_real_)

  # Leave-one-environment-out sensitivity of genotype mean ranks. This is
  # a sensitivity report, never an exclusion rule.
  full_mean <- rowMeans(cell_mean, na.rm = TRUE)
  loeo <- lapply(seq_len(E), function(j) {
    if (E < 3L) return(c(spearman = NA_real_, max_rank_shift = NA_real_))
    m <- rowMeans(cell_mean[, -j, drop = FALSE], na.rm = TRUE)
    both <- is.finite(full_mean) & is.finite(m)
    c(spearman = suppressWarnings(
        stats::cor(full_mean[both], m[both], method = "spearman")),
      max_rank_shift = max(abs(rank(-full_mean[both]) - rank(-m[both]))))
  })
  env_table$loeo_spearman <- vapply(loeo, `[[`, numeric(1), "spearman")
  env_table$loeo_max_rank_shift <-
    vapply(loeo, `[[`, numeric(1), "max_rank_shift")

  # Stability from cell means (descriptive): Finlay-Wilkinson slope on the
  # environment index, Wricke ecovalence and WAAS on cell means (not
  # WAASB, which needs BLUP interaction effects; see .mf_met_waasb).
  stability <- NULL
  if (complete && G >= 3L && E >= 3L) {
    grand <- mean(cell_mean)
    env_index <- colMeans(cell_mean) - grand
    inter <- cell_mean - rowMeans(cell_mean) -
      rep(colMeans(cell_mean), each = G) + grand
    fw_slope <- as.numeric(inter %*% env_index) / sum(env_index^2) + 1
    sv <- svd(inter)
    ep <- sv$d^2 / sum(sv$d^2)
    scores <- sv$u %*% diag(sv$d, nrow = length(sv$d))
    waas <- as.numeric(abs(scores) %*% ep) / sum(ep)
    stability <- data.frame(
      genotype = rownames(cell_mean),
      mean = rowMeans(cell_mean),
      sd_across_env = apply(cell_mean, 1L, stats::sd),
      cv_percent = 100 * apply(cell_mean, 1L, stats::sd) /
        rowMeans(cell_mean),
      finlay_wilkinson_slope = fw_slope,
      wricke_ecovalence = rowSums(inter^2),
      waas_cell_means = waas,
      basis = "cell means (descriptive; WAAS, not BLUP WAASB)",
      stringsAsFactors = FALSE)
    stability <- stability[order(-stability$mean), ]
    rownames(stability) <- NULL
  }

  # Named heritability, balanced complete case only (method of moments on
  # the two-way table; replicate/block strata inside environments are not
  # modelled here and that is declared). Unbalanced: NA with reason --
  # Cullis generalized h2 / Piepho-Moehring need model PEVs and are not
  # interchangeable with this variance ratio.
  heritability <- data.frame(
    definition = c("entry-mean variance ratio (method of moments)",
                   "plot-basis variance ratio (method of moments)"),
    estimate = NA_real_, basis = NA_character_,
    stringsAsFactors = FALSE)
  if (balanced && counts[1L] >= 2L) {
    r <- counts[1L]
    grand <- mean(y)
    ss_g <- r * E * sum((rowMeans(cell_mean) - grand)^2)
    ss_e <- r * G * sum((colMeans(cell_mean) - grand)^2)
    ss_ge <- r * sum((cell_mean - rowMeans(cell_mean) -
                        rep(colMeans(cell_mean), each = G) + grand)^2)
    ss_res <- sum(resid^2)
    ms_g <- ss_g / (G - 1L); ms_ge <- ss_ge / ((G - 1L) * (E - 1L))
    ms_res <- ss_res / (G * E * (r - 1L))
    v_g <- max(0, (ms_g - ms_ge) / (r * E))
    v_ge <- max(0, (ms_ge - ms_res) / r)
    v_e <- ms_res
    heritability$estimate <- c(
      v_g / (v_g + v_ge / E + v_e / (r * E)),
      v_g / (v_g + v_ge + v_e))
    heritability$basis <- sprintf(
      "balanced complete G=%d E=%d r=%d; Vg=%.4g Vge=%.4g Ve=%.4g (truncated at 0); blocks within environments not modelled",
      G, E, r, v_g, v_ge, v_e)
  } else {
    heritability$basis <-
      "not computed: design is not balanced-complete; use model-based Cullis/Piepho-Moehring definitions (not interchangeable)"
  }

  list(response = response, genotype = genotype, environment = environment,
       rep = rep, n = length(y), n_dropped_nonfinite = n_na,
       genotypes = G, environments = E,
       few_environments = E < 8L,
       cells = G * E, cells_observed = sum(counts > 0L),
       cells_missing = sum(counts == 0L),
       complete = complete, balanced = balanced,
       min_cell_reps = min(counts), median_cell_reps = stats::median(counts),
       max_cell_reps = max(counts),
       connected_components = comp,
       connected = comp == 1L,
       component_of_genotype = stats::setNames(comp_g, levels(g)),
       component_of_environment = stats::setNames(comp_e, levels(e)),
       environment_table = env_table,
       heterogeneity = list(
         within_var_max_min_ratio = het_ratio,
         bartlett_p_cell_residuals = bartlett_p,
         note = paste("Descriptive heterogeneity of within-cell variance;",
                      "choose homogeneous vs heterogeneous residual by",
                      "REML likelihood comparison of fitted models, not",
                      "by deleting environments.")),
       stability = stability,
       heritability = heritability,
       exclusion_rule = "none: no environment is excluded by CV, replication or any cutoff; LOEO is sensitivity only",
       notes = c(
         if (E < 8L) sprintf("few environments (%d < 8): GxE covariance and stability ranks are imprecise; flag travels with the fit", E),
         if (!complete) sprintf("%d genotype-environment cells missing: they are design gaps, not zeros", sum(counts == 0L)),
         if (comp > 1L) sprintf("design is disconnected into %d components: genotype comparisons across components are not identified without assumptions", comp),
         "Finlay-Wilkinson slope near 1 = average responsiveness; ecovalence/WAAS lower = more stable on cell means; mean and stability must be read together."))
}

# WAASB proper: SVD of the matrix of BLUP (conditional-mode) GxE effects.
.mf_met_waasb <- function(interaction_blup) {
  m <- as.matrix(interaction_blup)
  if (!is.numeric(m) || anyNA(m) || nrow(m) < 3L || ncol(m) < 3L)
    return(NULL)
  m <- m - rowMeans(m) - rep(colMeans(m), each = nrow(m)) + mean(m)
  sv <- svd(m)
  if (!sum(sv$d^2) > 0) return(NULL)
  ep <- sv$d^2 / sum(sv$d^2)
  scores <- sv$u %*% diag(sv$d, nrow = length(sv$d))
  data.frame(genotype = rownames(m),
             waasb = as.numeric(abs(scores) %*% ep) / sum(ep),
             basis = "BLUP GxE effects (WAASB, Olivoto et al. 2019)",
             stringsAsFactors = FALSE)
}

.mf_met_attach <- function(fit, audit) {
  fit$met_audit <- audit
  fit$specification$met_audit <- list(
    genotypes = audit$genotypes, environments = audit$environments,
    few_environments = audit$few_environments,
    connected = audit$connected, complete = audit$complete,
    exclusion_rule = audit$exclusion_rule)
  if (isTRUE(audit$few_environments))
    fit$warnings <- unique(c(fit$warnings, sprintf(
      "few environments (%d < 8): GxE covariance/stability imprecise",
      audit$environments)))
  fit
}
