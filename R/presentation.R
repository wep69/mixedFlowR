# Presentation layer (Fase D): colour with safeguards, alt text and
# tidy/glance. Colour is never the sole encoding: shapes, linetypes,
# labels and interval geometry already present in each plot are retained.

.mf_palettes <- list(
  okabe_ito = c("#000000", "#E69F00", "#56B4E9", "#009E73",
                "#F0E442", "#0072B2", "#D55E00", "#CC79A7"),
  dark2 = c("#1B9E77", "#D95F02", "#7570B3", "#E7298A",
            "#66A61E", "#E6AB02", "#A6761D", "#666666"),
  set2 = c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3",
           "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"),
  paired = c("#A6CEE3", "#1F78B4", "#B2DF8A", "#33A02C", "#FB9A99",
             "#E31A1C", "#FDBF6F", "#FF7F00", "#CAB2D6", "#6A3D9A",
             "#FFFF99", "#B15928"),
  viridis = c("#440154", "#414487", "#2A788E", "#22A884", "#7AD151", "#FDE725"),
  magma = c("#000004", "#3B0F4F", "#8C2981", "#DE4968", "#FE9F6D", "#FCFDBF"),
  plasma = c("#0D0887", "#7E03A8", "#CC4778", "#F89540", "#F0F921"),
  inferno = c("#000004", "#420A68", "#932667", "#DD513A", "#FCA50A", "#FCFFA4"),
  cividis = c("#00224E", "#414D6B", "#7D7C78", "#B6A86B", "#FEE838"),
  blues = c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"),
  reds = c("#FFF5F0", "#FCBBA1", "#FB6A4A", "#CB181D", "#67000D"),
  grey = c("#F7F7F7", "#CCCCCC", "#969696", "#525252", "#000000"),
  blue_white_vermillion = c("#004E7A", "#0072B2", "#56B4E9", "#F7F7F7",
                            "#F0C75E", "#E69F00", "#D55E00"),
  rdbu = c("#67001F", "#B2182B", "#D6604D", "#F4A582", "#F7F7F7",
           "#92C5DE", "#4393C3", "#2166AC", "#053061"),
  brbg = c("#543005", "#8C510A", "#BF812D", "#DFC27D", "#F5F5F5",
           "#80CDC1", "#35978F", "#01665E", "#003C30")
)
.mf_categorical_palettes <- c("okabe_ito", "dark2", "set2", "paired")
.mf_sequential_palettes <- c("viridis", "magma", "plasma", "inferno",
                             "cividis", "blues", "reds", "grey")
.mf_diverging_palettes <- c("blue_white_vermillion", "rdbu", "brbg")

.mf_luminance <- function(colours) {
  rgb <- grDevices::col2rgb(colours) / 255
  as.numeric(0.2126 * rgb[1L, ] + 0.7152 * rgb[2L, ] + 0.0722 * rgb[3L, ])
}

.mf_valid_colours <- function(colours) {
  is.character(colours) && length(colours) && !anyNA(colours) &&
    all(nzchar(colours)) &&
    !inherits(tryCatch(grDevices::col2rgb(colours),
                       error = function(e) e), "error")
}

# Resolve `color` for `n` categories (kind = "categorical"), one series
# ("single"), a continuous ramp ("continuous") or a symmetric diverging
# scale ("diverging"). Returns list(values, label). Safeguards: no silent
# recycling (a short user vector or a single colour for several categories
# is an error), continuous ramps need monotonic luminance, diverging
# scales need a near-white centre.
.mf_resolve_color <- function(color = NULL, n = 1L,
                              kind = c("categorical", "single",
                                       "continuous", "diverging")) {
  kind <- match.arg(kind)
  if (!is.numeric(n) || length(n) != 1L || n < 1L)
    stop("Colour resolution needs a positive category count.", call. = FALSE)
  ramp <- function(stops, k) grDevices::colorRampPalette(stops)(k)
  if (is.null(color)) {
    if (kind == "diverging")
      return(list(values = .mf_palettes$blue_white_vermillion,
                  label = "blue_white_vermillion palette (default)"))
    if (kind == "continuous")
      return(list(values = .mf_palettes$viridis,
                  label = "viridis palette (default)"))
    if (n <= length(.mf_palettes$okabe_ito))
      return(list(values = .mf_palettes$okabe_ito[seq_len(n)],
                  label = "Okabe-Ito palette (default)"))
    return(list(values = ramp(.mf_palettes$viridis, n),
                label = sprintf("viridis ramp interpolated for %d categories (Okabe-Ito has 8)", n)))
  }
  if (!is.character(color) || !length(color) || anyNA(color) ||
      any(!nzchar(color)))
    stop("`color` must be NULL, a palette name, one colour, or a colour vector.",
         call. = FALSE)
  if (length(color) == 1L && color %in% names(.mf_palettes)) {
    pal <- .mf_palettes[[color]]
    if (kind == "diverging") {
      if (!color %in% .mf_diverging_palettes)
        stop("Diverging scales need a diverging palette (",
             paste(.mf_diverging_palettes, collapse = ", "),
             ") with a near-white centre; `", color, "` is not one.",
             call. = FALSE)
      return(list(values = pal, label = paste0(color, " palette")))
    }
    if (kind == "continuous") {
      if (color %in% .mf_categorical_palettes)
        stop("Continuous ramps need a sequential palette with monotonic ",
             "luminance; categorical palette `", color, "` was refused.",
             call. = FALSE)
      lum <- .mf_luminance(pal)
      if (!(all(diff(lum) >= -1e-9) || all(diff(lum) <= 1e-9)))
        stop("Palette `", color, "` does not have monotonic luminance.",
             call. = FALSE)
      return(list(values = pal, label = paste0(color, " palette")))
    }
    if (color %in% .mf_categorical_palettes) {
      if (n > length(pal))
        stop("Palette `", color, "` has ", length(pal),
             " colours but ", n, " categories were requested; colours are ",
             "never recycled silently. Supply a colour vector or a ",
             "sequential palette.", call. = FALSE)
      return(list(values = pal[seq_len(n)], label = paste0(color, " palette")))
    }
    if (kind == "single")
      return(list(values = pal[ceiling(length(pal) / 2)],
                  label = paste0(color, " palette (representative colour)")))
    return(list(values = ramp(pal, n),
                label = paste0(color, " palette interpolated for ", n,
                               " categories")))
  }
  if (!.mf_valid_colours(color))
    stop("`color` is not a known palette (",
         paste(names(.mf_palettes), collapse = ", "),
         ") nor a valid colour name/hex: ",
         paste(color, collapse = ", "), call. = FALSE)
  if (kind == "diverging") {
    if (length(color) < 3L || length(color) %% 2L != 1L)
      stop("A user diverging scale needs an odd number of colours (>= 3) ",
           "with a near-white centre.", call. = FALSE)
    centre <- color[(length(color) + 1L) %/% 2L]
    if (.mf_luminance(centre) < 0.9)
      stop("The centre of a diverging scale must be near-white; `", centre,
           "` is not.", call. = FALSE)
    return(list(values = color, label = "user diverging colours"))
  }
  if (kind == "continuous") {
    stops <- if (length(color) == 1L) c("#FFFFFF", color) else color
    lum <- .mf_luminance(stops)
    if (!(all(diff(lum) >= -1e-9) || all(diff(lum) <= 1e-9)))
      stop("A continuous colour ramp needs monotonic luminance; the ",
           "supplied colours go up and down.", call. = FALSE)
    return(list(values = stops, label = "user continuous colours"))
  }
  if (length(color) == 1L) {
    if (n > 1L)
      stop("A single colour (`", color, "`) cannot encode ", n,
           " categories; supply one colour per category or a palette name. ",
           "Colours are never recycled silently.", call. = FALSE)
    return(list(values = color, label = paste0("single colour ", color)))
  }
  if (length(color) < n)
    stop("`color` supplies ", length(color), " colours for ", n,
         " categories; colours are never recycled silently.",
         call. = FALSE)
  list(values = color[seq_len(n)], label = "user colour vector")
}

# Attach alt text and an audit attribute; user captions are never replaced.
.mf_finish_plot <- function(p, type, color_label, alt) {
  alt <- paste0(alt, " Colour: ", color_label,
                "; colour is not the sole encoding.")
  p <- p + ggplot2::labs(alt = alt)
  attr(p, "mixedflow_plot_info") <- list(type = type, color = color_label,
                                         alt = alt)
  p
}

#' Tidy and glance summaries for mixedFlowR objects
#'
#' `tidy()` returns one row per term/parameter with the uncertainty
#' labelled in the row (method, level and scale columns travel with the
#' numbers); `glance()` returns one row of model/object-level audit
#' information (engine, observations, log-likelihood, information
#' criteria, singularity pattern, bootstrap ledger counts). Neither
#' method refits or modifies the model. These generics are defined by
#' mixedFlowR so no extra dependency is required.
#'
#' @param x A mixedFlowR result object.
#' @param component For `tidy()` on a fit: `"fixed"` (default),
#'   `"random"` or `"blup"`.
#' @param ... Additional arguments passed to the underlying report
#'   (for example `level` for BLUPs).
#' @return A data frame.
#' @name mixedflow-tidy-glance
#' @references
#' Wickham, H. (2014). Tidy data. *Journal of Statistical Software*,
#' 59(10), 1--23. \doi{10.18637/jss.v059.i10}
#'
#' Robinson, D., Hayes, A., Couch, S. and Hvitfeldt, E. broom: Convert
#' Statistical Objects into Tidy Tibbles. R package.
#' \doi{10.32614/CRAN.package.broom}
#' @examples
#' # Example 1: tidy fixed effects and glance of a Gaussian fit
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(41)
#'   d1 <- expand.grid(block = factor(1:8), trt = factor(c("a", "b", "c")))
#'   d1$y <- 10 + c(0, 2, 4)[d1$trt] + rnorm(8, 0, 1.5)[d1$block] +
#'     rnorm(nrow(d1), 0, 1)
#'   m1 <- mixed_fit(y ~ trt + (1 | block), d1)
#'   tidy(m1)
#'   glance(m1)
#' }
#' # Example 2: tidy BLUPs and glance of a genotype-by-block fit
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(42)
#'   d2 <- expand.grid(genotype = factor(1:12), block = factor(1:4))
#'   d2$y <- 20 + rnorm(12, 0, 2)[d2$genotype] +
#'     rnorm(4, 0, 1)[d2$block] + rnorm(nrow(d2), 0, 1)
#'   m2 <- mixed_fit(y ~ 1 + (1 | genotype) + (1 | block), d2)
#'   head(tidy(m2, component = "blup"))
#'   glance(m2)
#' }
#' # Example 3: tidy and glance of a small bootstrap (ledger counted)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(43)
#'   d3 <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
#'   d3$y <- 10 + 2 * (d3$trt == "b") + rnorm(6, 0, 1)[d3$block] +
#'     rnorm(nrow(d3), 0, 0.5)
#'   m3 <- mixed_fit(y ~ trt + (1 | block), d3)
#'   b3 <- suppressWarnings(mixed_boot(m3, B = 49, seed = 7))
#'   tidy(b3)
#'   glance(b3)
#' }
NULL

#' @rdname mixedflow-tidy-glance
#' @export
tidy <- function(x, ...) UseMethod("tidy")

#' @rdname mixedflow-tidy-glance
#' @export
glance <- function(x, ...) UseMethod("glance")

#' @rdname mixedflow-tidy-glance
#' @export
tidy.mixedflow_fit <- function(x, component = c("fixed", "random", "blup", "met"),
                               ...) {
  component <- match.arg(component)
  z <- switch(component,
              fixed = .mf_tidy_fixed(x),
              random = .mf_tidy_varcorr(x),
              blup = mixed_blup(x, format = "table", ...),
              met = {
                if (is.null(x$met_audit))
                  stop("No MET audit on this fit; refit with mixed_gxe() or mixed_met(..., response, genotype, environment).", call. = FALSE)
                st <- x$met_audit$stability
                if (is.null(st))
                  stop("MET stability needs complete genotype-environment cells; inspect $met_audit$environment_table and $met_audit$heritability.", call. = FALSE)
                if (!is.null(x$met_audit$waasb))
                  st <- merge(st, x$met_audit$waasb[, c("genotype", "waasb")],
                              by = "genotype", sort = FALSE)
                attr(st, "environment_table") <- x$met_audit$environment_table
                attr(st, "heritability") <- x$met_audit$heritability
                attr(st, "exclusion_rule") <- x$met_audit$exclusion_rule
                st
              })
  z <- as.data.frame(z, check.names = FALSE)
  z$component <- component
  z$engine <- x$engine
  if (component == "fixed" && !"uncertainty" %in% names(z))
    z$uncertainty <- if ("std.error" %in% names(z))
      "standard error (Wald, plug-in)" else "none stored"
  z
}

#' @rdname mixedflow-tidy-glance
#' @export
glance.mixedflow_fit <- function(x, ...) {
  m <- x$model
  diag <- tryCatch(mixed_diagnose(x), error = function(e) NULL)
  out <- data.frame(
    engine = x$engine,
    nobs = tryCatch(stats::nobs(m), error = function(e) NA_integer_),
    logLik = tryCatch(as.numeric(stats::logLik(m)),
                      error = function(e) NA_real_),
    AIC = tryCatch(stats::AIC(m), error = function(e) NA_real_),
    BIC = tryCatch(stats::BIC(m), error = function(e) NA_real_),
    singular = if (is.null(diag)) NA else diag$singular,
    singular.pattern = if (is.null(diag) ||
                           is.null(diag$singular_pattern))
      NA_character_ else diag$singular_pattern,
    converged = if (is.null(diag)) NA else diag$converged,
    fit.warnings = length(x$warnings),
    design.declared = !is.null(x$design),
    stringsAsFactors = FALSE)
  parts <- if (!is.null(x$parts)) x$parts
           else if (inherits(m, "glmmTMB")) .mf_glmm_parts(m) else NULL
  if (!is.null(parts)) {
    out$family <- parts$family
    out$link <- parts$link
    out$zero.inflation <- parts$zero_inflation
    out$dispersion.modelled <- parts$dispersion_modelled
    out$latent.variance.support <- parts$latent_variance_support
  }
  if (!is.null(x$met_audit)) {
    out$met.genotypes <- x$met_audit$genotypes
    out$met.environments <- x$met_audit$environments
    out$met.few_environments <- x$met_audit$few_environments
    out$met.connected <- x$met_audit$connected
    out$met.complete <- x$met_audit$complete
    out$met.cells_missing <- x$met_audit$cells_missing
  }
  out
}

#' @rdname mixedflow-tidy-glance
#' @export
tidy.mixedflow_boot <- function(x, ...) {
  z <- mixed_table(x, component = "bootstrap")
  z <- as.data.frame(z, check.names = FALSE)
  z$component <- "bootstrap"
  z
}

#' @rdname mixedflow-tidy-glance
#' @export
glance.mixedflow_boot <- function(x, ...) {
  status <- if (!is.null(x$ledger) && "status" %in% names(x$ledger))
    x$ledger$status else character()
  data.frame(
    statistic = x$statistic, engine = x$engine,
    B.requested = x$B,
    B.effective = if (length(status)) sum(status == "ok") else NA_integer_,
    failed = if (length(status)) sum(status != "ok") else NA_integer_,
    singular = if (!is.null(x$ledger) && "singular" %in% names(x$ledger))
      sum(x$ledger$singular %in% TRUE) else NA_integer_,
    method = x$method, interval = x$interval, level = x$level,
    few.blocks = isTRUE(x$few_blocks),
    min.levels = if (is.null(x$min_levels)) NA_integer_ else x$min_levels,
    wild.clusters = if (!is.null(x$wild)) x$wild$clusters else NA_integer_,
    wild.weights = if (!is.null(x$wild)) x$wild$weights else NA_character_,
    seed = if (is.null(x$seed)) NA else x$seed,
    scope = if (is.null(x$scope)) NA_character_ else x$scope,
    stringsAsFactors = FALSE)
}

#' @rdname mixedflow-tidy-glance
#' @export
tidy.mixedflow_diagnostics <- function(x, ...) {
  z <- if (is.data.frame(x$variance)) x$variance else data.frame()
  z$component <- "diagnostics"
  z$engine <- x$engine
  z$singular.pattern <- if (is.null(x$singular_pattern)) NA_character_
    else x$singular_pattern
  z
}

#' @rdname mixedflow-tidy-glance
#' @export
glance.mixedflow_diagnostics <- function(x, ...) {
  data.frame(engine = x$engine, converged = x$converged,
             singular = x$singular,
             singular.pattern = if (is.null(x$singular_pattern))
               NA_character_ else x$singular_pattern,
             residual.status = x$residual_status,
             stringsAsFactors = FALSE)
}

#' @rdname mixedflow-tidy-glance
#' @export
tidy.mixedflow_table <- function(x, ...) {
  z <- as.data.frame(x, check.names = FALSE)
  attr(z, "caption") <- attr(x, "caption", exact = TRUE)
  attr(z, "interpretation") <- attr(x, "interpretation", exact = TRUE)
  z
}

#' @rdname mixedflow-tidy-glance
#' @export
glance.mixedflow_batch <- function(x, ...) {
  data.frame(responses = length(x$responses), terms = length(x$terms),
             adjust.across = x$adjust_across,
             family.scope = x$family_scope, alpha = x$alpha,
             level = x$level, stringsAsFactors = FALSE)
}

# Caterpillar: conditional predictions ordered, pointwise plug-in
# intervals, truncation declared when only the extremes are shown.
.mf_caterpillar_plot <- function(object, group = NULL, level = .95,
                                 color = NULL, max_levels = 60L,
                                 language = c("pt", "en")) {
  language <- match.arg(language)
  tr <- function(pt, en) if (language == "pt") pt else en
  z <- mixed_blup(object, group = group, format = "table", level = level)
  if (!nrow(z)) stop("No conditional predictions to plot.", call. = FALSE)
  z <- z[is.finite(z$estimate), , drop = FALSE]
  total <- nrow(z)
  z <- z[order(z$estimate), , drop = FALSE]
  truncated <- total > max_levels
  if (truncated) {
    keep <- unique(c(seq_len(max_levels %/% 2L),
                     seq.int(total - max_levels %/% 2L + 1L, total)))
    z <- z[keep, , drop = FALSE]
  }
  z$rank <- seq_len(nrow(z))
  cols <- .mf_resolve_color(color, 1L, "single")
  pred <- unique(z$prediction)
  cap <- c(
    sprintf(tr("Intervalos pontuais plug-in de %.1f%% (par\u00e2metros estimados); intervalos sobrepostos n\u00e3o separam n\u00edveis vizinhos.",
               "Pointwise plug-in %.1f%% intervals (fitted parameters); overlapping intervals do not separate neighbouring levels."),
            100 * level),
    paste(tr("Predi\u00e7\u00e3o:", "Prediction:"), paste(pred, collapse = "; ")),
    if (truncated) sprintf(tr("Truncado: %d de %d n\u00edveis (extremos).",
                              "Truncated: %d of %d levels (extremes)."),
                           nrow(z), total))
  p <- ggplot2::ggplot(z, ggplot2::aes(x = .data$estimate,
                                       y = .data$rank)) +
    ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = .data$conf.low, xmax = .data$conf.high),
      orientation = "y", width = .25, colour = cols$values) +
    ggplot2::geom_point(colour = cols$values, size = 1.8) +
    ggplot2::scale_y_continuous(
      breaks = z$rank,
      labels = paste(z$group, z$level, z$term, sep = " / ")) +
    .mf_theme() +
    ggplot2::labs(
      x = tr("Predi\u00e7\u00e3o condicional (escala do modelo)",
             "Conditional prediction (model scale)"),
      y = NULL,
      title = tr("Caterpillar de predi\u00e7\u00f5es condicionais",
                 "Caterpillar of conditional predictions"),
      caption = paste(vapply(cap, function(s)
        paste(strwrap(s, 80), collapse = "\n"), character(1)),
        collapse = "\n")) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
  attr(p, "mixedflow_plot_audit") <- list(data = z, total = total,
                                          truncated = truncated,
                                          level = level)
  .mf_finish_plot(p, "caterpillar", cols$label,
                  sprintf("Caterpillar plot of %d conditional predictions ordered by estimate, with pointwise plug-in %.1f%% intervals around zero.",
                          nrow(z), 100 * level))
}

# Shrinkage: observed group deviation (response mean minus overall mean)
# versus conditional prediction; the 45-degree line is no pooling and
# the fitted slope summarises partial pooling. Declared descriptive:
# fixed-effect adjustment is not removed from the observed deviation.
.mf_shrinkage_plot <- function(object, group = NULL, color = NULL,
                               language = c("pt", "en")) {
  language <- match.arg(language)
  tr <- function(pt, en) if (language == "pt") pt else en
  if (!inherits(object, "mixedflow_fit") || is.null(object$data))
    stop("Shrinkage plot requires a mixedflow_fit with stored data.",
         call. = FALSE)
  z <- mixed_blup(object, group = group, format = "table")
  z <- z[z$term == "(Intercept)" & is.finite(z$estimate), , drop = FALSE]
  if (!nrow(z))
    stop("Shrinkage plot needs random-intercept predictions.", call. = FALSE)
  grp <- unique(z$group)
  if (length(grp) != 1L)
    stop("Shrinkage plot shows one grouping factor; declare `group`.",
         call. = FALSE)
  resp <- .mf_response_name(object)
  d <- object$data
  if (is.null(resp) || !all(c(resp, grp) %in% names(d)) ||
      !is.numeric(d[[resp]]))
    stop("Observed group deviations unavailable for this response/group.",
         call. = FALSE)
  means <- tapply(d[[resp]], d[[grp]], mean)
  z$observed <- as.numeric(means[as.character(z$level)]) -
    mean(d[[resp]])
  z <- z[is.finite(z$observed), , drop = FALSE]
  if (nrow(z) < 3L)
    stop("Shrinkage plot needs at least three levels.", call. = FALSE)
  slope <- stats::cov(z$observed, z$estimate) / stats::var(z$observed)
  cols <- .mf_resolve_color(color, 1L, "single")
  ratio <- if ("term.variance" %in% names(z) &&
               is.finite(z$term.variance[1L]) && z$term.variance[1L] > 0)
    stats::var(z$estimate) / z$term.variance[1L] else NA_real_
  cap <- c(
    tr("Linha tracejada: sem pooling (45 graus). Desvio observado n\u00e3o remove ajuste de efeitos fixos; leitura descritiva.",
       "Dashed line: no pooling (45 degrees). Observed deviation does not remove fixed-effect adjustment; descriptive reading."),
    sprintf(tr("Inclina\u00e7\u00e3o ajustada %.3f; raz\u00e3o var(predicoes)/var(termo) = %s (< 1 sob encolhimento).",
               "Fitted slope %.3f; var(predictions)/var(term) = %s (< 1 under shrinkage)."),
            slope, if (is.finite(ratio)) sprintf("%.3f", ratio) else "NA"))
  p <- ggplot2::ggplot(z, ggplot2::aes(x = .data$observed,
                                       y = .data$estimate)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2,
                         colour = "grey50") +
    ggplot2::geom_smooth(method = "lm", se = FALSE,
                         colour = cols$values, linewidth = .7) +
    ggplot2::geom_point(colour = cols$values, size = 2) +
    ggplot2::geom_text(ggplot2::aes(label = .data$level), size = 3,
                       vjust = -0.7, check_overlap = TRUE) +
    .mf_theme() +
    ggplot2::labs(
      x = tr("Desvio observado da m\u00e9dia do grupo",
             "Observed group-mean deviation"),
      y = tr("Predi\u00e7\u00e3o condicional (BLUP/moda)",
             "Conditional prediction (BLUP/mode)"),
      title = tr("Encolhimento (partial pooling)",
                 "Shrinkage (partial pooling)"),
      caption = paste(vapply(cap, function(s)
        paste(strwrap(s, 80), collapse = "\n"), character(1)),
        collapse = "\n")) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
  attr(p, "mixedflow_plot_audit") <- list(data = z, slope = slope,
                                          variance_ratio = ratio)
  .mf_finish_plot(p, "shrinkage", cols$label,
                  sprintf("Shrinkage plot for %d levels of %s: conditional predictions against observed group deviations, fitted slope %.3f against the no-pooling diagonal.",
                          nrow(z), grp, slope))
}
