# Print and summary methods for mixedFlowR result classes.
# These methods only display stored audit information; they never refit,
# simplify or substitute a model, and they do not change any export.

.mf_show <- function(lines) {
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  invisible(NULL)
}

.mf_kv <- function(label, value) {
  if (is.null(value) || !length(value)) return(character())
  value <- paste(as.character(value), collapse = ", ")
  if (!nzchar(value)) return(character())
  paste0(label, ": ", value)
}

.mf_num <- function(x, digits = 4L) {
  if (is.null(x) || length(x) != 1L || !is.numeric(x) || !is.finite(x))
    return(NULL)
  format(signif(x, digits), trim = TRUE)
}

.mf_status_counts <- function(status) {
  if (is.null(status) || !length(status)) return(NULL)
  tab <- table(status)
  paste(paste0(names(tab), "=", as.integer(tab)), collapse = ", ")
}

.mf_new_summary <- function(title, lines = character(), tables = list()) {
  structure(list(title = title, lines = lines, tables = tables),
            class = "mixedflow_summary")
}

#' Print and summary methods for mixedFlowR objects
#'
#' Compact display methods for the result classes returned by mixedFlowR
#' functions. Print methods show the engine, design-audit status,
#' convergence evidence and stored warnings without dumping the native
#' model object; summary methods add the stored coefficient, variance,
#' ledger or interval tables when they are available. Neither method
#' refits or modifies the model.
#'
#' @param x,object A mixedFlowR result object.
#' @param ... Additional arguments, currently ignored except where passed
#'   to the underlying data-frame or `aovlist` print method.
#' @return Print methods return `x` invisibly. Summary methods return a
#'   `mixedflow_summary` object with `title`, `lines` and `tables`
#'   components.
#' @name mixedflow-methods
#' @references
#' Bates, D., Maechler, M., Bolker, B. and Walker, S. (2015).
#' Fitting linear mixed-effects models using lme4. *Journal of
#' Statistical Software*, 67(1), 1--48. \doi{10.18637/jss.v067.i01}
#'
#' Pinheiro, J. C. and Bates, D. M. (2000). *Mixed-Effects Models in S
#' and S-PLUS*. Springer, New York.
#' @examples
#' # Example 1: print and summary of a fitted model (own simulated data)
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   set.seed(11)
#'   d1 <- expand.grid(block = factor(1:6), trt = factor(c("a", "b")))
#'   d1$y <- 10 + 2 * (d1$trt == "b") + rnorm(6, 0, 1)[d1$block] +
#'     rnorm(nrow(d1), 0, 0.5)
#'   m1 <- mixed_fit(y ~ trt + (1 | block), d1)
#'   print(m1)
#'   summary(m1)
#' }
#' # Example 2: design audit and covariance specification display
#' library(mixedFlowR)
#' set.seed(12)
#' d2 <- mixed_data("splitplot")
#' print(mixed_design_audit(d2, "yield", block = "block",
#'                          whole = "variety", sub = "nitrogen"))
#' print(mixed_covariance("ar1", time = "time", group = "subject"))
#' print(mixed_tour("splitplot"))
#' # Example 3: diagnostics and a small bootstrap ledger display
#' library(mixedFlowR)
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'     requireNamespace("withr", quietly = TRUE)) {
#'   set.seed(13)
#'   d3 <- expand.grid(subject = factor(1:8), time = 0:3)
#'   d3$y <- 5 + 0.4 * d3$time + rnorm(8, 0, 1)[d3$subject] +
#'     rnorm(nrow(d3), 0, 0.4)
#'   m3 <- mixed_fit(y ~ time + (1 | subject), d3)
#'   print(mixed_diagnose(m3))
#'   print(suppressWarnings(mixed_boot(m3, B = 25, seed = 3)))
#' }
NULL

#' @rdname mixedflow-methods
#' @export
print.mixedflow_fit <- function(x, ...) {
  m <- x$model
  ll <- tryCatch(stats::logLik(m), error = function(e) NULL)
  lines <- c(
    paste0("mixedflow_fit (engine: ", x$engine, ", model class: ",
           paste(class(m), collapse = "/"), ")"),
    .mf_kv("Formula", tryCatch(.mf_formula_text(stats::formula(m)),
                                error = function(e) NULL)),
    .mf_kv("Observations", tryCatch(stats::nobs(m),
                                     error = function(e) NULL)),
    .mf_kv("logLik", if (is.null(ll)) NULL else .mf_num(as.numeric(ll))),
    .mf_kv("AIC", .mf_num(tryCatch(stats::AIC(m),
                                    error = function(e) NULL))),
    .mf_kv("Analysis rows verified",
           if (isTRUE(x$audit$sample$verified)) "yes" else
             paste0("no (", x$audit$sample$reason, ")")),
    .mf_kv("Design audit",
           if (is.null(x$design)) "not declared" else
             "declared (not model-certified)"),
    .mf_kv("Fit warnings", if (length(x$warnings))
      paste0(length(x$warnings), ": ",
             paste(utils::head(x$warnings, 3L), collapse = "; ")) else "none")
  )
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_fit <- function(object, ...) {
  m <- object$model
  tables <- list()
  fixed <- tryCatch({
    co <- stats::coef(summary(m))
    if (is.matrix(co)) as.data.frame(co) else NULL
  }, error = function(e) NULL)
  if (!is.null(fixed)) tables$fixed_effects <- fixed
  variance <- tryCatch(.mf_tidy_varcorr(object), error = function(e) NULL)
  if (is.data.frame(variance) && nrow(variance))
    tables$variance_components <- variance
  lines <- c(
    .mf_kv("Engine", object$engine),
    .mf_kv("Formula", tryCatch(.mf_formula_text(stats::formula(m)),
                                error = function(e) NULL)),
    .mf_kv("Observations", tryCatch(stats::nobs(m),
                                     error = function(e) NULL)),
    .mf_kv("Fit warnings", if (length(object$warnings))
      paste(object$warnings, collapse = "; ") else "none"),
    if (!length(tables))
      "No coefficient or variance table is available for this engine; inspect the native model in $model."
  )
  .mf_new_summary("Summary of mixedflow_fit", lines, tables)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_summary <- function(x, ...) {
  .mf_show(c(x$title, x$lines))
  for (nm in names(x$tables)) {
    cat("\n", nm, ":\n", sep = "")
    print(x$tables[[nm]], ...)
  }
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_boot <- function(x, ...) {
  lines <- c(
    paste0("mixedflow_boot (statistic: ", x$statistic,
           ", engine: ", x$engine, ")"),
    .mf_kv("Replicates requested (B)", x$B),
    .mf_kv("Method / interval", paste(x$method, "/", x$interval)),
    .mf_kv("Level", x$level),
    .mf_kv("Seed", x$seed),
    .mf_kv("Design status", x$design_status),
    .mf_kv("Ledger status",
           if (!is.null(x$ledger)) .mf_status_counts(x$ledger$status) else
             x$audit_status),
    .mf_kv("Scope", x$scope),
    .mf_kv("Few blocks (<8 levels; nominal interval may undercover)",
           if (isTRUE(x$few_blocks)) paste0("YES (min levels = ",
             x$min_levels, ")") else NULL),
    .mf_kv("Wild clusters / weights",
           if (!is.null(x$wild)) paste0(x$wild$clusters, " / ",
             x$wild$weights) else NULL)
  )
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_boot <- function(object, ...) {
  tables <- list()
  if (!is.null(object$ledger)) tables$ledger <- object$ledger
  if (!is.null(object$confint)) {
    ci <- as.data.frame(object$confint)
    if (!is.null(object$t0) && length(object$t0) == nrow(ci))
      ci <- data.frame(parameter = names(object$t0),
                       estimate = unname(object$t0), ci,
                       row.names = NULL, check.names = FALSE)
    tables$intervals <- ci
  }
  if (!is.null(object$stability)) tables$stability <- object$stability
  .mf_new_summary(
    "Summary of mixedflow_boot",
    c(.mf_kv("Statistic", object$statistic),
      .mf_kv("Replicates requested (B)", object$B),
      .mf_kv("Ledger status",
             if (!is.null(object$ledger))
               .mf_status_counts(object$ledger$status)),
      .mf_kv("Scope", object$scope)),
    tables)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_batch <- function(x, ...) {
  lines <- c(
    "mixedflow_batch",
    .mf_kv("Responses", x$responses),
    .mf_kv("Terms", x$terms),
    .mf_kv("Factors", x$factors),
    .mf_kv("Adjustment across responses", x$adjust_across),
    .mf_kv("Family scope", x$family_scope),
    .mf_kv("Alpha / level", paste(x$alpha, "/", x$level)),
    .mf_kv("Ledger status",
           if (!is.null(x$ledger) && "status" %in% names(x$ledger))
             .mf_status_counts(x$ledger$status))
  )
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_batch <- function(object, ...) {
  tables <- list()
  if (!is.null(object$ledger)) tables$ledger <- object$ledger
  if (!is.null(object$tests)) tables$tests <- object$tests
  .mf_new_summary(
    "Summary of mixedflow_batch",
    c(.mf_kv("Responses", object$responses),
      .mf_kv("Terms", object$terms),
      .mf_kv("Adjustment across responses", object$adjust_across),
      .mf_kv("Family scope", object$family_scope)),
    tables)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_audit <- function(x, ...) {
  empty <- if (is.data.frame(x$balance) && nrow(x$balance) &&
               "n" %in% names(x$balance)) sum(x$balance$n == 0) else NULL
  lines <- c(
    "mixedflow_audit (design audit; randomization is declared, not inferred)",
    .mf_kv("Rows", x$n),
    .mf_kv("Roles", paste(paste0(names(x$roles), "=", x$roles),
                           collapse = ", ")),
    .mf_kv("Empty declared cells", empty),
    .mf_kv("Undeclared treatments", x$undeclared_treatments),
    .mf_kv("Warnings", if (length(x$warnings))
      paste0(length(x$warnings), ": ",
             paste(utils::head(x$warnings, 4L), collapse = "; ")) else "none")
  )
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_audit <- function(object, ...) {
  tables <- list()
  if (is.data.frame(object$balance) && nrow(object$balance))
    tables$balance <- object$balance
  if (is.data.frame(object$hierarchy) && nrow(object$hierarchy))
    tables$hierarchy <- object$hierarchy
  .mf_new_summary(
    "Summary of mixedflow_audit",
    c(.mf_kv("Rows", object$n),
      .mf_kv("Roles", paste(paste0(names(object$roles), "=",
                                    object$roles), collapse = ", ")),
      .mf_kv("Warnings", if (length(object$warnings))
        paste(object$warnings, collapse = "; ") else "none")),
    tables)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_diagnostics <- function(x, ...) {
  lines <- c(
    paste0("mixedflow_diagnostics (engine: ", x$engine, ")"),
    .mf_kv("Converged", if (isTRUE(x$converged)) "yes" else
      if (identical(x$converged, FALSE)) "no" else "unknown (NA)"),
    .mf_kv("Singular", if (isTRUE(x$singular)) "yes" else
      if (identical(x$singular, FALSE)) "no" else "unknown (NA)"),
    .mf_kv("Singularity pattern", x$singular_pattern),
    .mf_kv("Convergence messages",
           if (length(x$convergence_messages))
             paste(x$convergence_messages, collapse = "; ")),
    .mf_kv("Residuals", paste0(x$residual_status,
                               if (!is.null(x$residual_error))
                                 paste0(" (", x$residual_error, ")"))),
    .mf_kv("Residual rows",
           if (is.data.frame(x$residuals)) nrow(x$residuals))
  )
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_diagnostics <- function(object, ...) {
  tables <- list()
  if (is.data.frame(object$variance) && nrow(object$variance))
    tables$variance_components <- object$variance
  if (is.data.frame(object$residuals) && nrow(object$residuals))
    tables$residual_head <- utils::head(object$residuals, 10L)
  .mf_new_summary(
    "Summary of mixedflow_diagnostics",
    c(.mf_kv("Engine", object$engine),
      .mf_kv("Converged", object$converged),
      .mf_kv("Singular", object$singular),
      .mf_kv("Residuals", object$residual_status)),
    tables)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_covariance <- function(x, ...) {
  .mf_show(c(
    "mixedflow_covariance specification",
    .mf_kv("Type", x$type),
    .mf_kv("Time/order variable", x$time),
    .mf_kv("Grouping variable", x$group),
    .mf_kv("Spatial coordinates", x$spatial)))
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_covariance <- function(object, ...) {
  .mf_new_summary(
    "Summary of mixedflow_covariance specification",
    c(.mf_kv("Type", object$type),
      .mf_kv("Time/order variable", object$time),
      .mf_kv("Grouping variable", object$group),
      .mf_kv("Spatial coordinates", object$spatial),
      "A specification only; no covariance parameters have been estimated."))
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_tour <- function(x, ...) {
  lines <- c(paste0("mixedflow_tour: ", x$topic),
             paste0("  ", x$steps$step, ". ", x$steps$instruction),
             if (!is.null(x$artifact)) "Artifact: fitted example stored in $artifact.")
  .mf_show(lines)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
summary.mixedflow_tour <- function(object, ...) {
  .mf_new_summary(paste0("Summary of mixedflow_tour: ", object$topic),
                  character(),
                  list(steps = object$steps))
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_table <- function(x, ...) {
  caption <- attr(x, "caption")
  if (!is.null(caption) && nzchar(caption)) cat(caption, "\n", sep = "")
  y <- x
  class(y) <- setdiff(class(y), "mixedflow_table")
  print(y, ...)
  invisible(x)
}

#' @rdname mixedflow-methods
#' @export
print.mixedflow_legacy_splitplot <- function(x, ...) {
  spec <- attr(x, "mixedflow_spec")
  cat("mixedflow_legacy_splitplot (legacy split-plot ANOVA strata)\n")
  if (!is.null(spec))
    cat("Response: ", spec$response, "; block: ", spec$block,
        "; whole plot: ", spec$whole, "; subplot: ", spec$sub, "\n",
        sep = "")
  NextMethod()
  invisible(x)
}
