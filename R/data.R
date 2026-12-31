#' Load a mixedFlowR teaching dataset
#'
#' Reads one of the small, frozen simulated datasets shipped with the package.
#' These data are intended for examples, tests and teaching; they are not empirical evidence.
#'
#' @param name One of `splitplot`, `longitudinal`, `counts`, `binomial`, `beta`,
#'   `spatial`, `met`, `growth`, or `dose_response`.
#' @return A data frame.
#' @export
#' @examples
#' # Scenario 1: split-plot teaching data, structure and first rows
#' library(mixedFlowR)
#' d1 <- mixed_data("splitplot")
#' dim(d1)
#' head(d1)
#' # Scenario 2: count data summarized by treatment
#' library(mixedFlowR)
#' d2 <- mixed_data("counts")
#' aggregate(count ~ treatment, data = d2, FUN = mean)
#' # Scenario 3: multi-environment trial data, support per environment
#' library(mixedFlowR)
#' d3 <- mixed_data("met")
#' table(d3$environment)
#' head(d3)
#' @references
#' Morris, T. P., White, I. R. and Crowther, M. J. (2019).
#' Using simulation studies to evaluate statistical methods.
#' *Statistics in Medicine*, 38(11), 2074--2102.
#' \doi{10.1002/sim.8086}
#'
#' Gomez, K. A. and Gomez, A. A. (1984). *Statistical Procedures
#' for Agricultural Research*, 2nd edition. Wiley, New York.
mixed_data <- function(name = c("splitplot", "longitudinal", "counts", "binomial", "beta", "spatial", "met", "growth", "dose_response")) {
  name <- match.arg(name)
  p <- system.file("extdata", paste0(name, ".csv"), package = "mixedFlowR")
  if (!nzchar(p)) stop("Teaching dataset was not found in the installed package.", call. = FALSE)
  utils::read.csv(p, stringsAsFactors = TRUE)
}
