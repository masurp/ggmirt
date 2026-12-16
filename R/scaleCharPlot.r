#' Scale Characteristic Curve
#'
#' Once model-based theta score estimates are computed, it often is of
#' interest to transform those estimates into the original scale metric. A
#' scale characteristic function transforms estimated theta scores to expected
#' true scores (sum scores) in the original scale metric, which provides a more
#' familiar frame of reference for interpreting scores. This function
#' visualizes that transformation. Works for dichotomous, polytomous and mixed
#' item types.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param color color of the line. Ignored for multiple-group models, where
#'   color distinguishes the groups.
#' @param title title for the plot.
#' @param ci logical; if `TRUE`, draw pointwise confidence bands that show how
#'   uncertain the curves are, given the standard errors of the item
#'   parameters (delta method). Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' The curve translates theta into the expected sum score. It shows which sum
#' score a person with a given theta is expected to obtain. Where the curve is
#' steep, a small difference in theta leads to a large difference in the sum
#' score, so the sum score distinguishes well between people. Where it is flat
#' (typically at the extremes), people with different values of theta obtain
#' nearly the same sum score.
#'
#' For a multiple-group model, the distance between the curves shows how much
#' differential item functioning adds up across the test: people with the same
#' theta, but from different groups, are expected to obtain different sum
#' scores wherever the curves diverge.
#'
#' @return a ggplot object.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' scaleCharPlot(mod)
#'
#' # Confidence band (needs standard errors)
#' mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' scaleCharPlot(mod_se, ci = TRUE)
#'
scaleCharPlot <- function(model,
                          theta_range = c(-4, 4),
                          color = "#A3302F",
                          title = "Scale Characteristic Curve",
                          ci = FALSE,
                          ci_level = .95) {

  check_model(model, groups = TRUE)
  d <- test_data(model, theta_grid(theta_range), "score",
                 requested_level(ci, ci_level))
  names(d)[names(d) == "value"] <- "score"

  curve_plot(d, "theta", "score", color) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), y = expression(T(theta)),
                  title = title)
}
