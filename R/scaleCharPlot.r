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
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param color color of the line.
#' @param title title for the plot.
#'
#' @return a ggplot object.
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
scaleCharPlot <- function(model,
                          theta_range = c(-4, 4),
                          color = "#A3302F",
                          title = "Scale Characteristic Curve") {

  check_model(model)
  theta <- theta_grid(theta_range)
  d <- data.frame(theta = theta,
                  score = mirt::expected.test(model, matrix(theta)))

  ggplot2::ggplot(d, ggplot2::aes(x = .data[["theta"]], y = .data[["score"]])) +
    ggplot2::geom_line(color = color, linewidth = ggmirt_linewidth) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), y = expression(T(theta)),
                  title = title)
}
