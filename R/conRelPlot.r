#' Plotting conditional reliability
#'
#' Takes a fitted mirt model and plots the conditional reliability curve,
#' \eqn{r_{xx}(\theta) = I(\theta) / (I(\theta) + 1/\sigma^2)}, where
#' \eqn{I(\theta)} is the test information and \eqn{\sigma^2} the estimated
#' latent variance. Inspired by code from Phil Chalmers (author of `mirt`).
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param color color of the line.
#' @param title title for the plot.
#'
#' @section How to read this plot:
#' The curve shows the reliability of the test as a function of theta, on the
#' familiar metric from 0 to 1. Unlike a single coefficient such as Cronbach's
#' alpha, it shows for which people the test is reliable. Common benchmarks
#' (e.g. .70 or .80) can be applied to find the range of theta in which the
#' test is sufficiently reliable.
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
#' conRelPlot(mod)
#'
conRelPlot <- function(model,
                       theta_range = c(-4, 4),
                       color = "#A3302F",
                       title = "Conditional Reliability") {

  check_model(model)
  theta <- theta_grid(theta_range)
  info <- mirt::testinfo(model, matrix(theta))
  latent_var <- mirt::coef(model, simplify = TRUE)$cov[1, 1]

  d <- data.frame(theta = theta, rxx = info / (info + 1 / latent_var))

  ggplot2::ggplot(d, ggplot2::aes(x = .data[["theta"]], y = .data[["rxx"]])) +
    ggplot2::geom_line(color = color, linewidth = ggmirt_linewidth) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    theme_ggmirt() +
    ggplot2::labs(title = title, x = expression(theta),
                  y = expression(r[xx](theta)))
}
