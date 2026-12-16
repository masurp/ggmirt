#' Plotting conditional reliability
#'
#' Takes a fitted mirt model and plots the conditional reliability curve,
#' \eqn{r_{xx}(\theta) = I(\theta) / (I(\theta) + 1/\sigma^2)}, where
#' \eqn{I(\theta)} is the test information and \eqn{\sigma^2} the estimated
#' latent variance. Inspired by code from Phil Chalmers (author of `mirt`).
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
#' The curve shows the reliability of the test as a function of theta, on the
#' familiar metric from 0 to 1. Unlike a single coefficient such as Cronbach's
#' alpha, it shows for which people the test is reliable. Common benchmarks
#' (e.g. .70 or .80) can be applied to find the range of theta in which the
#' test is sufficiently reliable. For multiple-group models, there is one curve
#' per group, based on the latent variance of that group.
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
#' conRelPlot(mod)
#'
#' # Confidence band (needs standard errors)
#' mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' conRelPlot(mod_se, ci = TRUE)
#'
conRelPlot <- function(model,
                       theta_range = c(-4, 4),
                       color = "#A3302F",
                       title = "Conditional Reliability",
                       ci = FALSE,
                       ci_level = .95) {

  check_model(model, groups = TRUE)
  d <- test_data(model, theta_grid(theta_range), "reliability",
                 requested_level(ci, ci_level))
  names(d)[names(d) == "value"] <- "rxx"

  curve_plot(d, "theta", "rxx", color) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    theme_ggmirt() +
    ggplot2::labs(title = title, x = expression(theta),
                  y = expression(r[xx](theta)))
}
