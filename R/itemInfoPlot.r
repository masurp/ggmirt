#' Plotting item information curves
#'
#' Takes a fitted mirt model and plots item information curves. Works for any
#' unidimensional model, including polytomous and mixed item types.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param items items to plot, as indices or names. Defaults to all items.
#' @param facet logical; if `TRUE` each item gets its own panel. If `FALSE`
#'   (default), all items are drawn in one panel, colored by item. With more
#'   than eight items, colors can no longer be told apart and all lines are
#'   drawn in grey; select items with `items` or use `facet = TRUE` instead.
#' @param title title for the plot.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param legend logical; whether to show the item legend when
#'   `facet = FALSE`. Defaults to showing it for up to eight items, that is,
#'   as long as the items have distinct colors. The legend of the groups in a
#'   multiple-group model is always shown.
#' @param ci logical; if `TRUE`, draw pointwise confidence bands that show how
#'   uncertain the curves are, given the standard errors of the item
#'   parameters (delta method). Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' Each curve shows how precisely one item measures across the theta scale.
#' An item is most informative around its location (its difficulty, or the
#' range covered by its thresholds), and the more it discriminates, the
#' higher its curve. Items with low and flat curves contribute little to the
#' test. Ideally, the peaks of the items are spread over the range of theta
#' in which the test is supposed to measure.
#'
#' For multiple-group models, groups are distinguished by color if
#' `facet = TRUE`, and by line type otherwise.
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
#' itemInfoPlot(mod)
#' itemInfoPlot(mod, items = c(1, 3), legend = FALSE)
#'
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' itemInfoPlot(mod_grm, facet = TRUE)
#'
itemInfoPlot <- function(model,
                         items = NULL,
                         facet = FALSE,
                         title = "Item Information Curves",
                         theta_range = c(-4, 4),
                         legend = NULL,
                         ci = FALSE,
                         ci_level = .95) {

  check_model(model, groups = TRUE)
  d <- info_data(model, theta_grid(theta_range), items,
                 requested_level(ci, ci_level))

  item_curve_plot(d, "info", facet, legend) +
    ggplot2::labs(x = expression(theta), y = expression(I(theta)),
                  title = title) +
    theme_ggmirt()
}
