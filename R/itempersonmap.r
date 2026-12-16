#' Item person map
#'
#' Takes a fitted mirt model and draws an item-person map (also known as a
#' Wright map): the distribution of person abilities on top, and the item
#' locations on the same theta scale below. Works for dichotomous models and
#' for polytomous models with ordered categories, where each threshold is
#' shown (see [itemDist()]).
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range of
#'   both panels. Widened automatically if any item location falls outside it
#'   (see [itemDist()]).
#' @param title title for the plot.
#' @param margin margins (in cm) around the top figure. Sometimes one might
#'   want to adjust this.
#' @param density logical; if `TRUE`, a smoothed density curve is plotted
#'   instead of a histogram.
#' @param color color of the item points for dichotomous items. For
#'   polytomous items, thresholds are colored automatically.
#' @param shape shape of the item points, defaults to triangles (17).
#' @param size size of the item points, defaults to 2.5.
#' @param theme any ggplot theme, applied to both panels. Defaults to
#'   [theme_ggmirt()].
#' @param ci,ci_level whether to draw confidence intervals around the item
#'   locations, and their level; see [itemDist()].
#' @param ... further arguments passed to [itemDist()], e.g. `colors`.
#'
#' @section How to read this plot:
#' The map shows whether the items are located where the people are. Ideally,
#' the item locations in the lower panel cover the range in which most persons
#' in the upper panel fall. If the items lie mostly below the persons, the test
#' is too easy for this sample; if they lie above, it is too difficult. People
#' in regions without items are measured with little precision.
#'
#' @return a plot grid as returned by `cowplot::plot_grid()`.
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
#' itempersonMap(mod)
#'
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' itempersonMap(mod_grm)
#'
itempersonMap <- function(model,
                          theta_range = c(-4, 4),
                          title = "Item Person Map",
                          margin = c(1, 0, -1.5, 0),
                          density = FALSE,
                          color = "#A3302F",
                          shape = 17,
                          size = 2.5,
                          theme = theme_ggmirt(),
                          ...,
                          ci = FALSE,
                          ci_level = .95) {

  check_model(model)
  theta_grid(theta_range)  # validates the range

  # Both panels share one theta axis, so widen it for the item locations here
  # rather than letting itemDist() widen only the lower panel.
  locations <- location_extent(
    location_data(model, requested_level(ci, ci_level))
  )
  theta_range <- widen_theta_range(theta_range, locations)

  p1 <- personDist(model, theta_range = theta_range, density = density) +
    theme +
    ggplot2::theme(plot.margin = ggplot2::unit(margin, "cm")) +
    ggplot2::labs(title = title)
  p2 <- itemDist(model, theta_range = theta_range, shape = shape,
                 color = color, size = size, ci = ci, ci_level = ci_level, ...) +
    theme

  cowplot::plot_grid(p1, p2,
                     nrow = 2,
                     rel_heights = c(1.5, 2.5),
                     align = "hv",
                     axis = "tlbr")
}
