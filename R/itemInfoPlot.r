#' Plotting item information curves
#'
#' Takes a fitted mirt model and plots item information curves. Works for any
#' unidimensional model, including polytomous and mixed item types.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param items items to plot, as indices or names. Defaults to all items.
#' @param facet logical; if `TRUE` each item gets its own panel. If `FALSE`
#'   (default), all items are drawn in one panel, colored by item. With more
#'   than eight items, colors can no longer be told apart and all lines are
#'   drawn in grey; select items with `items` or use `facet = TRUE` instead.
#' @param title title for the plot.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param legend logical; whether to show the item legend when
#'   `facet = FALSE`.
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
#' itemInfoPlot(mod)
#' itemInfoPlot(mod, items = c(1, 3), legend = TRUE)
#'
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' itemInfoPlot(mod_grm, facet = TRUE)
#'
itemInfoPlot <- function(model,
                         items = NULL,
                         facet = FALSE,
                         title = "Item Information Curves",
                         theta_range = c(-4, 4),
                         legend = FALSE) {

  check_model(model)
  d <- info_data(model, theta_grid(theta_range), items)

  if (isTRUE(facet)) {
    p <- ggplot2::ggplot(d, ggplot2::aes(.data[["theta"]], .data[["info"]])) +
      ggplot2::geom_line(color = ggmirt_colors$accent,
                         linewidth = ggmirt_linewidth) +
      ggplot2::facet_wrap(~item)
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(
      .data[["theta"]], .data[["info"]], color = .data[["item"]]
    )) +
      ggplot2::geom_line(linewidth = ggmirt_linewidth) +
      scale_color_items(nlevels(d$item)) +
      ggplot2::labs(color = "Item")

    if (isFALSE(legend)) {
      p <- p + ggplot2::guides(color = "none")
    }
  }

  p +
    ggplot2::labs(x = expression(theta), y = expression(I(theta)),
                  title = title) +
    theme_ggmirt()
}
