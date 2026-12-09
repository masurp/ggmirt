#' Plotting item characteristic curves
#'
#' Takes a fitted mirt model and plots item characteristic curves (trace
#' lines) for any unidimensional model. If all items are dichotomous, each
#' item is shown as the probability of a correct (highest-category) response.
#' If any item is polytomous (e.g. graded response, (generalized) partial
#' credit, nominal), the probability of every response category is shown, with
#' categories distinguished by color.
#'
#' Response categories are labelled as mirt scores them: consecutive values
#' starting at the lowest observed response. This matches the raw data when
#' every response option was used. If an option was never chosen (e.g. an item
#' scored 1, 2, 4 with no 3), mirt recodes the item to consecutive values when
#' fitting (it prints a message saying so) and does not keep the original
#' values, so the labels show the recoded values (1, 2, 3).
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param items items to plot, as indices or names. Defaults to all items.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param title title for the plot.
#' @param n.answers deprecated and ignored. The number of response categories
#'   is now taken from the model.
#' @param facet logical; if `TRUE` (default) each item gets its own panel. If
#'   `FALSE`, all items are drawn in one panel, colored by item. With more
#'   than eight items, colors can no longer be told apart and all lines are
#'   drawn in grey; select items with `items` or use `facet = TRUE` instead.
#' @param legend logical; whether to show the color legend. Defaults to
#'   showing it when the colors encode response categories, or when they
#'   encode up to eight items (`facet = FALSE`), that is, as long as the items
#'   have distinct colors.
#'
#' @section How to read this plot:
#' For dichotomous items, the curve shows the probability of a correct
#' response as a function of theta. Its position reflects the difficulty of
#' the item (further right means more difficult) and its steepness the
#' discrimination. Flat curves indicate items that hardly distinguish between
#' people with low and high values of theta. For polytomous items, there is
#' one curve per response category. Ideally, each category is the most likely
#' response in some range of theta. A category whose curve is never the
#' highest is rarely the best description of a person and may be merged with
#' a neighboring category.
#'
#' @return a ggplot object.
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' # Dichotomous items
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' tracePlot(mod)
#' tracePlot(mod, items = c(1, 2, 3), theta_range = c(-5, 5),
#'           facet = FALSE)
#'
#' # Polytomous items (graded response model)
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' tracePlot(mod_grm)
#' tracePlot(mod_grm, items = c("Comfort", "Work"))
#'
tracePlot <- function(model,
                      items = NULL,
                      theta_range = c(-4, 4),
                      title = "Item Characteristic Curves",
                      n.answers = NULL,
                      facet = TRUE,
                      legend = NULL) {

  check_model(model)
  if (!is.null(n.answers)) {
    warning(
      "`n.answers` is deprecated and ignored; the number of response ",
      "categories is taken from the model.",
      call. = FALSE
    )
  }

  d <- trace_data(model, theta_grid(theta_range), items)
  all_dichotomous <- all(d$dichotomous)

  if (all_dichotomous) {
    # Probability of the higher (correct) response only.
    d <- d[d$top, , drop = FALSE]
  }

  labs_common <- ggplot2::labs(
    x = expression(theta), y = expression(P(theta)), title = title
  )

  if (isTRUE(facet)) {
    if (all_dichotomous) {
      p <- ggplot2::ggplot(d, ggplot2::aes(.data[["theta"]], .data[["prob"]])) +
        ggplot2::geom_line(color = ggmirt_colors$accent,
                           linewidth = ggmirt_linewidth)
      color_is_category <- FALSE
    } else {
      p <- ggplot2::ggplot(d, ggplot2::aes(
        .data[["theta"]], .data[["prob"]], color = .data[["category"]]
      )) +
        ggplot2::geom_line(linewidth = ggmirt_linewidth) +
        scale_color_ordinal(nlevels(d$category)) +
        ggplot2::labs(color = "Response")
      color_is_category <- TRUE
    }
    p <- p + ggplot2::facet_wrap(~item)
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(
      .data[["theta"]], .data[["prob"]],
      color = .data[["item"]],
      group = interaction(.data[["item"]], .data[["category"]])
    )) +
      ggplot2::geom_line(linewidth = ggmirt_linewidth) +
      scale_color_items(nlevels(d$item)) +
      ggplot2::labs(color = "Item")
    color_is_category <- FALSE
  }

  if (is.null(legend)) {
    legend <- color_is_category ||
      (!isTRUE(facet) && nlevels(d$item) <= length(ggmirt_categorical))
  }
  if (isFALSE(legend)) {
    p <- p + ggplot2::guides(color = "none")
  }

  p +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = c(0, .5, 1)) +
    labs_common +
    theme_ggmirt()
}
