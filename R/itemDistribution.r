#' Item difficulty distribution
#'
#' Visualizes the distribution of item location parameters (difficulties) from
#' a fitted mirt model. For dichotomous items a single difficulty (b) per item
#' is plotted. For polytomous items with ordered categories (e.g. graded
#' response, (generalized) partial credit), every threshold parameter is shown
#' as a separately colored point, from light (lowest) to dark (highest). Items are sorted by their (mean) location.
#'
#' Nominal-response items have no difficulty parameters, and some item types
#' (e.g. `"grsm"`, `"sequential"`) cannot be converted to the IRT
#' parameterization by mirt; for those models the function stops with an
#' explanatory error.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 specifying the x-axis range
#'   (default: `c(-4, 4)`). The range is widened automatically (to whole
#'   numbers) if any item location falls outside it, up to -6 and 6.
#'   Locations beyond that (typically badly estimated items) are drawn at the
#'   edge of the axis and labelled with their value, e.g. "13.2 >". A range
#'   you set wider than +/-6 is kept. To zoom in deliberately, add
#'   `ggplot2::coord_cartesian(xlim = ...)` to the returned plot.
#' @param title character string for the plot title.
#' @param ... additional arguments passed to `geom_point()`, e.g. `size` or
#'   `shape` (defaults: triangles of size 2.5). `color` sets the point color
#'   when all items are dichotomous; it is ignored when thresholds are colored
#'   (use `colors` instead).
#' @param colors character vector of colors for the thresholds of polytomous
#'   items, passed to `scale_color_manual()`. Ignored when all items are
#'   dichotomous.
#'
#' @section How to read this plot:
#' Each point is the location of an item (or of one of its thresholds) on the
#' theta scale. Points further to the right belong to items that are more
#' difficult, or to categories that require more of the trait. A good test has
#' locations that are spread over the range in which it is supposed to
#' measure. Gaps indicate regions without informative items, and several items
#' at the same location are partly redundant.
#'
#' @return a ggplot object.
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' # Dichotomous model
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' itemDist(mod)
#' itemDist(mod, size = 3, shape = 17, color = "blue")
#'
#' # Graded response model
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' itemDist(mod_grm, size = 3, shape = 17)
#' itemDist(mod_grm, colors = c("b" = "black", "b1" = "steelblue",
#'                              "b2" = "orange", "b3" = "forestgreen"))
#'
itemDist <- function(model,
                     theta_range = c(-4, 4),
                     title = "Item Difficulty Distribution",
                     ...,
                     colors = NULL) {

  check_model(model)
  theta_grid(theta_range)  # validates the range
  d <- location_data(model)
  theta_range <- widen_theta_range(theta_range, d$value)

  # Sort items by their mean location.
  d$item <- stats::reorder(factor(d$item), d$value, FUN = mean)

  # Locations beyond the axis (only possible past the +/-6 cap of the
  # automatic widening) are drawn at its edge and labelled with their value.
  d$position <- pmin(pmax(d$value, theta_range[1]), theta_range[2])

  # Point defaults: triangles in the accent color, as in the package logo.
  dots <- utils::modifyList(list(shape = 17, size = 2.5), list(...))
  if (!is.null(dots[["colour"]])) {
    dots[["color"]] <- dots[["colour"]]
    dots[["colour"]] <- NULL
  }

  if (all(d$parameter == "b")) {
    # Dichotomous items: one location per item.
    if (is.null(dots[["color"]])) dots[["color"]] <- ggmirt_colors$accent
    p <- ggplot2::ggplot(d, ggplot2::aes(
      y = .data[["item"]], x = .data[["position"]]
    )) +
      do.call(ggplot2::geom_point, dots)
  } else {
    # Polytomous (or mixed) items: one point per threshold, colored from light
    # (lowest) to dark (highest). `color` is dropped so it does not override
    # the threshold colors.
    dots[["color"]] <- NULL
    d$parameter <- factor(
      d$parameter,
      levels = unique(d$parameter[order(nchar(d$parameter), d$parameter)])
    )

    p <- ggplot2::ggplot(d, ggplot2::aes(
      y = .data[["item"]], x = .data[["position"]], color = .data[["parameter"]]
    )) +
      do.call(ggplot2::geom_point, dots) +
      ggplot2::labs(color = "Threshold")

    p <- p + if (!is.null(colors)) {
      ggplot2::scale_color_manual(values = colors)
    } else {
      scale_color_ordinal(nlevels(d$parameter))
    }
  }

  outside <- outside_labels(d, theta_range)
  if (!is.null(outside)) {
    p <- p + ggplot2::geom_text(
      data = outside,
      ggplot2::aes(x = .data[["position"]], y = .data[["item"]],
                   label = .data[["label"]], hjust = .data[["hjust"]]),
      inherit.aes = FALSE, color = ggmirt_colors$ink2, size = 3
    )
  }

  p +
    ggplot2::scale_x_continuous(limits = theta_range) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), y = NULL, title = title)
}

# One label per item and axis edge for locations drawn at the edge, listing
# their actual values, e.g. "13.2 >" at the right edge or "< -7.0, -6.4" at
# the left edge. NULL if no location lies beyond the axis.
outside_labels <- function(d, theta_range) {
  out <- d[d$value != d$position, , drop = FALSE]
  if (nrow(out) == 0) {
    return(NULL)
  }
  out$side <- ifelse(out$value > theta_range[2], "right", "left")
  # Keep the label clear of the point drawn at the edge.
  offset <- .03 * diff(theta_range)
  groups <- split(out, list(out$item, out$side), drop = TRUE)
  labels <- lapply(groups, function(g) {
    values <- paste(sprintf("%.1f", sort(g$value)), collapse = ", ")
    right <- g$side[1] == "right"
    data.frame(
      item = g$item[1],
      position = g$position[1] + if (right) -offset else offset,
      label = if (right) paste(values, ">") else paste("<", values),
      hjust = if (right) 1 else 0,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, labels)
}
