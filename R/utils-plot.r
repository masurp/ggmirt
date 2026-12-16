# Layers shared by the plots of test-level curves. `d` has the columns `x` and
# `y`, `group`, and `lower` and `upper` if a confidence band is wanted. Groups
# of a multiple-group model get distinct colors; otherwise the curve is drawn
# in `color`.
curve_plot <- function(d, x, y, color = ggmirt_colors$accent) {
  grouped <- nlevels(d$group) > 1
  mapping <- ggplot2::aes(x = .data[[x]], y = .data[[y]])
  if (grouped) {
    mapping <- utils::modifyList(mapping, ggplot2::aes(color = .data[["group"]]))
  }
  p <- ggplot2::ggplot(d, mapping)

  if (grouped) {
    if ("lower" %in% names(d)) {
      p <- p + band_layer(ggplot2::aes(fill = .data[["group"]])) +
        scale_fill_items(nlevels(d$group)) +
        ggplot2::labs(fill = "Group")
    }
    p + ggplot2::geom_line(linewidth = ggmirt_linewidth) +
      scale_color_items(nlevels(d$group)) +
      ggplot2::labs(color = "Group")
  } else {
    if ("lower" %in% names(d)) {
      p <- p + band_layer(fill = color)
    }
    p + ggplot2::geom_line(color = color, linewidth = ggmirt_linewidth)
  }
}

# Confidence band around a curve, behind the line.
band_layer <- function(mapping = NULL, ...) {
  limits <- ggplot2::aes(ymin = .data[["lower"]], ymax = .data[["upper"]])
  if (!is.null(mapping)) limits <- utils::modifyList(limits, mapping)
  ggplot2::geom_ribbon(limits, alpha = .18, color = NA, ...)
}

# One curve per item: each in its own panel (`facet`), or all in one panel and
# colored by item. Groups are distinguished by color in the first case and by
# line type in the second.
item_curve_plot <- function(d, y, facet, legend) {
  if (isTRUE(facet)) {
    return(curve_plot(d, "theta", y) + ggplot2::facet_wrap(~item))
  }

  n <- nlevels(d$item)
  p <- ggplot2::ggplot(d, ggplot2::aes(
    .data[["theta"]], .data[[y]], color = .data[["item"]]
  ))
  if ("lower" %in% names(d)) {
    p <- p +
      band_layer(ggplot2::aes(
        fill = .data[["item"]],
        group = interaction(.data[["item"]], .data[["group"]])
      )) +
      scale_fill_items(n) +
      ggplot2::labs(fill = "Item")
  }
  p <- p + if (nlevels(d$group) > 1) {
    list(
      ggplot2::geom_line(ggplot2::aes(linetype = .data[["group"]]),
                         linewidth = ggmirt_linewidth),
      ggplot2::labs(linetype = "Group")
    )
  } else {
    ggplot2::geom_line(linewidth = ggmirt_linewidth)
  }
  p <- p + scale_color_items(n) + ggplot2::labs(color = "Item")

  if (is.null(legend)) legend <- n <= length(ggmirt_categorical)
  if (isFALSE(legend)) {
    p <- p + ggplot2::guides(color = "none", fill = "none")
  }
  p
}
