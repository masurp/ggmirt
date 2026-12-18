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
#' @param ridges logical; if `TRUE`, draw the curve of each item in a row of its
#'   own, together with the item's location and discrimination. See the section
#'   on ridges. Cannot be combined with `facet = TRUE` or `ci = TRUE`.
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
#' @section Ridges:
#' `ridges = TRUE` shows at a glance where and how well each item measures, also
#' for tests with many items. The height of the ridges is comparable across items.
#' Items are sorted by their (mean) location, the highest on top. Triangles mark the
#' difficulty or the thresholds, and the discrimination is printed on the right.
#' A nearly flat ridge belongs to an item that contributes hardly anything.
#'
#' Information does not depend on the direction of an item. Items with a negative
#' discrimination are therefore drawn in grey and their value in red: they usually
#' need to be reverse-coded, or their answer key is wrong.
#'
#' `theta_range` is widened up to -6 and 6 if a location lies outside, as in
#' [itemDist()]. Locations beyond that are drawn at the edge and labelled with
#' their value. Items without locations, such as nominal ones, are sorted by the
#' peak of their curve instead and have no triangles. Groups of a multiple-group
#' model are shown in separate panels.
#'
#' @return a ggplot object.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#'
#' @seealso [itemInfoData()] for the plotted values as a data frame.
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
#' itemInfoPlot(mod, ridges = TRUE)
#'
#' mod_grm <- mirt(Science, 1, itemtype = "graded", verbose = FALSE)
#' itemInfoPlot(mod_grm, facet = TRUE)
#' itemInfoPlot(mod_grm, ridges = TRUE)
#'
itemInfoPlot <- function(model,
                         items = NULL,
                         facet = FALSE,
                         title = "Item Information Curves",
                         theta_range = c(-4, 4),
                         legend = NULL,
                         ci = FALSE,
                         ci_level = .95,
                         ridges = FALSE) {

  check_model(model, groups = TRUE)
  if (!is.logical(ridges) || length(ridges) != 1 || is.na(ridges)) {
    stop("`ridges` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  if (ridges) {
    if (isTRUE(facet) || !is.null(requested_level(ci, ci_level))) {
      stop("`ridges = TRUE` cannot be combined with `facet = TRUE` or ",
           "`ci = TRUE`.", call. = FALSE)
    }
    return(ridge_plot(model, items, theta_range, title))
  }
  d <- info_data(model, theta_grid(theta_range), items,
                 requested_level(ci, ci_level))

  item_curve_plot(d, "info", facet, legend) +
    ggplot2::labs(x = expression(theta), y = expression(I(theta)),
                  title = title) +
    theme_ggmirt()
}

# One row per item: its information curve, standing on a baseline, with the item
# locations as triangles and the discrimination as text.
ridge_plot <- function(model, items, theta_range, title) {
  theta_grid(theta_range)  # validates the range
  idx <- unique(resolve_items(model, items))
  names <- item_meta(model)$item[idx]

  # Models without locations (e.g. nominal ones) are drawn without them.
  pars <- tryCatch(parameter_data(model), error = function(e) NULL)
  if (is.null(pars)) {
    pars <- data.frame(item = character(), parameter = character(),
                       value = numeric(), group = character())
  }
  pars <- pars[pars$item %in% names, , drop = FALSE]
  locations <- pars[startsWith(pars$parameter, "b"), , drop = FALSE]
  slopes <- pars[pars$parameter == "a", , drop = FALSE]

  theta_range <- widen_theta_range(theta_range, locations$value)
  d <- info_data(model, theta_grid(theta_range), idx)

  # Rows from the lowest to the highest location, or peak of the curve.
  center <- vapply(names, function(item) {
    b <- locations$value[locations$item == item]
    curve <- d[d$item == item, ]
    if (length(b) > 0) mean(b) else curve$theta[which.max(curve$info)]
  }, numeric(1))
  rows <- names[order(center)]
  d$row <- match(d$item, rows)
  # One scale for all items. The highest ridge just fits between two rows.
  d$height <- .9 * d$info / max(d$info)

  negative <- match_rows(d, slopes[slopes$value < 0, ])
  d$fill <- ifelse(is.na(negative), ggmirt_colors$fill, ggmirt_colors$neutral)
  d$line <- ifelse(is.na(negative), ggmirt_colors$accent, ggmirt_colors$reference)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data[["theta"]],
                                       group = .data[["item"]])) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data[["row"]],
                   ymax = .data[["row"]] + .data[["height"]],
                   fill = .data[["fill"]]),
      color = NA, alpha = .8
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data[["row"]] + .data[["height"]],
                   color = .data[["line"]]),
      linewidth = .5
    )

  if (nrow(locations) > 0) {
    locations$row <- match(locations$item, rows)
    locations$position <- pmin(pmax(locations$value, theta_range[1]),
                               theta_range[2])
    p <- p + ggplot2::geom_point(
      data = locations,
      ggplot2::aes(x = .data[["position"]], y = .data[["row"]]),
      inherit.aes = FALSE, shape = 17, size = 2.2, color = ordinal_colors(3)[3]
    )
    outside <- outside_labels(locations, theta_range)
    if (!is.null(outside)) {
      outside$row <- match(outside$item, rows)
      p <- p + ggplot2::geom_text(
        data = outside,
        ggplot2::aes(x = .data[["position"]], y = .data[["row"]] + .2,
                     label = .data[["label"]], hjust = .data[["hjust"]]),
        inherit.aes = FALSE, size = 3, color = ggmirt_colors$ink2
      )
    }
  }
  if (nrow(slopes) > 0) {
    slopes$row <- match(slopes$item, rows)
    slopes$label <- paste("a =", format_number(slopes$value, 2))
    slopes$color <- ifelse(slopes$value < 0, ggmirt_colors$critical,
                           ggmirt_colors$ink2)
    p <- p + ggplot2::geom_text(
      data = slopes,
      ggplot2::aes(y = .data[["row"]] + .15, label = .data[["label"]],
                   color = .data[["color"]]),
      x = theta_range[2] + .02 * diff(theta_range),
      inherit.aes = FALSE, hjust = 0, size = 3
    )
  }
  if (nlevels(d$group) > 1) p <- p + ggplot2::facet_wrap(~group)

  # The discriminations are written into the margin, right of each panel.
  margin <- if (nrow(slopes) > 0) 52 else 6
  p +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_color_identity() +
    ggplot2::scale_y_continuous(breaks = seq_along(rows), labels = rows,
                                expand = ggplot2::expansion(add = c(.2, .1))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(0)) +
    ggplot2::coord_cartesian(xlim = theta_range, clip = "off") +
    theme_ggmirt() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(6, margin, 6, 6),
      panel.spacing.x = ggplot2::unit(margin, "pt")
    ) +
    ggplot2::labs(x = expression(theta), y = NULL, title = title)
}
