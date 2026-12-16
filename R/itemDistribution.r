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
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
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
#' @param ci logical; if `TRUE`, draw a confidence interval around each
#'   location. Intervals that extend beyond the axis are cut off at its edge.
#'   The thresholds of an item are then drawn slightly below each other, so
#'   that their intervals do not overlap. Needs a model fitted with
#'   `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' Each point is the location of an item (or of one of its thresholds) on the
#' theta scale. Points further to the right belong to items that are more
#' difficult, or to categories that require more of the trait. A good test has
#' locations that are spread over the range in which it is supposed to
#' measure. Gaps indicate regions without informative items, and several items
#' at the same location are partly redundant. Wide confidence intervals
#' (`ci = TRUE`) are typical of items that discriminate poorly or that are much
#' too easy or too difficult for the sample.
#'
#' For multiple-group models, the locations in each group are shown in
#' different colors if all items are dichotomous, and in separate panels
#' otherwise.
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
#' # Confidence intervals (need standard errors)
#' mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' itemDist(mod_se, ci = TRUE)
#'
itemDist <- function(model,
                     theta_range = c(-4, 4),
                     title = "Item Difficulty Distribution",
                     ...,
                     colors = NULL,
                     ci = FALSE,
                     ci_level = .95) {

  check_model(model, groups = TRUE)
  theta_grid(theta_range)  # validates the range
  d <- location_data(model, requested_level(ci, ci_level))
  theta_range <- widen_theta_range(theta_range, location_extent(d))
  grouped <- nlevels(d$group) > 1

  # Sort items by their mean location.
  d$item <- stats::reorder(factor(d$item), d$value, FUN = mean)

  # Locations beyond the axis (only possible past the +/-6 cap of the
  # automatic widening) are drawn at its edge and labelled with their value.
  d$position <- pmin(pmax(d$value, theta_range[1]), theta_range[2])

  if (isTRUE(ci)) {
    d$from <- pmin(pmax(d$lower, theta_range[1]), theta_range[2])
    d$to <- pmin(pmax(d$upper, theta_range[1]), theta_range[2])
  }

  # Point defaults: triangles in the accent color, as in the package logo.
  dots <- utils::modifyList(list(shape = 17, size = 2.5), list(...))
  if (!is.null(dots[["colour"]])) {
    dots[["color"]] <- dots[["colour"]]
    dots[["colour"]] <- NULL
  }

  if (all(d$parameter == "b")) {
    # Dichotomous items: one location per item.
    mapping <- ggplot2::aes(y = .data[["item"]], x = .data[["position"]])
    if (grouped) {
      dots[["color"]] <- NULL
      mapping <- utils::modifyList(
        mapping, ggplot2::aes(color = .data[["group"]])
      )
      d$offset <- row_offsets(d$group)
    } else {
      if (is.null(dots[["color"]])) dots[["color"]] <- ggmirt_colors$accent
      d$offset <- 0
    }
    p <- ggplot2::ggplot(d, mapping) +
      location_layers(d, dots, ci)
    if (grouped) {
      p <- p + scale_color_items(nlevels(d$group)) + ggplot2::labs(color = "Group")
    }
  } else {
    # Polytomous (or mixed) items: one point per threshold, colored from light
    # (lowest) to dark (highest). `color` is dropped so it does not override
    # the threshold colors.
    dots[["color"]] <- NULL
    d$parameter <- factor(
      d$parameter,
      levels = unique(d$parameter[order(nchar(d$parameter), d$parameter)])
    )

    d$offset <- if (isTRUE(ci)) row_offsets(d$parameter) else 0

    p <- ggplot2::ggplot(d, ggplot2::aes(
      y = .data[["item"]], x = .data[["position"]], color = .data[["parameter"]]
    )) +
      location_layers(d, dots, ci) +
      ggplot2::labs(color = "Threshold")

    p <- p + if (!is.null(colors)) {
      ggplot2::scale_color_manual(values = colors)
    } else {
      scale_color_ordinal(nlevels(d$parameter))
    }
    if (grouped) p <- p + ggplot2::facet_wrap(~group)
  }

  outside <- outside_labels(d, theta_range)
  if (!is.null(outside)) {
    p <- p + ggplot2::geom_text(
      data = outside,
      ggplot2::aes(x = .data[["position"]], y = .data[["item"]],
                   label = .data[["label"]], hjust = .data[["hjust"]]),
      inherit.aes = FALSE, color = ggmirt_colors$ink2, size = 3,
      position = ggplot2::position_nudge(y = outside$offset)
    )
  }

  p +
    ggplot2::scale_x_continuous(limits = theta_range) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), y = NULL, title = title)
}

# All values the theta axis should cover: the locations and, if available, the
# ends of their confidence intervals.
location_extent <- function(d) c(d$value, d$lower, d$upper)

# Vertical offsets that separate points of the same item: the levels of `f` are
# spread evenly over part of the row, the first level on top.
row_offsets <- function(f) {
  n <- nlevels(f)
  if (n < 2) return(rep(0, length(f)))
  seq(.24, -.24, length.out = n)[as.integer(f)]
}

# Points at the item locations, on top of their intervals if `ci`.
location_layers <- function(d, dots, ci) {
  position <- if (all(d$offset == 0)) {
    ggplot2::position_identity()
  } else {
    ggplot2::position_nudge(y = d$offset)
  }
  points <- do.call(ggplot2::geom_point, c(dots, list(position = position)))
  if (!isTRUE(ci)) {
    return(points)
  }
  bars <- list(
    mapping = ggplot2::aes(xmin = .data[["from"]], xmax = .data[["to"]]),
    linewidth = .5, na.rm = TRUE, orientation = "y", position = position
  )
  if (!is.null(dots[["color"]])) bars$color <- dots[["color"]]
  list(do.call(ggplot2::geom_linerange, bars), points)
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
  # Dichotomous items of several groups share a panel but have their own offset,
  # as do the thresholds with intervals.
  if (is.null(out$group)) out$group <- factor("all")
  if (is.null(out$offset)) out$offset <- 0
  groups <- split(out, list(out$item, out$side, out$group, out$offset), drop = TRUE)
  labels <- lapply(groups, function(g) {
    values <- paste(sprintf("%.1f", sort(g$value)), collapse = ", ")
    right <- g$side[1] == "right"
    data.frame(
      item = g$item[1],
      position = g$position[1] + if (right) -offset else offset,
      label = if (right) paste(values, ">") else paste("<", values),
      hjust = if (right) 1 else 0,
      group = g$group[1],
      offset = g$offset[1],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, labels)
}
