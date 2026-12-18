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
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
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
#'   have distinct colors. The legend of the groups in a multiple-group model
#'   is always shown.
#' @param ci logical; if `TRUE`, draw pointwise confidence bands that show how
#'   uncertain the curves are, given the standard errors of the item
#'   parameters (delta method). Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#' @param empirical logical; if `TRUE`, add the observed response proportions,
#'   so that they can be compared with the curves, with confidence intervals
#'   at `ci_level`. As theta is not observed, every person counts toward each
#'   point with the posterior density of their theta at that point (Stone,
#'   2000). The points cover the latent mean plus/minus two standard deviations.
#' @param points number of points per curve for `empirical = TRUE`.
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
#' With `empirical = TRUE`, the points lie on the curves, apart from sampling
#' error, if the model is correct. Points that depart from a curve
#' systematically, e.g. because they rise less steeply or level off above zero,
#' show where and how the item misfits. Where a person is located on theta is
#' itself inferred with the model, which pulls the points toward the curves. The
#' shorter the test, the stronger this effect: with only a handful of items,
#' points close to the curves are no proof of a good fit. Neighboring points are
#' based on largely the same persons and are therefore not independent. See
#' [itemfitPlot()] for fit statistics.
#'
#' For multiple-group models, items whose curves differ between the groups show
#' differential item functioning. Groups are distinguished by color if all items
#' are dichotomous and have their own panel, and by line type otherwise.
#'
#' @return a ggplot object.
#'
#' @references Stone CA. (2000). Monte Carlo based null distribution for an
#'   alternative goodness-of-fit test statistic in IRT models. Journal of
#'   Educational Measurement, 37(1), 58-75.
#'
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/checking-models.html}{Checking a model} for a
#'   worked example of all checks.
#'
#' @seealso [traceData()] for the plotted values as a data frame, and [traceCompare()] to
#'   compare the curves of several models.
#'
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
#' # Observed proportions and confidence bands
#' mod_se <- mirt(data, 1, SE = TRUE, verbose = FALSE)
#' tracePlot(mod_se, empirical = TRUE)
#' tracePlot(mod_se, ci = TRUE)
#'
#' # Multiple groups
#' group <- rep(c("A", "B"), length.out = nrow(data))
#' mod_mg <- multipleGroup(data, 1, group = group, verbose = FALSE)
#' tracePlot(mod_mg)
#'
tracePlot <- function(model,
                      items = NULL,
                      theta_range = c(-4, 4),
                      title = "Item Characteristic Curves",
                      n.answers = NULL,
                      facet = TRUE,
                      legend = NULL,
                      ci = FALSE,
                      ci_level = .95,
                      empirical = FALSE,
                      points = 10) {

  check_model(model, groups = TRUE)
  if (!is.null(n.answers)) {
    warning(
      "`n.answers` is deprecated and ignored; the number of response ",
      "categories is taken from the model.",
      call. = FALSE
    )
  }

  d <- trace_data(model, theta_grid(theta_range), items,
                  requested_level(ci, ci_level))
  observed <- if (isTRUE(empirical)) {
    e <- empirical_data(model, items, points, ci_level)
    e[e$theta >= theta_range[1] & e$theta <= theta_range[2], , drop = FALSE]
  }
  all_dichotomous <- all(d$dichotomous)

  if (all_dichotomous) {
    # Probability of the higher (correct) response only.
    d <- d[d$top, , drop = FALSE]
    observed <- observed[observed$top, , drop = FALSE]
  }

  # What color stands for: response categories, items or groups. If it does not
  # stand for the groups of a multiple-group model, line type and shape do.
  grouped <- nlevels(d$group) > 1
  facet <- isTRUE(facet)
  color_by <- if (!facet) {
    "item"
  } else if (!all_dichotomous) {
    "category"
  } else if (grouped) {
    "group"
  }
  by_linetype <- grouped && !identical(color_by, "group")

  mapping <- ggplot2::aes(.data[["theta"]], .data[["prob"]])
  if (!is.null(color_by)) {
    mapping <- utils::modifyList(mapping, ggplot2::aes(color = .data[[!!color_by]]))
  }
  if (!facet || grouped) {
    mapping <- utils::modifyList(mapping, ggplot2::aes(
      group = interaction(.data[["item"]], .data[["category"]], .data[["group"]])
    ))
  }
  p <- ggplot2::ggplot(d, mapping)

  if (isTRUE(ci)) {
    p <- p + if (is.null(color_by)) {
      band_layer(fill = ggmirt_colors$accent)
    } else {
      band_layer(ggplot2::aes(fill = .data[[!!color_by]]))
    }
  }

  line <- list(linewidth = ggmirt_linewidth)
  if (by_linetype) {
    line$mapping <- ggplot2::aes(linetype = .data[["group"]])
  }
  if (is.null(color_by)) line$color <- ggmirt_colors$accent
  p <- p + do.call(ggplot2::geom_line, line)

  if (!is.null(observed)) {
    p <- p + empirical_layers(observed, by_shape = by_linetype,
                              colored = !is.null(color_by))
  }

  if (!is.null(color_by)) {
    n <- nlevels(d[[color_by]])
    label <- c(category = "Response", item = "Item", group = "Group")[[color_by]]
    ordered <- color_by == "category"
    p <- p + (if (ordered) scale_color_ordinal(n) else scale_color_items(n)) +
      ggplot2::labs(color = label)
    if (isTRUE(ci)) {
      p <- p + (if (ordered) scale_fill_ordinal(n) else scale_fill_items(n)) +
        ggplot2::labs(fill = label)
    }
  }
  if (by_linetype) p <- p + ggplot2::labs(linetype = "Group")
  if (by_linetype && !is.null(observed)) p <- p + ggplot2::labs(shape = "Group")
  if (facet) p <- p + ggplot2::facet_wrap(~item)

  if (is.null(legend)) {
    legend <- !is.null(color_by) &&
      (color_by != "item" || nlevels(d$item) <= length(ggmirt_categorical))
  }
  if (isFALSE(legend) && !identical(color_by, "group")) {
    p <- p + ggplot2::guides(color = "none", fill = "none")
  }

  p +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = c(0, .5, 1)) +
    ggplot2::labs(
      x = expression(theta), y = expression(P(theta)), title = title,
      caption = if (!is.null(observed)) paste0(
        "Points: observed proportions (weighted by the posterior of theta) with ",
        format(100 * ci_level), "% confidence intervals."
      )
    ) +
    theme_ggmirt()
}

# Observed proportions with their intervals, drawn on top of the curves.
empirical_layers <- function(observed, by_shape, colored) {
  limits <- ggplot2::aes(ymin = .data[["lower"]], ymax = .data[["upper"]])
  bars <- list(data = observed, mapping = limits, linewidth = .4, alpha = .6)
  points <- list(data = observed, size = 1.6)
  if (by_shape) points$mapping <- ggplot2::aes(shape = .data[["group"]])
  if (!colored) {
    # Darker than the curve, so that points on the line remain visible.
    bars$color <- points$color <- ggmirt_colors$ink
  }
  list(do.call(ggplot2::geom_linerange, bars),
       do.call(ggplot2::geom_point, points))
}
