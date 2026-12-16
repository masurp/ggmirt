#' A quick summary of IRT analyses
#'
#' A wrapper around several functions in this package that summarizes the
#' most important aspects of a unidimensional IRT model in one figure: an
#' item-person map, the test information curve, the scale characteristic
#' curve, and the conditional reliability curve.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range of
#'   all panels. Widened automatically if any item location falls outside it
#'   (see [itemDist()]).
#' @param adj_factor deprecated and ignored, see [testInfoPlot()].
#' @param ci logical; if `TRUE`, show the uncertainty of the item locations and
#'   of all curves as confidence intervals. Needs a model fitted with
#'   `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' The left column is an item-person map: it shows whether the items are
#' located where the persons are (see [itempersonMap()]). The right column
#' shows, from top to bottom, where the test measures precisely
#' ([testInfoPlot()]), how theta translates into the expected sum score
#' ([scaleCharPlot()]) and how reliable the test is at each level of theta
#' ([conRelPlot()]). All panels
#' that have theta on the x-axis share the same range.
#'
#' @return a plot grid as returned by `ggpubr::ggarrange()`.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' # Simulate some data
#' data <- sim_irt(500, 10, seed = 123)
#'
#' # Run IRT model with mirt
#' mod <- mirt(data, 1, itemtype = "2PL", verbose = FALSE)
#'
#' summaryPlot(mod, theta_range = c(-4.5, 3.5))
#'
summaryPlot <- function(model,
                        theta_range = c(-4, 4),
                        adj_factor = NULL,
                        ci = FALSE,
                        ci_level = .95) {

  check_model(model)
  warn_adj_factor(adj_factor)
  theta_grid(theta_range)  # validates the range
  J <- mirt::extract.mirt(model, "nitems")

  # All panels share one theta axis, so widen it for the item locations here.
  locations <- location_extent(
    location_data(model, requested_level(ci, ci_level))
  )
  theta_range <- widen_theta_range(theta_range, locations)

  # Person parameter distribution
  p1 <- personDist(model, theta_range = theta_range) +
    ggplot2::labs(title = "Item Person Map")

  # Item difficulty distribution
  p2 <- itemDist(model, theta_range = theta_range, ci = ci,
                 ci_level = ci_level)

  # With many items, replace the axis labels by labels next to each item's
  # highest location, so they do not overlap.
  if (J > 10) {
    labels <- p2$data[order(p2$data$position, decreasing = TRUE), ]
    labels <- labels[!duplicated(labels$item), ]
    p2 <- p2 +
      ggplot2::geom_text(
        data = labels,
        ggplot2::aes(x = .data[[if (ci) "to" else "position"]],
                     y = .data[["item"]],
                     label = .data[["item"]]),
        nudge_x = .75, color = ggmirt_colors$ink2, size = 2,
        check_overlap = TRUE, inherit.aes = FALSE
      ) +
      ggplot2::theme(axis.text.y = ggplot2::element_blank(),
                     panel.grid.major.y = ggplot2::element_blank())
  }

  p3 <- scaleCharPlot(model, theta_range = theta_range, ci = ci,
                      ci_level = ci_level)
  p4 <- testInfoPlot(model, theta_range = theta_range, ci = ci,
                     ci_level = ci_level)
  p5 <- conRelPlot(model, theta_range = theta_range, ci = ci,
                   ci_level = ci_level)

  ggpubr::ggarrange(
    ggpubr::ggarrange(p1, p2, ncol = 1, align = "v", heights = c(1, 2)),
    ggpubr::ggarrange(p4, p3, p5, ncol = 1, align = "v",
                      heights = c(1.6, 1, 1)),
    ncol = 2
  )
}
