#' Plotting expected item scores
#'
#' Takes a fitted mirt model and plots the expected score on each item as a
#' function of theta. This summarizes each item in a single curve, also if it
#' has many response categories, and is the most direct way to compare items
#' between the groups of a multiple-group model.
#'
#' The expected score is the sum of the categories, scored as in the data (e.g.
#' 1 to 4), weighted by their probabilities. For dichotomous items scored 0 and
#' 1, it equals the probability of a correct response (see [tracePlot()]). For
#' nominal items, it is only meaningful if the categories happen to be ordered.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param items items to plot, as indices or names. Defaults to all items.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param facet logical; if `TRUE` (default) each item gets its own panel. If
#'   `FALSE`, all items are drawn in one panel, colored by item. With more
#'   than eight items, colors can no longer be told apart and all lines are
#'   drawn in grey.
#' @param title title for the plot.
#' @param legend logical; whether to show the item legend when
#'   `facet = FALSE`. Defaults to showing it for up to eight items. The legend
#'   of the groups in a multiple-group model is always shown.
#' @param ci logical; if `TRUE`, draw pointwise confidence bands that show how
#'   uncertain the curves are, given the standard errors of the item
#'   parameters (delta method). Needs a model fitted with `SE = TRUE`.
#' @param ci_level confidence level, `.95` by default.
#'
#' @section How to read this plot:
#' Each curve shows which response is expected on average at each level of
#' theta. Steep curves belong to items that discriminate well; the further to
#' the right a curve rises, the more difficult the item.
#'
#' For a multiple-group model, the curves of an item should coincide if it works
#' the same way in all groups. A constant gap means that the item is easier for
#' one group at the same level of theta (uniform differential item functioning,
#' DIF). Curves that cross mean that it discriminates differently (non-uniform
#' DIF). [difPlot()] summarizes these differences in one number per item.
#'
#' @return a ggplot object.
#' @seealso \href{https://masurp.github.io/ggmirt/articles/uncertainty.html}{Understanding the uncertainty}
#'   explains what the confidence intervals include and what they leave out.
#'
#' @seealso [itemScoreData()] for the plotted values as a data frame.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' mod <- mirt(Science, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
#' itemScorePlot(mod)
#' itemScorePlot(mod, facet = FALSE)
#' itemScorePlot(mod, ci = TRUE)
#'
#' # Multiple groups
#' group <- rep(c("A", "B"), length.out = nrow(Science))
#' mod_mg <- multipleGroup(Science, 1, group = group, verbose = FALSE)
#' itemScorePlot(mod_mg)
#'
itemScorePlot <- function(model,
                          items = NULL,
                          theta_range = c(-4, 4),
                          facet = TRUE,
                          title = "Expected Item Scores",
                          legend = NULL,
                          ci = FALSE,
                          ci_level = .95) {

  check_model(model, groups = TRUE)
  d <- score_data(model, theta_grid(theta_range), items,
                  requested_level(ci, ci_level))

  item_curve_plot(d, "score", facet, legend) +
    ggplot2::labs(x = expression(theta), y = "Expected score", title = title) +
    theme_ggmirt()
}
