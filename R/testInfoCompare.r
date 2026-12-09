#' Comparing test information curves of parallel tests
#'
#' Takes two fitted mirt models and draws their test information curves on
#' top of each other, each with a transparent fill. This can be helpful for
#' finding parallel tests.
#'
#' @param model1 an object of class `SingleGroupClass` returned by `mirt()`.
#' @param model2 an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param title title for the plot.
#' @param subtitle subtitle for the plot.
#' @param labels character vector of length 2 naming the two models in the
#'   legend. Defaults to the expressions passed as `model1` and `model2`.
#' @param fill logical; if `TRUE` (default), the area under each curve is
#'   filled with a transparent version of the line color, so that the region
#'   in which the two tests differ stands out. If `FALSE`, only the lines are
#'   drawn.
#'
#' @section How to read this plot:
#' Two tests can be regarded as parallel if their information curves
#' coincide: they then measure with the same precision at every level of
#' theta. Where the fills overlap completely, the tests are equally precise.
#' A region in which only one color is visible shows where that test measures
#' more precisely than the other. A curve that is shifted sideways indicates
#' a test that is easier or more difficult, a curve that is higher overall a
#' test that is more precise (e.g. because it has more items).
#'
#' @return a ggplot object.
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod1 <- mirt(data, 1, verbose = FALSE)
#' mod2 <- mirt(data[, 1:4], 1, verbose = FALSE)
#' testInfoCompare(mod1, mod2)
#' testInfoCompare(mod1, mod2, labels = c("All items", "Items 1-4"))
#'
testInfoCompare <- function(model1, model2,
                            theta_range = c(-4, 4),
                            title = "Parallel Tests",
                            subtitle = "Test Information Curves",
                            labels = NULL,
                            fill = TRUE) {

  if (is.null(labels)) {
    labels <- c(deparse1(substitute(model1)), deparse1(substitute(model2)))
  }
  if (length(labels) != 2) {
    stop("`labels` must have length 2.", call. = FALSE)
  }
  if (labels[1] == labels[2]) {
    labels <- paste(labels, 1:2)
  }

  check_model(model1)
  check_model(model2)
  theta <- theta_grid(theta_range)

  d <- data.frame(
    Theta = rep(theta, 2),
    model = factor(rep(labels, each = length(theta)), levels = labels),
    value = c(mirt::testinfo(model1, matrix(theta)),
              mirt::testinfo(model2, matrix(theta)))
  )

  p <- ggplot2::ggplot(d, ggplot2::aes(
    x = .data[["Theta"]], y = .data[["value"]], color = .data[["model"]]
  ))

  if (isTRUE(fill)) {
    p <- p +
      ggplot2::geom_area(ggplot2::aes(fill = .data[["model"]]),
                         position = "identity", alpha = .15, color = NA) +
      ggplot2::scale_fill_manual(values = ggmirt_categorical[1:2])
  }

  p +
    ggplot2::geom_line(linewidth = ggmirt_linewidth) +
    scale_color_items(2) +
    ggplot2::labs(x = expression(theta), y = expression(I(theta)),
                  title = title, subtitle = subtitle) +
    theme_ggmirt() +
    ggplot2::theme(legend.title = ggplot2::element_blank())
}
