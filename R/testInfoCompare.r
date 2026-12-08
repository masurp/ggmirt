#' Comparing test information curves of parallel tests
#'
#' Takes two fitted mirt models and draws their test information curves on
#' top of each other. This can be helpful for finding parallel tests.
#'
#' @param model1 an object of class `SingleGroupClass` returned by `mirt()`.
#' @param model2 an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 giving the x-axis range.
#' @param title title for the plot.
#' @param subtitle subtitle for the plot.
#' @param labels character vector of length 2 naming the two models in the
#'   legend. Defaults to the expressions passed as `model1` and `model2`.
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
                            labels = NULL) {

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

  ggplot2::ggplot(d) +
    ggplot2::geom_line(ggplot2::aes(
      x = .data[["Theta"]], y = .data[["value"]], color = .data[["model"]]
    ), linewidth = ggmirt_linewidth) +
    scale_color_items(2) +
    ggplot2::labs(x = expression(theta), y = expression(I(theta)),
                  title = title, subtitle = subtitle) +
    theme_ggmirt() +
    ggplot2::theme(legend.title = ggplot2::element_blank())
}
