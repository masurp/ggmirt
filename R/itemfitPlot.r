#' Plotting itemfit estimates
#'
#' Takes a fitted mirt model and plots item infit and outfit mean-square
#' statistics, computed with `mirt::itemfit()`. Items with values between 0.5
#' and 1.5 are considered productive for measurement (Linacre, 2002).
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param fit_stats fit statistic passed to `mirt::itemfit()`. Only `"infit"`
#'   is currently supported for plotting.
#' @param color color of the item points.
#' @param shape shape of the item points.
#' @param title title for the plot.
#' @param ... further arguments passed to `mirt::itemfit()`.
#'
#' @section How to read this plot:
#' Infit and outfit mean-squares compare the observed responses with those
#' expected under the model. A value of 1 means that they match. Values above
#' 1 indicate responses that are more erratic than expected (underfit), which
#' is the more serious problem, as it degrades the measurement. Values below 1
#' indicate responses that are more predictable than expected (overfit), which
#' makes an item somewhat redundant. Outfit is sensitive to unexpected
#' responses of persons far from the item's location, infit to those of
#' persons close to it.
#'
#' @return a ggplot object.
#'
#' @references \itemize{
#'  \item Linacre JM. (2002). What do Infit and Outfit, Mean-square and Standardized mean? Rasch Measurement Transactions, 16(2), p.878. https://www.rasch.org/rmt/rmt162f.htm
#' }
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' itemfitPlot(mod)
#'
itemfitPlot <- function(model,
                        fit_stats = "infit",
                        color = "#A3302F",
                        shape = 17,
                        title = "Item Infit and Outfit Statistics",
                        ...) {

  check_model(model, unidimensional = FALSE)
  if (!identical(fit_stats, "infit")) {
    stop(
      "Only `fit_stats = \"infit\"` is currently supported for plotting. ",
      "Use `mirt::itemfit()` directly for other fit statistics.",
      call. = FALSE
    )
  }

  fit <- mirt::itemfit(model, fit_stats = fit_stats, ...)
  d <- as.data.frame(fit)[, c("item", "infit", "outfit")] |>
    tidyr::pivot_longer(-"item", names_to = "key", values_to = "value")
  d$item <- factor(d$item, levels = rev(unique(fit$item)))

  ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]], y = .data[["item"]])) +
    ggplot2::geom_vline(xintercept = c(.5, 1.5), color = ggmirt_colors$reference,
                        linetype = "dashed", linewidth = .3) +
    ggplot2::geom_vline(xintercept = 1, color = ggmirt_colors$reference,
                        linewidth = .3) +
    ggplot2::geom_path(ggplot2::aes(group = 1), color = ggmirt_colors$neutral,
                       linewidth = .4) +
    ggplot2::geom_point(size = 2.5, color = color, shape = shape) +
    ggplot2::scale_x_continuous(breaks = c(.5, 1, 1.5), limits = c(0, 2)) +
    ggplot2::facet_grid(~key) +
    theme_ggmirt() +
    ggplot2::labs(
      x = "Mean-square", y = NULL, title = title,
      caption = paste("Note: Items with values within 0.5 and 1.5 are",
                      "considered to be productive for measurement.")
    )
}
