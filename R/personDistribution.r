#' Person parameter distribution
#'
#' Visualizes the distribution of estimated person ability (theta) parameters
#' from a fitted mirt model. Works with both unidimensional and multidimensional
#' models. For multidimensional models, each dimension gets its own panel.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`.
#' @param theta_range numeric vector of length 2 specifying the x-axis range
#'   (default: `c(-4, 4)`).
#' @param density logical; if `TRUE`, a smoothed density curve is plotted
#'   instead of a histogram (default: `FALSE`).
#' @param bins integer; number of histogram bins (default: `35`). Ignored when
#'   `density = TRUE`.
#' @param title character string for the plot title.
#'
#' @return a ggplot object.
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1)
#'
#' personDist(mod)
#' personDist(mod, density = TRUE)
#' personDist(mod, theta_range = c(-3, 3), bins = 10) +
#'   ggplot2::theme_classic()
#'
personDist <- function(model,
                       theta_range = c(-4, 4),
                       density = FALSE,
                       bins = 35,
                       title = "Person Parameter Distribution") {

  check_model(model, unidimensional = FALSE)
  theta_grid(theta_range)  # validates the range

  person_params_raw <- mirt::fscores(model, QMC = TRUE)
  multidim <- ncol(person_params_raw) > 1

  person_params <- as.data.frame(person_params_raw) |>
    tidyr::pivot_longer(
      cols = dplyr::everything(),
      names_to = "dimension",
      values_to = "value"
    )

  p <- ggplot2::ggplot(person_params, ggplot2::aes(x = .data[["value"]]))

  # Dimensions of multidimensional models are shown in separate panels rather
  # than stacked, so bar heights are not summed.
  if (multidim) {
    p <- p + ggplot2::facet_wrap(~dimension, ncol = 1)
  }

  if (isTRUE(density)) {
    p <- p +
      ggplot2::geom_density(fill = ggmirt_colors$fill,
                            color = ggmirt_colors$accent, linewidth = .4) +
      ggplot2::labs(y = "Density")
  } else {
    p <- p +
      ggplot2::geom_histogram(bins = bins, fill = ggmirt_colors$fill,
                              color = "white", linewidth = .3) +
      ggplot2::labs(y = "Persons")
  }

  p +
    ggplot2::scale_x_continuous(limits = theta_range) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), title = title)
}
