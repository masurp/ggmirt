#' Person parameter distribution
#'
#' Visualizes the distribution of estimated person ability (theta) parameters
#' from a fitted mirt model. Works with both unidimensional and multidimensional
#' models. Each dimension of a multidimensional model and each group of a
#' multiple-group model gets its own panel.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param theta_range numeric vector of length 2 specifying the x-axis range
#'   (default: `c(-4, 4)`).
#' @param density logical; if `TRUE`, a smoothed density curve is plotted
#'   instead of a histogram (default: `FALSE`).
#' @param bins integer; number of histogram bins (default: `35`). Ignored when
#'   `density = TRUE`.
#' @param title character string for the plot title.
#'
#' @section How to read this plot:
#' The plot shows how the estimated person parameters are distributed. Theta
#' is scaled like a z-score, so most people are expected between -3 and 3. A
#' distribution that piles up at one end indicates a floor or ceiling effect:
#' the test is too difficult or too easy to distinguish between these people.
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

  check_model(model, unidimensional = FALSE, groups = TRUE)
  theta_grid(theta_range)  # validates the range

  persons <- person_data(model)
  multidim <- ncol(persons$theta) > 1
  grouped <- is_multigroup(model)

  person_params <- as.data.frame(persons$theta) |>
    dplyr::mutate(group = persons$group) |>
    tidyr::pivot_longer(
      cols = !"group",
      names_to = "dimension",
      values_to = "value"
    )

  p <- ggplot2::ggplot(person_params, ggplot2::aes(x = .data[["value"]]))

  # Dimensions and groups are shown in separate panels rather than stacked, so
  # bar heights are not summed.
  if (multidim && grouped) {
    p <- p + ggplot2::facet_grid(group ~ dimension)
  } else if (grouped) {
    p <- p + ggplot2::facet_wrap(~group, ncol = 1)
  } else if (multidim) {
    p <- p + ggplot2::facet_wrap(~dimension, ncol = 1)
  }

  if (isTRUE(density)) {
    p <- p +
      ggplot2::geom_density(fill = ggmirt_colors$fill,
                            color = ggmirt_colors$accent, linewidth = .4) +
      ggplot2::labs(y = "Density")
  } else {
    p <- p +
      # Bins span exactly `theta_range`. With ggplot2's default bins, the two
      # outermost bars extend beyond the axis limits and are dropped (with a
      # warning), along with any persons in them.
      ggplot2::geom_histogram(
        breaks = seq(theta_range[1], theta_range[2], length.out = bins + 1),
        fill = ggmirt_colors$fill, color = "white", linewidth = .3
      ) +
      ggplot2::labs(y = "Persons")
  }

  p +
    ggplot2::scale_x_continuous(limits = theta_range) +
    theme_ggmirt() +
    ggplot2::labs(x = expression(theta), title = title)
}
