#' Plotting personfit estimates
#'
#' Takes a fitted mirt model and plots the distribution of person infit and
#' outfit statistics, computed with `mirt::personfit()`. The idea is to show
#' how many individuals have a response pattern that does not align with the
#' model. Ideally the share of misfitting response patterns is low (e.g.
#' < 5%). Misfitting persons are highlighted in red.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param std logical; if `TRUE` (default), standardized (z) infit and outfit
#'   statistics are shown with cut-offs at +/-1.96. If `FALSE`, mean-square
#'   statistics are shown with cut-offs at 0.5 and 1.5.
#' @param title title for the plot.
#'
#' @section How to read this plot:
#' The histograms show the distribution of infit and outfit across persons.
#' Persons outside the cut-offs (dashed lines) have response patterns that the
#' model does not describe well, for example because they guessed, responded
#' carelessly, or understood the items differently. A small share of such
#' persons (around 5% with the standardized statistics) is to be expected by
#' chance. A considerably larger share suggests that the model does not hold
#' for a part of the sample.
#'
#' @return a ggplot object.
#'
#' @references \itemize{
#'  \item Linacre JM. (2002). What do Infit and Outfit, Mean-square and Standardized mean? Rasch Measurement Transactions, 16(2), p.878. https://www.rasch.org/rmt/rmt162f.htm
#' }
#'
#' @seealso \href{https://masurp.github.io/ggmirt/articles/checking-models.html}{Checking a model} for a
#'   worked example of all checks.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' data <- expand.table(LSAT7)
#' mod <- mirt(data, 1, verbose = FALSE)
#' personfitPlot(mod, std = FALSE)
#'
personfitPlot <- function(model,
                          std = TRUE,
                          title = "Person Infit and Outfit Statistics") {

  check_model(model, unidimensional = FALSE, groups = TRUE)
  check_extracted_group(model)
  fit <- mirt::personfit(model)

  if (isTRUE(std)) {
    cols <- c("z.infit", "z.outfit")
    limits <- c(-1.96, 0, 1.96)
    x_label <- "Standardized fit (z)"
    fit_label <- "Within -1.96 to 1.96"
  } else {
    cols <- c("infit", "outfit")
    limits <- c(.5, 1, 1.5)
    x_label <- "Mean-square"
    fit_label <- "Within 0.5 to 1.5"
  }

  d <- fit[, cols]
  d$group <- if (is_multigroup(model)) {
    group <- as.character(mirt::extract.mirt(model, "group"))
    if (nrow(d) > length(group)) {
      # Respondents without any response are in `fit`, but not in `group`.
      d <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]
    }
    factor(group, levels = group_names(model))
  } else {
    "all"
  }
  d <- d |>
    tidyr::pivot_longer(!"group",
                        names_to = "key", values_to = "value")
  d$misfit <- d$value < limits[1] | d$value > limits[3]

  # Align the bins with the cut-offs, so no bar straddles one and is split
  # into a red and a grey part. Aim for about 30 bins across the data.
  n_inside <- max(1, round(30 * diff(limits[c(1, 3)]) / diff(range(d$value))))
  binwidth <- diff(limits[c(1, 3)]) / n_inside

  ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]],
                                  fill = .data[["misfit"]])) +
    ggplot2::geom_histogram(color = "white", linewidth = .3,
                            binwidth = binwidth, boundary = limits[1]) +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = ggmirt_colors$neutral, `TRUE` = ggmirt_colors$critical),
      labels = c(`FALSE` = fit_label, `TRUE` = "Misfit"),
      name = NULL
    ) +
    ggplot2::geom_vline(xintercept = limits[c(1, 3)],
                        color = ggmirt_colors$reference,
                        linetype = "dashed", linewidth = .3) +
    ggplot2::geom_vline(xintercept = limits[2], color = ggmirt_colors$reference,
                        linewidth = .3) +
    (if (is_multigroup(model)) {
      ggplot2::facet_grid(group ~ key, scales = "free_y")
    } else {
      ggplot2::facet_wrap(~key)
    }) +
    theme_ggmirt() +
    ggplot2::labs(x = x_label, y = "Persons", title = title)
}
