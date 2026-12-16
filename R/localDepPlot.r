#' Plotting local dependence between items
#'
#' Takes a fitted mirt model and draws a heatmap of the residual associations
#' between all pairs of items, that is, of what the items still have in common
#' once the latent trait is accounted for. IRT models assume that there is no
#' such association (local independence).
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`. May have
#'   several latent dimensions.
#' @param type the residual statistic, computed with `mirt::residuals()`:
#'   `"Q3"` (default), the correlation between the residuals of two items (Yen,
#'   1984), or `"LD"`, the signed, standardized (Cramer's V) version of the
#'   chi-square statistic by Chen and Thissen (1997).
#' @param threshold item pairs that deviate by more than this from the value
#'   expected under local independence are outlined. `.2` by default.
#' @param labels logical; whether to print the values in the cells. Defaults to
#'   doing so for up to 12 items.
#' @param title title for the plot.
#'
#' @section How to read this plot:
#' Each cell is a pair of items. Red cells mark pairs that are more strongly
#' related than the model implies, blue cells pairs that are less strongly
#' related. Outlined cells exceed the threshold. Typical reasons for a red cell
#' are items with nearly the same wording, items that refer to the same text or
#' picture, or a second latent trait. Such pairs make the test look more precise
#' than it is. Consider dropping one of the items, combining them, or fitting a
#' model with an additional dimension.
#'
#' Strongly negative values deserve a look as well. In models that estimate
#' discriminations (e.g. 2PL, graded), two items that are nearly duplicates can
#' take over the latent trait: both get extremely high discriminations, and
#' their residual correlation turns *negative* (or disappears, for LD). Check
#' the discriminations with `coef()`, or look at the residuals of a Rasch model.
#'
#' Q3 values are slightly negative even if the items are locally independent,
#' by about -1 / (number of items - 1). They are therefore judged relative to
#' their mean (Christensen et al., 2017), which is given in the caption and is
#' the neutral color of the scale. LD values are judged relative to 0. The
#' threshold of .2 is a rule of thumb: suitable values depend on the sample
#' size, the number of items and the response categories. With very few items, Q3
#' is hard to interpret.
#'
#' For multiple-group models, each group has its own panel.
#'
#' @return a ggplot object.
#'
#' @references \itemize{
#'  \item Chen WH, Thissen D. (1997). Local dependence indexes for item pairs using item response theory. Journal of Educational and Behavioral Statistics, 22(3), 265-289.
#'  \item Christensen KB, Makransky G, Horton M. (2017). Critical values for Yen's Q3: Identification of local dependence in the Rasch model using residual correlations. Applied Psychological Measurement, 41(3), 178-194.
#'  \item Yen WM. (1984). Effects of local item dependence on the fit and equating performance of the three-parameter logistic model. Applied Psychological Measurement, 8(2), 125-145.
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
#' data <- sim_irt(500, 8, seed = 123)
#' # Add an item that mostly repeats the answers to the first one
#' data$V9 <- ifelse(seq_len(500) %% 4 == 0, data$V2, data$V1)
#'
#' mod <- mirt(data, 1, itemtype = "Rasch", verbose = FALSE)
#' localDepPlot(mod)
#' localDepPlot(mod, type = "LD")
#'
localDepPlot <- function(model,
                         type = "Q3",
                         threshold = .2,
                         labels = NULL,
                         title = "Local Dependence") {

  check_model(model, unidimensional = FALSE, groups = TRUE)
  if (length(type) != 1 || !type %in% c("Q3", "LD")) {
    stop("`type` must be \"Q3\" or \"LD\".", call. = FALSE)
  }
  if (type == "LD") check_extracted_group(model, "quadrature")
  if (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold) ||
      threshold <= 0) {
    stop("`threshold` must be a positive number.", call. = FALSE)
  }

  d <- residual_data(model, type)
  # Expected value under local independence, per group.
  d$center <- if (type == "Q3") stats::ave(d$value, d$group) else 0
  d$deviation <- d$value - d$center
  d$flagged <- abs(d$deviation) > threshold
  centers <- unique(d[, c("group", "center")])

  items <- mirt::extract.mirt(model, "itemnames")
  if (is.null(labels)) labels <- length(items) <= 12
  # Full color at 1.5 times the threshold or more, so that negligible values
  # stay pale.
  limit <- max(1.5 * threshold, abs(d$deviation))

  # Label the threshold in the legend, unless it is so close to 0 that the
  # labels would overlap.
  tick <- if (threshold >= limit / 4) threshold else floor(limit * 10) / 10

  p <- ggplot2::ggplot(d, ggplot2::aes(
    x = .data[["item1"]], y = .data[["item2"]]
  )) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data[["deviation"]]),
                       color = "white", linewidth = .8) +
    ggplot2::geom_tile(data = d[d$flagged, ], fill = NA,
                       color = ggmirt_colors$ink, linewidth = .7,
                       width = .94, height = .94) +
    ggplot2::scale_fill_gradient2(
      low = ggmirt_diverging[["low"]], mid = ggmirt_diverging[["mid"]],
      high = ggmirt_diverging[["high"]], midpoint = 0, limits = c(-limit, limit),
      breaks = c(-tick, 0, tick)
    ) +
    ggplot2::scale_x_discrete(drop = FALSE, limits = items[-length(items)]) +
    ggplot2::scale_y_discrete(drop = FALSE, limits = rev(items[-1])) +
    ggplot2::coord_equal()

  if (isTRUE(labels)) {
    # White text on dark cells.
    d$dark <- abs(d$deviation) > .6 * limit
    for (dark in c(FALSE, TRUE)) {
      p <- p + ggplot2::geom_text(
        data = d[d$dark == dark, ],
        ggplot2::aes(label = format_residual(.data[["value"]])), size = 3,
        color = if (dark) "white" else ggmirt_colors$ink
      )
    }
  }
  if (nlevels(d$group) > 1) p <- p + ggplot2::facet_wrap(~group)

  means <- sprintf("%.2f", centers$center)
  if (nlevels(d$group) > 1) means <- paste0(means, " (", centers$group, ")")
  p +
    theme_ggmirt() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      legend.key.width = ggplot2::unit(2.5, "lines"),
      axis.line.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    ) +
    ggplot2::labs(
      x = NULL, y = NULL, title = title,
      fill = if (type == "Q3") "Q3 - mean" else "LD (Cramer's V)",
      caption = paste0(
        "Note: Outlined pairs deviate by more than ", format(threshold), " from ",
        if (type == "Q3") paste0("the mean Q3 of ", paste(means, collapse = ", "))
        else "0", "."
      )
    )
}

# Two decimals without the leading zero: "-.12".
format_residual <- function(x) {
  sub("^(-?)0\\.", "\\1.", sub("^-(0\\.00)$", "\\1", sprintf("%.2f", x)))
}

# One row per group and item pair: item1 (the one that comes first in the
# test), item2, value.
residual_data <- function(model, type) {
  # residuals() prints its result or progress for some model classes.
  utils::capture.output(
    res <- suppressMessages(mirt::residuals(model, type = type))
  )
  by_group(model, function(g) {
    m <- if (is_multigroup(model)) res[[g]] else res
    m <- unclass(as.matrix(m))
    # The standardized LD values are above the diagonal (those below are
    # chi-square values); Q3 is symmetric.
    pairs <- which(upper.tri(m), arr.ind = TRUE)
    data.frame(
      item1 = rownames(m)[pairs[, 1]], item2 = colnames(m)[pairs[, 2]],
      value = m[pairs], stringsAsFactors = FALSE
    )
  })
}
