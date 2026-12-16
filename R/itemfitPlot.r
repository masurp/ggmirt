#' Plotting itemfit estimates
#'
#' Takes a fitted mirt model and plots item fit statistics computed with
#' `mirt::itemfit()`: either infit and outfit mean-squares, or the RMSEA of a
#' chi-square type statistic such as S-X2, with significantly misfitting items
#' highlighted. Infit and outfit stem from the Rasch tradition; S-X2 is the more
#' common choice for 2PL, 3PL, graded and similar models.
#'
#' @param model an object of class `SingleGroupClass` returned by `mirt()`, or
#'   of class `MultipleGroupClass` returned by `multipleGroup()`.
#' @param fit_stats fit statistic passed to `mirt::itemfit()`: `"infit"`
#'   (default; infit and outfit), `"S_X2"` (Orlando & Thissen, 2000), `"X2"`,
#'   `"G2"` or `"PV_Q1"`.
#' @param color color of the item points. For all statistics other than
#'   `"infit"`, color of the significantly misfitting items; the others are grey.
#' @param shape shape of the item points.
#' @param title title for the plot. Depends on `fit_stats` by default.
#' @param alpha significance level below which an item is highlighted as
#'   misfitting. Ignored for `"infit"`.
#' @param p.adjust method used to adjust the p-values for the number of items,
#'   e.g. `"fdr"` or `"holm"`, see [stats::p.adjust()]. `"none"` by default, as
#'   in `mirt::itemfit()`. Ignored for `"infit"`.
#' @param ... further arguments passed to `mirt::itemfit()`, e.g.
#'   `na.rm = TRUE`, which `"S_X2"` needs if there are missing responses.
#'
#' @section How to read this plot:
#' Infit and outfit mean-squares compare the observed responses with those
#' expected under the model. A value of 1 means that they match. Values above
#' 1 indicate responses that are more erratic than expected (underfit), which
#' is the more serious problem, as it degrades the measurement. Values below 1
#' indicate responses that are more predictable than expected (overfit), which
#' makes an item somewhat redundant. Outfit is sensitive to unexpected
#' responses of persons far from the item's location, infit to those of
#' persons close to it. Values between 0.5 and 1.5 are considered productive
#' for measurement (Linacre, 2002).
#'
#' The other statistics compare the observed and expected frequencies of the
#' responses across groups of persons. The plot shows the RMSEA, which puts the
#' size of the misfit on a scale that is comparable across items with different
#' degrees of freedom; 0 means no misfit beyond sampling error. Highlighted
#' items deviate significantly from the model. In large samples even trivial
#' deviations become significant, so consider size and significance together.
#' To see where an item misfits, use `tracePlot(model, empirical = TRUE)`.
#'
#' @section Which statistic to use:
#' \tabular{ll}{
#'   \strong{Model or situation} \tab \strong{Typical choice} \cr
#'   Rasch, partial credit \tab `"infit"`; `"S_X2"` for a test \cr
#'   2PL, 3PL \tab `"S_X2"` \cr
#'   Graded, generalized partial credit \tab `"S_X2"` \cr
#'   Nominal \tab `"PV_Q1"` \cr
#'   Multidimensional \tab `"S_X2"` or `"infit"`; others not available \cr
#'   Missing responses \tab `"PV_Q1"` or `"infit"`; `"S_X2"` only with `na.rm = TRUE`
#' }
#'
#' Avoid `"X2"` and `"G2"` in short tests: they treat the estimated theta as
#' known and flag nearly every item even if the model is correct. `"PV_Q1"` is
#' conservative and uses random draws, so call `set.seed()` first. Infit and
#' outfit say little about models that estimate a discrimination for each item.
#' The article
#' \href{https://masurp.github.io/ggmirt/articles/checking-models.html#which-item-fit-statistic}{Checking a model}
#' explains the reasons.
#'
#' @section Multiple groups:
#' For multiple-group models, the fit in each group is shown in its own row of
#' panels.
#'
#' @return a ggplot object.
#'
#' @references \itemize{
#'  \item Linacre JM. (2002). What do Infit and Outfit, Mean-square and Standardized mean? Rasch Measurement Transactions, 16(2), p.878. https://www.rasch.org/rmt/rmt162f.htm
#'  \item Orlando M, Thissen D. (2000). Likelihood-based item-fit indices for dichotomous item response theory models. Applied Psychological Measurement, 24(1), 50-64.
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
#' itemfitPlot(mod)
#'
#' # S-X2 with p-values adjusted for the number of items
#' itemfitPlot(mod, fit_stats = "S_X2", p.adjust = "fdr")
#'
itemfitPlot <- function(model,
                        fit_stats = "infit",
                        color = "#A3302F",
                        shape = 17,
                        title = NULL,
                        alpha = .05,
                        p.adjust = "none",
                        ...) {

  check_model(model, unidimensional = FALSE, groups = TRUE)
  check_fit_stats(model, fit_stats)
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a number between 0 and 1.", call. = FALSE)
  }

  fit <- fit_data(model, fit_stats, p.adjust, ...)
  fit$item <- factor(fit$item, levels = rev(unique(fit$item)))

  if (fit_stats == "infit") {
    plot_meansquares(fit, color, shape, title)
  } else {
    plot_rmsea(fit, fit_stats, color, shape, title, alpha, p.adjust)
  }
}

check_fit_stats <- function(model, fit_stats, purpose = "for plotting") {
  if (length(fit_stats) != 1 || !fit_stats %in% c("infit", names(fit_labels))) {
    stop(
      "`fit_stats` must be one of ",
      paste0("\"", c("infit", names(fit_labels)), "\"", collapse = ", "),
      ". Other statistics, or several at once, are not currently supported ",
      purpose, "; use `mirt::itemfit()` directly.",
      call. = FALSE
    )
  }
  if (fit_stats != "S_X2") check_extracted_group(model)
  invisible(fit_stats)
}

# Output of mirt::itemfit(), one row per item and group.
fit_data <- function(model, fit_stats, p.adjust, ...) {
  fit <- mirt::itemfit(model, fit_stats = fit_stats, p.adjust = p.adjust, ...)
  by_group(model, function(g) {
    as.data.frame(if (is_multigroup(model)) fit[[g]] else fit)
  })
}

# Chi-square type statistics for which mirt::itemfit() returns an RMSEA and a
# p-value, with their names in the plot.
fit_labels <- c(S_X2 = "S-X2", X2 = "X2", G2 = "G2", PV_Q1 = "PV-Q1")

plot_meansquares <- function(fit, color, shape, title) {
  grouped <- nlevels(fit$group) > 1
  d <- fit[, c("item", "group", "infit", "outfit")] |>
    tidyr::pivot_longer(c("infit", "outfit"),
                        names_to = "key", values_to = "value")

  ggplot2::ggplot(d, ggplot2::aes(x = .data[["value"]], y = .data[["item"]])) +
    ggplot2::geom_vline(xintercept = c(.5, 1.5), color = ggmirt_colors$reference,
                        linetype = "dashed", linewidth = .3) +
    ggplot2::geom_vline(xintercept = 1, color = ggmirt_colors$reference,
                        linewidth = .3) +
    ggplot2::geom_path(ggplot2::aes(group = 1), color = ggmirt_colors$neutral,
                       linewidth = .4) +
    ggplot2::geom_point(size = 2.5, color = color, shape = shape) +
    ggplot2::scale_x_continuous(breaks = c(.5, 1, 1.5), limits = c(0, 2)) +
    (if (grouped) ggplot2::facet_grid(group ~ key) else ggplot2::facet_grid(~key)) +
    theme_ggmirt() +
    ggplot2::labs(
      x = "Mean-square", y = NULL,
      title = if (is.null(title)) "Item Infit and Outfit Statistics" else title,
      caption = paste("Note: Items with values within 0.5 and 1.5 are",
                      "considered to be productive for measurement.")
    )
}

plot_rmsea <- function(fit, fit_stats, color, shape, title, alpha, p.adjust) {
  d <- data.frame(
    item = fit$item,
    group = fit$group,
    value = fit[[paste0("RMSEA.", fit_stats)]],
    p = fit[[paste0("p.", fit_stats)]]
  )
  unavailable <- is.na(d$value) | is.na(d$p)
  if (all(unavailable)) {
    stop(
      fit_labels[[fit_stats]], " has no degrees of freedom left for any item, ",
      "so fit cannot be assessed. The test may be too short for this statistic.",
      call. = FALSE
    )
  }
  if (any(unavailable)) {
    warning(
      fit_labels[[fit_stats]], " could not be computed for: ",
      paste(unique(as.character(d$item[unavailable])), collapse = ", "),
      ". These items are shown without a point.",
      call. = FALSE
    )
  }
  levels <- paste(c("p <", "p >="), format(alpha))
  d$significance <- factor(ifelse(d$p < alpha, levels[1], levels[2]), levels = levels)

  p <- ggplot2::ggplot(d[!unavailable, ], ggplot2::aes(
    x = .data[["value"]], y = .data[["item"]], color = .data[["significance"]]
  )) +
    ggplot2::geom_vline(xintercept = 0, color = ggmirt_colors$reference,
                        linewidth = .3) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = .data[["value"]],
                                       yend = .data[["item"]]),
                          linewidth = .4, show.legend = FALSE) +
    ggplot2::geom_point(size = 2.5, shape = shape, show.legend = TRUE) +
    ggplot2::scale_color_manual(
      values = stats::setNames(c(color, ggmirt_colors$reference), levels),
      drop = FALSE, name = NULL
    ) +
    # Keep rows for items without a value, and some width if all values are 0.
    ggplot2::scale_y_discrete(drop = FALSE) +
    ggplot2::expand_limits(x = c(0, .1))
  if (nlevels(d$group) > 1) p <- p + ggplot2::facet_wrap(~group)

  p +
    theme_ggmirt() +
    ggplot2::labs(
      x = paste0("RMSEA (", fit_labels[[fit_stats]], ")"), y = NULL,
      title = if (is.null(title)) {
        paste0("Item Fit (", fit_labels[[fit_stats]], ")")
      } else {
        title
      },
      caption = paste0(
        "Note: p-values ",
        if (p.adjust == "none") "are not adjusted for the number of items."
        else paste0("are adjusted for the number of items (", p.adjust, ").")
      )
    )
}
