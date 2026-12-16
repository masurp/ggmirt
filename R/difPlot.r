#' Plotting the size of differential item functioning
#'
#' Takes a model fitted with `mirt::multipleGroup()` and shows for each item how
#' much the expected score differs between the groups for people with the same
#' theta (differential item functioning, DIF).
#'
#' The effect sizes follow Meade (2010). For every person in the focal group,
#' the expected item score is computed twice: with the item parameters of the
#' person's own group and with those of the reference group, both at the person's
#' estimated theta (EAP). The differences (focal minus reference) are then
#' summarized:
#' \describe{
#'   \item{`"SIDS"`}{signed item difference in the sample: their mean, in score
#'     points. Differences in opposite directions cancel out.}
#'   \item{`"UIDS"`}{unsigned item difference in the sample: the mean of their
#'     absolute values, in score points. Nothing cancels out.}
#'   \item{`"ESSD"`}{expected score standardized difference: the mean difference
#'     divided by the pooled standard deviation of the expected scores, on the
#'     metric of Cohen's d.}
#' }
#'
#' @section The groups need a common scale:
#' Theta is only comparable between groups if the model links them: some items
#' (anchors) must have equal parameters in all groups, and the latent means and
#' variances of the other groups must be estimated, e.g.
#' `multipleGroup(data, 1, group, invariance = c("free_means", "free_var",
#' "Item.1", "Item.2"))`. Otherwise, any difference between the groups in the
#' latent trait itself shows up as DIF in every item. The function warns if the
#' latent means are the same fixed value in all groups. It cannot check whether
#' the anchors are well chosen.
#'
#' @param model an object of class `MultipleGroupClass` returned by
#'   `multipleGroup()`.
#' @param items items to plot, as indices or names. Defaults to all items. The
#'   anchor items have an effect size of 0 by construction.
#' @param effect_size one or more of `"SIDS"`, `"UIDS"` and `"ESSD"`, each shown
#'   in its own panel.
#' @param reference name of the reference group. Defaults to the first group of
#'   the model. All other groups are compared with it.
#' @param title title for the plot.
#'
#' @section How to read this plot:
#' Values to the right of 0 in the SIDS panel mean that members of the focal
#' group are expected to score higher on the item than equally able members of
#' the reference group; values to the left, that they are expected to score
#' lower. Compare SIDS with UIDS: if they have the same size, the item favors
#' the same group everywhere (uniform DIF). If UIDS is clearly larger, the
#' direction depends on theta (non-uniform DIF). Judge the size against the
#' range of the item score: .1 is a tenth of a point. For ESSD, the lines
#' mark the conventional benchmarks for small (.2), medium (.5) and large (.8)
#' effects.
#'
#' The plot shows how large DIF is, not whether it is statistically
#' significant; see `mirt::DIF()` for tests. Use [itemScorePlot()] to see where
#' on the theta scale an item differs and [scaleCharPlot()] for the consequences
#' for the sum score.
#'
#' @return a ggplot object.
#'
#' @references Meade AW. (2010). A taxonomy of effect size measures for the
#'   differential functioning of items and scales. Journal of Applied
#'   Psychology, 95(4), 728-743.
#'
#' @seealso \href{https://masurp.github.io/ggmirt/articles/methods.html}{Methods and formulas} for how the
#'   effect sizes are computed.
#'
#' @export
#'
#' @examples
#' library(mirt)
#' library(ggmirt)
#'
#' # Simulate two groups. Item 5 is more difficult for group B.
#' set.seed(1)
#' a <- matrix(rep(1.2, 8))
#' d <- matrix(c(-1, -.5, 0, .5, 1, 0, .5, -.5))
#' d_b <- d
#' d_b[5] <- 0
#' data <- rbind(simdata(a, d, 500, "2PL"), simdata(a, d_b, 500, "2PL"))
#' group <- rep(c("A", "B"), each = 500)
#'
#' # Items 1 to 4 link the groups
#' mod <- multipleGroup(data, 1, group = group, verbose = FALSE,
#'                      invariance = c("free_means", "free_var",
#'                                     colnames(data)[1:4]))
#' difPlot(mod)
#' difPlot(mod, items = 5:8, effect_size = "ESSD")
#'
difPlot <- function(model,
                    items = NULL,
                    effect_size = c("SIDS", "UIDS"),
                    reference = NULL,
                    title = "Differential Item Functioning") {

  if (!is_multigroup(model)) {
    stop("`difPlot()` needs a multiple-group model fitted with ",
         "`mirt::multipleGroup()` (class `MultipleGroupClass`), not an object ",
         "of class `", class(model)[1], "`.", call. = FALSE)
  }
  check_model(model, groups = TRUE)

  if (length(effect_size) == 0 || !all(effect_size %in% names(dif_labels))) {
    stop("`effect_size` must contain one or more of ",
         paste0("\"", names(dif_labels), "\"", collapse = ", "), ".",
         call. = FALSE)
  }
  effect_size <- unique(effect_size)
  groups <- group_names(model)
  if (is.null(reference)) reference <- groups[1]
  if (length(reference) != 1 || !reference %in% groups) {
    stop("`reference` must be one of the groups of the model: ",
         paste(groups, collapse = ", "), ".", call. = FALSE)
  }
  if (!groups_linked(model)) {
    warning(
      "The latent means are fixed to the same value in all groups, so ",
      "differences between the groups in the latent trait appear as DIF. See ",
      "the section on a common scale in `?difPlot`.",
      call. = FALSE
    )
  }

  effects <- dif_data(model, items, reference)
  d <- do.call(rbind, lapply(effect_size, function(es) {
    data.frame(effects[, c("item", "focal")], key = es, value = effects[[es]])
  }))
  d$key <- factor(d$key, levels = effect_size)
  d$item <- factor(d$item, levels = rev(levels(effects$item)))

  several <- nlevels(d$focal) > 1
  d$offset <- if (several) row_offsets(d$focal) else 0
  benchmarks <- if ("ESSD" %in% effect_size) {
    data.frame(key = factor("ESSD", levels = effect_size),
               value = c(-.8, -.5, -.2, .2, .5, .8))
  }
  # Only the benchmarks near the data, so that they do not stretch the axis.
  if (!is.null(benchmarks)) {
    largest <- max(.2, abs(d$value[d$key == "ESSD"]), na.rm = TRUE)
    benchmarks <- benchmarks[abs(benchmarks$value) <= largest + 1e-8, ]
  }

  mapping <- ggplot2::aes(x = .data[["value"]], y = .data[["item"]])
  if (several) {
    mapping <- utils::modifyList(mapping, ggplot2::aes(color = .data[["focal"]]))
  }
  position <- ggplot2::position_nudge(y = d$offset)
  segments <- list(
    mapping = ggplot2::aes(x = 0, xend = .data[["value"]], yend = .data[["item"]]),
    linewidth = .5, position = position
  )
  points <- list(size = 2.5, position = position)
  if (!several) segments$color <- points$color <- ggmirt_colors$accent

  p <- ggplot2::ggplot(d, mapping)
  if (!is.null(benchmarks)) {
    p <- p + ggplot2::geom_vline(
      data = benchmarks, ggplot2::aes(xintercept = .data[["value"]]),
      color = ggmirt_colors$reference, linetype = "dashed", linewidth = .3
    )
  }
  p <- p +
    ggplot2::geom_vline(xintercept = 0, color = ggmirt_colors$reference,
                        linewidth = .3) +
    do.call(ggplot2::geom_segment, segments) +
    do.call(ggplot2::geom_point, points) +
    ggplot2::facet_wrap(~key, scales = "free_x",
                        labeller = ggplot2::as_labeller(dif_labels))
  if (several) {
    p <- p + scale_color_items(nlevels(d$focal)) +
      ggplot2::labs(color = "Focal group")
  }

  focal <- if (several) "the focal group" else paste0("\"", levels(d$focal), "\"")
  p +
    theme_ggmirt() +
    ggplot2::labs(
      x = if (identical(effect_size, "ESSD")) {
        "Standardized difference in the expected item score"
      } else if ("ESSD" %in% effect_size) {
        "Difference in the expected item score (ESSD: standardized)"
      } else {
        "Difference in the expected item score"
      },
      y = NULL, title = title,
      caption = paste0("Note: Positive values mean higher expected scores in ",
                       focal, " than in \"", reference, "\" at the same theta.",
                       if ("UIDS" %in% effect_size) " UIDS has no direction.")
    )
}

dif_labels <- c(SIDS = "Signed (SIDS)", UIDS = "Unsigned (UIDS)",
                ESSD = "Standardized (ESSD)")

# Effect sizes per item and focal group: item, focal, SIDS, UIDS, ESSD.
dif_data <- function(model, items = NULL, reference = group_names(model)[1]) {
  idx <- resolve_items(model, items)
  meta <- item_meta(model)
  groups <- group_names(model)
  ref <- match(reference, groups)
  persons <- person_data(model)

  out <- do.call(rbind, lapply(setdiff(seq_along(groups), ref), function(g) {
    theta <- persons$theta[as.integer(persons$group) == g, 1]
    theta <- theta[is.finite(theta)]
    do.call(rbind, lapply(idx, function(i) {
      focal <- expected_score(get_item(model, i, g), theta, meta$min[i])
      other <- expected_score(get_item(model, i, ref), theta, meta$min[i])
      difference <- focal - other
      data.frame(
        item = meta$item[i], focal = groups[g],
        SIDS = mean(difference), UIDS = mean(abs(difference)),
        ESSD = mean(difference) / sqrt((stats::var(focal) + stats::var(other)) / 2),
        stringsAsFactors = FALSE
      )
    }))
  }))
  out$item <- factor(out$item, levels = meta$item[idx])
  out$focal <- factor(out$focal, levels = groups[-ref])
  out
}

# FALSE if the latent means of all groups are fixed to the same value. (Means
# that are estimated never coincide exactly.)
groups_linked <- function(model) {
  values <- mirt::mod2values(model)
  length(unique(values$value[values$name == "MEAN_1"])) > 1
}
